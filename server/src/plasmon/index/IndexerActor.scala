package plasmon.index

import ch.epfl.scala.bsp4j as b
import com.google.gson.{GsonBuilder, JsonElement}
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.jsonrpc.ResponseErrorException
import org.eclipse.lsp4j.jsonrpc.messages.ResponseErrorCode
import plasmon.{HasState, Logger}
import plasmon.PlasmonEnrichments.*
import plasmon.bsp.{
  BspConnection,
  BspDataPortability,
  BuildServerInfo,
  MillUserCodeRewrites,
  MillWrappedSources,
  PlasmonBuildServer,
  ReplayArtifacts
}
import plasmon.ide.{AdjustLspData, AdjustedLspData}
import plasmon.ide.Directories
import plasmon.index.TargetData
import plasmon.pc.NopReportContext
import plasmon.servercommand.BspUtil
import sourcecode.{FileName, Line}

import java.time.{Instant, OffsetDateTime, ZoneId}
import java.time.temporal.ChronoUnit
import java.util.concurrent.ExecutionException
import java.util.zip.ZipFile

import scala.build.bsp.{WrappedSourcesParams, WrappedSourcesResult}
import scala.collection.mutable.ArrayBuffer
import scala.concurrent.{Await, ExecutionContext, Future, Promise}
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*
import scala.meta.Dialect
import scala.meta.inputs.Input
import scala.meta.internal.metals.{
  ScalaVersions,
  SemanticdbDefinition,
  WorkspaceSymbolInformation
}
import scala.meta.internal.mtags.{
  GlobalSymbolIndex,
  Mtags,
  OnDemandSymbolIndex,
  SourcePath
}
import scala.meta.tokenizers.TokenizeException
import scala.reflect.ClassTag
import scala.util.{Failure, Properties, Success, Try}
import scala.util.control.NonFatal

class IndexerActor(
  server: IndexerServerLike,
  logger: Logger
)(implicit ctx: castor.Context) extends plasmon.PlasmonActor[IndexerActor.Message]
    with HasState[String] {

  import IndexerActor.*

  var latestToplevelCacheOnly           = false
  var latestIgnoreToplevelSymbolsErrors = true
  var latestIndexed                     = Seq.empty[(BuildServerInfo, Seq[b.BuildTargetIdentifier])]

  def languageClient         = server.languageClient
  protected def progressId   = "indexer"
  protected def progressName = "Indexer"

  /** Whether the ongoing indexing run should stop, superseded by a newer Index message or cancelled
    * by an InterruptIndexing one
    */
  private def interruptIndexing(): Boolean =
    isAwaiting(_.interruptsIndexing)
  // set by the actor thread, completed from the threads sending messages
  @volatile private var interruptIndexingPromiseOpt = Option.empty[Promise[Unit]]
  private def resetInterruptIndexingPromise(): Unit = {
    interruptIndexingPromiseOpt.foreach(_.trySuccess(()))
    interruptIndexingPromiseOpt = None
  }

  override def send(t: Message)(implicit fileName: FileName, line: Line): Unit = {
    super.send(t)
    if (t.interruptsIndexing)
      interruptIndexingPromiseOpt.foreach(_.trySuccess(()))
  }

  /** Callbacks of index runs superseded by a newer Index message, called once that one is done, or
    * interrupted by an InterruptIndexing message, failed when it gets processed
    */
  private var supersededOnDone = Seq.empty[Try[Unit] => Unit]

  override def runBatch(msgs: Seq[Message]): Unit = {
    super.runBatch(msgs)

    val interruptIndexingIdxOpt = Some(msgs.lastIndexOf(Message.InterruptIndexing)).filter(_ >= 0)

    for (interruptIndexingIdx <- interruptIndexingIdxOpt) {
      val interruptedOnDone = supersededOnDone ++
        msgs.take(interruptIndexingIdx).collect { case msg: Message.Index => msg.onDone }.flatten
      supersededOnDone = Nil
      if (interruptedOnDone.nonEmpty) {
        val res = Failure(new IndexingInterruptedException)
        interruptedOnDone.foreach(_(res))
      }
    }

    val indexMessages = msgs.zipWithIndex.collect {
      case (msg: Message.Index, idx) if interruptIndexingIdxOpt.forall(idx > _) =>
        (msg, idx)
    }
    val indexMessageOpt = indexMessages.headOption.map {
      case (first, _) =>
        (Message.Index.sum(first, indexMessages.tail.map(_._1)), indexMessages.last._2)
    }
    val nonIndexMessages = indexMessageOpt match {
      case None           => msgs
      case Some((_, idx)) => msgs.drop(idx + 1)
    }

    for ((indexMessage, _) <- indexMessageOpt)
      try {
        val resOpt =
          if (interruptIndexing()) None
          else
            Some {
              Try {
                SourcePath.withContext { implicit ctx =>
                  val res = doIndex(indexMessage, () => interruptIndexing())
                  if (!interruptIndexing()) {
                    latestToplevelCacheOnly =
                      indexMessage.toplevelCacheOnly.getOrElse(latestToplevelCacheOnly)
                    latestIgnoreToplevelSymbolsErrors =
                      indexMessage.ignoreToplevelSymbolsErrors
                        .getOrElse(latestIgnoreToplevelSymbolsErrors)
                    latestIndexed = res

                    for (persistTo <- indexMessage.persistTo)
                      Persist.persistTargets(
                        indexMessage.targets,
                        persistTo
                      )
                  }
                }
              }
            }
        resOpt match {
          case Some(res) if !interruptIndexing() =>
            val onDone = supersededOnDone ++ indexMessage.onDone
            supersededOnDone = Nil
            onDone.foreach(_(res))
          case _ =>
            // A newer Index message is waiting, and its run reports to our callers too, or an
            // InterruptIndexing one is, and fails our callers with IndexingInterruptedException
            for (case Failure(ex) <- resOpt)
              scribe.warn("Interrupted indexing run failed", ex)
            supersededOnDone = supersededOnDone ++ indexMessage.onDone
        }
      }
      finally resetInterruptIndexingPromise()

    nonIndexMessages.foreach {
      case exp: Message.ExpireSymbolDocDefinitions =>
        val dialectOpt =
          if (exp.source.last.endsWith(".sbt")) Some(scala.meta.dialects.Sbt)
          else sourceDialect(exp.target, exp.data)

        doExpireSymbolDocDefinitions(exp.source, exp.target, dialectOpt)
      case idxSym: Message.IndexWorkspaceSourceSymbols =>
        doIndexWorkspaceSourceSymbols(
          idxSym.source,
          idxSym.sourceItem,
          idxSym.target,
          idxSym.data
        )
      case Message.InterruptIndexing =>
      // ignored
      case _: Message.Index =>
      // interrupted by a later InterruptIndexing message, handled above
    }
  }

  private def doIndex(
    message: Message.Index,
    interruptIndexing: () => Boolean
  )(implicit ctx: SourcePath.Context): Seq[(BuildServerInfo, Seq[b.BuildTargetIdentifier])] = {

    if (interruptIndexing()) return Nil

    inState("Indexing", Some(logger), progress = "Indexing") {
      doIndex0(message, interruptIndexing)
    }
  }

  private def doIndex0(
    message: Message.Index,
    interruptIndexing: () => Boolean
  )(implicit ctx: SourcePath.Context): Seq[(BuildServerInfo, Seq[b.BuildTargetIdentifier])] = {

    if (interruptIndexing()) return Nil

    val startTime = Instant.now()

    logger.log(
      s"""
         |  Indexing starting...
         |  ${OffsetDateTime.ofInstant(startTime, ZoneId.systemDefault()).toLocalDateTime()}
         |""".stripMargin
    )

    if (interruptIndexing()) return Nil

    val toplevelSymbolsCache = new ToplevelSymbolsCache(
      server.workingDir / Directories.state / "cache/toplevel",
      os.Path(coursierapi.Cache.create().getLocation, os.pwd),
      os.Path(coursierapi.ArchiveCache.create().getLocation, os.pwd),
      readOnly = message.toplevelCacheOnly.getOrElse(latestToplevelCacheOnly)
    )

    if (interruptIndexing()) return Nil

    var stepCount = 0

    stepCount += 1
    inState(s"Indexing ($stepCount)", Some(logger), progress = "Resetting caches") {
      logger.timed("Resetting caches") {
        server.resetCaches()
      }
    }

    if (interruptIndexing()) return Nil

    for (path <- server.jdkSources) {
      stepCount += 1
      inState(
        s"Indexing ($stepCount)",
        Some(logger),
        progress = "Adding JDK source JARs to index"
      ) {
        logger.timed("Adding JDK source JARs to index") {
          server.symbolIndex.addSourceJar(path.toAbsPath)
        }
      }
    }

    if (interruptIndexing()) return Nil

    val buildServers     = server.bspServers.list
    val buildServerCount = buildServers.length
    val initialStepCount = stepCount
    val targetsPerBuildServer = buildServers.flatMap(_._2).zipWithIndex.flatMap {
      case (conn, connIdx) =>
        stepCount = initialStepCount
        def stateName(): String = {
          stepCount += 1
          if (buildServerCount <= 1)
            s"Indexing ($stepCount)"
          else
            s"Indexing ($stepCount, ${connIdx + 1} / $buildServerCount)"
        }

        indexBspServer(
          conn,
          stateName,
          message,
          toplevelSymbolsCache,
          IndexerActor.bspDataCache(server.workingDir),
          mayReadFromCache = message.mayReadFromBspCache,
          interruptIndexing
        ).toSeq
    }

    if (interruptIndexing()) return Nil

    stepCount += 1
    inState(
      s"Indexing ($stepCount)",
      Some(logger),
      progress = "Indexing JARs for fuzzy class search"
    ) {
      logger.timed("Indexing JARs for fuzzy class search") {
        server.symbolSearchIndex.indexClasspathUnsafe(
          Nil,
          server.jdkCp
        )
      }
    }

    if (interruptIndexing()) return Nil

    stepCount += 1
    inState(s"Indexing ($stepCount)", Some(logger), progress = "Updating semanticdb stuff") {
      logger.timed("Updating semanticdb stuff") {
        server.readAllSemanticdbs()
      }
    }

    if (interruptIndexing()) return Nil

    server.fileWatcher.start() // ensure the file watcher is running

    if (interruptIndexing()) return Nil

    // for {
    //   doc <- focusedDocument()
    //   id <- bspData.inverseSources(doc)
    // }
    //   focusedDocumentBuildTarget.set(id)

    // buildTargetClasses
    //   .rebuildIndex(targets)
    //   .map { _ =>
    //     languageClient.refreshModel()
    //   }
    //   .onComplete {
    //     case Success(_)  =>
    //     case Failure(ex) =>
    //       scribe.warn("Error rebuilding classes index", ex)
    //   }

    val endTime         = Instant.now()
    val durationSeconds = ChronoUnit.SECONDS.between(startTime, endTime)
    logger.log {
      val seconds = if (durationSeconds == 1) "second" else "seconds"
      s"""
         |  Indexing done, took $durationSeconds $seconds
         |
         |""".stripMargin
    }

    if (interruptIndexing()) return Nil

    val openedFiles = server.editorState.buffers.open.toVector
    if (openedFiles.nonEmpty && server.autoCompile) {
      logger.log(s"Compiling ${openedFiles.length} file(s)")
      server.compilations.compileFiles(openedFiles).onComplete {
        case Success(()) =>
          logger.log("Done compiling opened file(s)")
        case Failure(ex) =>
          logger.log(s"Compiling opened file(s) failed: $ex")
          scribe.error("Compiling opened file(s) failed", ex)
      }(using server.pools.compilationEc)
    }

    targetsPerBuildServer
  }

  private def indexBspServer(
    conn: BspConnection,
    stateName: () => String,
    message: Message.Index,
    toplevelSymbolsCache: ToplevelSymbolsCache,
    bspDataCache: os.Path,
    mayReadFromCache: Boolean,
    interruptIndexing: () => Boolean
  )(implicit ctx: SourcePath.Context): Option[(BuildServerInfo, Seq[b.BuildTargetIdentifier])] = {

    if (interruptIndexing()) return None

    val info        = conn.info
    val buildServer = conn.conn
    val targetData = server.bspData.targetData(info).getOrElse {
      sys.error(s"No target data found for build server $info")
    }
    targetData.reset()

    if (interruptIndexing()) return None

    val isMill = conn.params.getDisplayName == "mill-bsp"

    // Recorded responses are keyed by build tool and workspace, so a workspace with several
    // build tools loaded keeps them apart. Paths in them are placeholder-ised on the way out
    // and restored on the way in, which is what lets a recording be committed and replayed
    // elsewhere (see BuildServerInfo.Replay).
    val portabilityRoots = BspDataPortability.Roots.default(info.workspace)
    val cacheDirOpt =
      IndexerActor.bspDataCacheDir(bspDataCache, server.workingDir, info).map { cacheDir =>
        (cacheDir, mayReadFromCache && bspCacheIsUsable(cacheDir, portabilityRoots))
      }

    // Recorded so that a replay can answer the handshake the same way the real build tool did.
    // The display name matters beyond cosmetics: "mill-bsp" turns on millHack below.
    for ((cacheDir, _) <- cacheDirOpt) {
      val gson = new GsonBuilder().setPrettyPrinting().create()
      val content = gson.toJson(
        BspDataPortability.mapStrings(
          BspDataPortability.replaceJavaHomes(gson.toJsonTree(conn.params))
        )(portabilityRoots.normalize)
      )
      val f = cacheDir / "initializeBuildResult.json"
      if (!os.exists(f) || os.read(f) != content)
        os.write.over(f, content, createFolders = true)
    }

    val (targets, sourcesRes, depSourcesRes, wrappedSourcesRes) =
      inState(stateName(), Some(logger), progress = s"Fetching BSP data for ${conn.enhancedName}") {
        logger.timed(s"Fetching BSP data for ${conn.enhancedName}") {
          conn.info.workspace
          val (
            workspaceBuildTargetsResp,
            targets0,
            sourcesRes0,
            depSourcesRes0,
            wrappedSourcesRes0
          ) = fetchBspData(
            message,
            buildServer,
            info,
            targetData,
            server.jdkCp.map(_.toNIO.toUri.toASCIIString).toList,
            millHack = isMill,
            cacheDirOpt = cacheDirOpt,
            portabilityRoots = portabilityRoots
          )
          targetData.resetConnections(
            targets0
              .map(_.getId)
              .map((_, info.workspace))
              .toList,
            buildServer,
            conn.client,
            workspaceBuildTargetsResp
          )
          (targets0, sourcesRes0, depSourcesRes0, wrappedSourcesRes0)
        }
      }

    if (interruptIndexing()) return None

    inState(stateName(), Some(logger), progress = "Patching BSP data cache") {
      logger.timed("Patching BSP data cache") {
        linkSourceFiles(targetData)

        for {
          path <- server.jdkSources
          if !interruptIndexing()
          target <- targets
          if !interruptIndexing()
        } targetData.addDependencySource(path, target.getId)

        if (!interruptIndexing())
          addDependencySources(targetData, depSourcesRes)
      }
    }

    if (interruptIndexing()) return None

    inState(stateName(), Some(logger)) {
      languageClient.reportProgress(progressId, progressName, "Adding module tree to index") {
        logger.timed("Adding module tree to index") {
          for (target <- targets)
            if (!interruptIndexing()) {
              // FIXME That's quite inefficient, we should be able to build the whole dep tree at once
              // rather than for each dependency here
              val deps =
                BspUtil.addTransitiveDependencies(Seq(target.getId), targets) - target.getId
              server.symbolIndex.addDependsOn(target.getId.module, deps.map(_.module))
            }
        }
      }
      val files =
        languageClient.reportProgress(progressId, progressName, "Listing workspace sources") {
          logger.timed("Listing workspace sources") {
            val fromMainSources = for {
              item        <- sourcesRes.getItems.asScala.toSeq
              sourceItem0 <- item.getSources.asScala
              sourceItem = sourceItem0.getUri.osPathFromUri
              target     = item.getTarget
              source <- {
                if (interruptIndexing())
                  Nil
                else if (os.isDir(sourceItem))
                  os.walk(sourceItem).toVector
                else if (os.isFile(sourceItem))
                  Seq(sourceItem)
                else
                  Nil
              }
              if source.isScalaOrJava
            } yield (sourceItem, target, source)

            val fromGeneratedSources = for {
              item        <- wrappedSourcesRes.getItems.asScala.toSeq
              sourceItem0 <- item.getSources.asScala
              sourcePath          = sourceItem0.getUri.osPathFromUri
              generatedSourcePath = sourceItem0.getGeneratedUri.osPathFromUri
              target              = item.getTarget
              source <- {
                if (interruptIndexing())
                  Nil
                else
                  Seq(sourcePath, generatedSourcePath).filter(os.isFile)
              }
              if source.isScalaOrJava
            } yield (source, target, source)

            fromMainSources ++ fromGeneratedSources
          }
        }
      val sourcesStr = if (files.length == 1) "source" else "sources"
      if (!interruptIndexing())
        languageClient.reportProgress(
          progressId,
          progressName,
          s"Indexing toplevel definitions of ${files.length} workspace $sourcesStr"
        ) {
          logger.timed(
            s"Indexing toplevel definitions of ${files.length} workspace $sourcesStr"
          ) {
            for (target <- targets)
              if (!interruptIndexing()) {
                val dialectOpt = sourceDialect(target.getId, Seq(targetData))
                logger.log {
                  val dialectStr = dialectOpt.fold("no dialect")(d => s"dialect $d")
                  s"Adding target ${target.getId.getUri} to symbol index with $dialectStr"
                }
                server.symbolIndex.addModule(
                  GlobalSymbolIndex.BuildTarget(target.getId.getUri),
                  dialectOpt
                )
              }
            if (files.nonEmpty && !interruptIndexing()) {
              val interruptIndexingPromise = Promise[Unit]()
              interruptIndexingPromiseOpt = Some(interruptIndexingPromise)
              // An Index message sent since the check above may not have seen the promise
              if (interruptIndexing())
                interruptIndexingPromise.trySuccess(())
              val f = indexWorkspaceSources(files, targetData, interruptIndexingPromise.future)
              Await.result(f, Duration.Inf)
            }
          }
        }
    }

    if (interruptIndexing()) return None

    inState(stateName(), Some(logger)) {
      val dependencySources: Seq[(b.BuildTargetIdentifier, String)] =
        for {
          item      <- depSourcesRes.getItems.asScala.toVector
          sourceUri <- Option(item.getSources).map(_.asScala.toVector).getOrElse(Vector.empty)
        } yield (item.getTarget, sourceUri)

      if (dependencySources.nonEmpty && !interruptIndexing()) {
        val msg =
          s"Indexing toplevel definitions of ${dependencySources.length} dependency " +
            (if (dependencySources.length == 1) "source" else "sources")
        languageClient.reportProgress(progressId, progressName, msg) {
          logger.timed(msg) {
            val scalaTargetMap = targets
              .flatMap { target =>
                target.asScalaBuildTarget.toSeq.map((target.getId, _))
              }
              .toMap

            indexDependencySources(
              dependencySources,
              server.symbolIndex,
              scalaTargetMap,
              toplevelSymbolsCache,
              message.ignoreToplevelSymbolsErrors.getOrElse(latestIgnoreToplevelSymbolsErrors),
              interruptIndexing
            )
          }
        }
      }
    }

    Some((info, targets.map(_.getId)))
  }

  private def linkSourceFiles(data: TargetData): Unit =
    for {
      (sourceItem, targets) <- data.sourceItemsToBuildTarget
      if os.isDir(sourceItem)
      source <- os.walk(sourceItem)
      if source.isScalaOrJava
    }
      for (target <- targets.asScala)
        data.linkSourceFile(target, source)

  private def indexWorkspaceSources(
    files: Seq[(os.Path, b.BuildTargetIdentifier, os.Path)],
    data: TargetData,
    shouldStop: Future[Unit]
  ): Future[Unit] = {

    @volatile var shouldStop0 = false

    implicit val ec: ExecutionContext = server.pools.indexingEc

    shouldStop.onComplete {
      case Success(_) =>
        shouldStop0 = true
      case _ =>
    }

    def deIndexDocFuture = Future.traverse(files) {
      case (_, target, source) =>
        Future {
          if (!shouldStop0) {
            val dialectOpt =
              if (source.last.endsWith(".sbt")) Some(scala.meta.dialects.Sbt)
              else sourceDialect(target, Seq(data))
            // FIXME Factor that so that we compute it only once per target
            if (!shouldStop0)
              doExpireSymbolDocDefinitions(source, target, dialectOpt)
          }
        }(using server.pools.indexingEc)
    }

    def futureData = Future.traverse(files) {
      case (sourceItem, target, source) =>
        Future {
          Option.when(!shouldStop0) {
            val (symbols, methodSymbols, topLevelSymbols) =
              doIndexWorkspaceSourceSymbols0(source, Some(sourceItem), target, Seq(data))

            (source, symbols, methodSymbols, topLevelSymbols)
          }
        }(using server.pools.indexingEc)
    }

    for {
      _    <- deIndexDocFuture
      data <- futureData
      _ = if (!shouldStop0)
        // When interrupted, the index run is discarded: don't add its partial results
        for ((source, symbols, methodSymbols, topLevelSymbols) <- data.flatten) {
          for (tl <- topLevelSymbols)
            server.symbolIndex.addToplevelSymbol(
              tl.module,
              tl.relUri,
              tl.path,
              tl.symbol,
              tl.dialectOpt
            )

          server.symbolSearchIndex.didChange(source, symbols, methodSymbols)
        }
    } yield ()
  }

  /** Whether the BSP data cached in `cacheDir` can stand in for the build server's answers.
    *
    * Cached responses name artifacts by their coursier cache path. If the cache has since been
    * cleaned, those paths are gone, and indexing from them silently leaves dependencies out of the
    * index (go-to-definition into the standard library finds nothing, say). A coursier cache path
    * maps back to the URL it came from, so we fetch them again, which is still much cheaper than
    * asking the build server. Only if some can't be fetched (offline, say) do we ask the build
    * server instead.
    */
  private def bspCacheIsUsable(cacheDir: os.Path, roots: BspDataPortability.Roots): Boolean = {
    val missing = ReplayArtifacts.fetchMissing(cacheDir, roots, logger)
    if (missing.nonEmpty) {
      val what =
        if (missing.lengthCompare(1) > 0) s"${missing.length} files it refers to are"
        else "a file it refers to is"
      logger.log(
        s"BSP cache: not reading $cacheDir, $what missing from the coursier cache " +
          s"and couldn't be fetched (${missing.take(3).mkString(", ")}" +
          (if (missing.lengthCompare(3) > 0) ", …" else "") +
          "), fetching BSP data from the build server instead"
      )
      false
    }
    else
      true
  }

  private def fetchBspData(
    message: Message.Index,
    buildServer: PlasmonBuildServer,
    info: BuildServerInfo,
    targetData: TargetData,
    jdkCp: List[String],
    millHack: Boolean,
    cacheDirOpt: Option[(os.Path, Boolean)],
    portabilityRoots: BspDataPortability.Roots
  ): (
    b.WorkspaceBuildTargetsResult,
    Seq[b.BuildTarget],
    b.SourcesResult,
    b.DependencySourcesResult,
    WrappedSourcesResult
  ) = {

    lazy val gson = new GsonBuilder().setPrettyPrinting().create()
    def maybeCached[T: ClassTag](name: String)(get: => T): T =
      cacheDirOpt match {
        case None => get
        case Some((cacheDir, mayRead)) =>
          val f = cacheDir / s"$name.json"
          if (mayRead && os.exists(f)) {
            logger.log(s"BSP cache: reading $f")
            val elem =
              BspDataPortability.mapStrings(gson.fromJson(os.read(f), classOf[JsonElement])) {
                str =>
                  portabilityRoots.denormalize(
                    ReplayArtifacts.substituteSbtBootJars(str, portabilityRoots)
                  )
              }
            gson.fromJson(elem, implicitly[ClassTag[T]].runtimeClass.asInstanceOf[Class[T]])
          }
          else {
            val res = get
            val elem = BspDataPortability.canonicalize(
              BspDataPortability.mapStrings(
                BspDataPortability.replaceJavaHomes(gson.toJsonTree(res))
              )(portabilityRoots.normalize),
              sortSbtBootClasspath = BspDataPortability.sortSbtBootClasspath
            )
            logger.log(s"BSP cache: writing $f")
            os.write.over(f, gson.toJson(elem), createFolders = true)
            res
          }
      }

    val workspaceBuildTargetsResp = maybeCached("workspaceBuildTargets") {
      buildServer.workspaceBuildTargets.get()
    }
    val roots = message.targets.getOrElse(info, Nil)

    for ((cacheDir, _) <- cacheDirOpt) {
      val content = gson.toJson(
        BspDataPortability.canonicalize(
          BspDataPortability.mapStrings(gson.toJsonTree(roots.asJava))(portabilityRoots.normalize),
          sortSbtBootClasspath = BspDataPortability.sortSbtBootClasspath
        )
      )
      val f = cacheDir / "roots.json"
      val currentContentOpt =
        if (os.exists(f)) Some(os.read(f))
        else None
      if (!currentContentOpt.contains(content)) {
        logger.log(s"BSP cache: writing $f")
        os.write.over(f, content)
      }
    }

    val targets0 = {
      val allTargets = workspaceBuildTargetsResp.getTargets.asScala.toSeq

      val roots = message.targets.getOrElse(info, Nil)
      val keep  = BspUtil.addTransitiveDependencies(roots, allTargets)

      val retained = allTargets
        .iterator
        .filter(target => keep.contains(target.getId))
        .toList

      val missing = {
        val retainedSet = retained.map(_.getId).toSet
        roots.filter(!retainedSet.contains(_))
      }

      if (missing.nonEmpty) {
        scribe.warn(
          s"Missing targets in $info: ${missing.toVector.map(_.getUri).sorted.mkString(", ")}"
        )
        scribe.warn(
          s"Fount targets in $info: ${allTargets.toVector.map(_.getId.getUri).sorted.mkString(", ")}"
        )
      }

      retained
    }

    val targetList = targets0.map(_.getId).asJava
    scribe.info(
      s"Final retained targets in $info: ${targets0.map(_.getId.getUri)}"
    )

    targetData.addWorkspaceBuildTargets(targets0)
    val scalaVersions = targets0
      .flatMap(target => target.asScalaBuildTarget.map(target.getId -> _.getScalaVersion))
      .toMap
    def substituteScalaLibrary(id: b.BuildTargetIdentifier): Boolean =
      scalaVersions.get(id).forall(server.presentationCompilers.usesScala3Pc)
    val scalacOptionsRes = postProcessScalacOptionResult(
      maybeCached("buildTargetScalacOptions") {
        buildServer.buildTargetScalacOptions(new b.ScalacOptionsParams(targetList)).get()
      },
      jdkCp,
      millHack,
      info.workspace,
      substituteScalaLibrary
    )
    targetData.addScalacOptions(scalacOptionsRes)
    // sbt is a pile of … and just doesn't do anything when sent a request it doesn't support
    // it just stays idle and do nothing, and everything's stuck
    if (info.id != "sbt")
      targetData.addJavacOptions(
        postProcessJavacOptionResult(
          maybeCached("buildTargetJavacOptions") {
            buildServer.buildTargetJavacOptions(new b.JavacOptionsParams(targetList)).get()
          },
          jdkCp,
          millHack,
          info.workspace
        )
      )

    val sourcesRes = maybeCached("buildTargetSources") {
      buildServer.buildTargetSources(new b.SourcesParams(targetList)).get()
    }

    val wrappedSourcesRes0 =
      if (info.id == "sbt") new WrappedSourcesResult(Nil.asJava)
      else
        maybeCached("buildTargetWrappedSources") {
          try
            buildServer
              .buildTargetWrappedSources(new WrappedSourcesParams(targetList))
              .get()
          catch {
            case e: ExecutionException =>
              e.getCause match {
                case ex: ResponseErrorException
                    if ex.getResponseError.getCode == ResponseErrorCode.MethodNotFound.getValue =>
                  scribe.warn(s"wrappedSources method not supported by $info, ignoring it")
                  new WrappedSourcesResult(Nil.asJava)
                case ex: org.eclipse.lsp4j.jsonrpc.MessageIssueException =>
                  scribe.warn(s"Error parsing message '${ex.getRpcMessage}', ignoring it")
                  for (i <- ex.getIssues.asScala)
                    scribe.warn(s"${i.getText} (${i.getIssueCode})", i.getCause)
                  // throw e
                  new WrappedSourcesResult(Nil.asJava)
                case _ =>
                  throw e
              }
          }
        }

    val wrappedSourcesRes =
      if (millHack) MillWrappedSources.fallback(wrappedSourcesRes0, sourcesRes)
      else wrappedSourcesRes0

    val mappedSources =
      for {
        item       <- wrappedSourcesRes.getItems.asScala.toVector
        sourceItem <- item.getSources.asScala.toVector
      } yield {
        val userPath0 = sourceItem.getUri.osPathFromUri
        val mappedSource: TargetData.MappedSource =
          new TargetData.MappedSource {
            val generatedPath       = sourceItem.getGeneratedUri.osPathFromUri
            val topWrapperLineCount = sourceItem.getTopWrapper.count(_ == '\n')
            val toScala: l.Position => l.Position =
              scPos =>
                new l.Position(
                  topWrapperLineCount + scPos.getLine,
                  scPos.getCharacter
                )
            val fromScala: l.Position => l.Position =
              scalaPos =>
                new l.Position(
                  scalaPos.getLine - topWrapperLineCount,
                  scalaPos.getCharacter
                )

            def compilerPath = generatedPath
            def userPath     = userPath0

            // What Mill changes in the user code of build files, see MillUserCodeRewrites
            private val millRewrites =
              Option.when(generatedPath.last.endsWith(".mill")) {
                new MillUserCodeRewrites.Tracker(
                  generatedPath,
                  userPath0,
                  sourceItem.getTopWrapper,
                  sourceItem.getBottomWrapper
                )
              }

            @volatile private var lastRedirects = Seq.empty[MillUserCodeRewrites.Redirect]

            def update(
              content: String
            ): (Input.VirtualFile, l.Position => l.Position, AdjustLspData) = {
              val applied =
                millRewrites.map(_.current().apply(content))
              val rewrittenContent = applied.fold(content)(_.content)
              val actualContent =
                // FIXME Dirty hack, mark that in the BSP wrapped sources messages?
                // (Mill versions that comment out package clauses get them rewritten above)
                if (generatedPath.last.endsWith(".mill"))
                  rewrittenContent.linesIterator.zip(rewrittenContent.linesWithSeparators)
                    .map {
                      case (line, lineWithSep) =>
                        if (line.startsWith("package "))
                          lineWithSep.drop(line.length)
                        else
                          lineWithSep
                    }
                    .mkString
                else
                  rewrittenContent
              val beforeBottom   = sourceItem.getTopWrapper + actualContent
              val updatedContent = beforeBottom + sourceItem.getBottomWrapper

              // Queries on code Mill moved after the user code (like the parents of an
              // object `package`) go to where it got moved
              val redirects = applied.toSeq.flatMap { applied0 =>
                MillUserCodeRewrites.redirects(
                  applied0.changes,
                  sourceItem.getBottomWrapper,
                  beforeBottom.count(_ == '\n'),
                  beforeBottom.length - beforeBottom.lastIndexOf('\n') - 1
                )
              }
              lastRedirects = redirects
              val toScala0: l.Position => l.Position =
                if (redirects.isEmpty) toScala
                else
                  pos =>
                    redirects.iterator
                      .flatMap(_.toCompiler(pos.getLine, pos.getCharacter))
                      .nextOption()
                      .fold(toScala(pos))((line, char) => new l.Position(line, char))
              val fromScala0: l.Position => l.Position =
                if (redirects.isEmpty) fromScala
                else
                  pos =>
                    redirects.iterator
                      .flatMap(_.toUser(pos.getLine, pos.getCharacter))
                      .nextOption()
                      .fold(fromScala(pos))((line, char) => new l.Position(line, char))
              val adjustLspData = AdjustedLspData.create(
                generatedPath,
                userPath0,
                fromScala0
              )

              val inputPath =
                if (
                  generatedPath.last.endsWith(".scala") &&
                  !generatedPath.last.endsWith(".sc.scala")
                )
                  generatedPath / os.up / (generatedPath.last.stripSuffix(".scala") + ".sc.scala")
                else
                  generatedPath

              (
                // A URI, like other inputs handed to the presentation compiler - it gets passed
                // as is to it (see PresentationCompilers.compile), that fails on a bare path
                Input.VirtualFile(inputPath.toNIO.toUri.toASCIIString, updatedContent),
                toScala0,
                adjustLspData
              )
            }
            override def toCompilerLine(line: Int): Option[Int] =
              Some(line + topWrapperLineCount)
            override def toUserLine(line: Int): Option[Int] =
              Some(line - topWrapperLineCount).filter(_ >= 0)
            override def toUserPosition(line: Int, char: Int): Option[(Int, Int)] =
              lastRedirects.iterator
                .flatMap(_.toUser(line, char))
                .nextOption()
                .orElse(toUserLine(line).map((_, char)))
          }
        (item.getTarget, mappedSource)
      }

    for ((targetId, mappedSource) <- mappedSources)
      targetData.addMappedSource(targetId, mappedSource)

    for {
      item       <- sourcesRes.getItems.asScala
      sourceItem <- item.getSources.asScala
    }
      targetData.addSourceItem(sourceItem.getUri.osPathFromUri, item.getTarget)

    val depSourcesRes = postProcessDependencySourcesResult(
      maybeCached("buildTargetDependencySources") {
        buildServer
          .buildTargetDependencySources(new b.DependencySourcesParams(targetList))
          .get()
      },
      // only the targets whose scala-library we swapped need the sources of the new one
      scalacOptionsRes.getItems.asScala.map(_.getTarget).filter(substituteScalaLibrary).toSet
    )

    (workspaceBuildTargetsResp, targets0, sourcesRes, depSourcesRes, wrappedSourcesRes)
  }

  private def addDependencySources(
    data: TargetData,
    dependencySources: b.DependencySourcesResult
  ): Unit =
    // Track used Jars so that we can
    // remove cached symbols from Jars
    // that are not used
    for {
      item <- dependencySources.getItems.asScala
      _ = data.addDependencySourceItem(item)
      sourceUri <- Option(item.getSources).toList.flatMap(_.asScala)
    }
      data.addDependencySource(sourceUri.osPathFromUri, item.getTarget)

  private def indexDependencySources(
    dependencySources: Seq[(b.BuildTargetIdentifier, String)],
    symbolIndex: OnDemandSymbolIndex,
    scalaTargetMap: Map[b.BuildTargetIdentifier, b.ScalaBuildTarget],
    toplevelSymbolsCache: ToplevelSymbolsCache,
    ignoreToplevelSymbolsErrors: Boolean,
    interruptIndexing: () => Boolean
  )(implicit ctx: SourcePath.Context): Unit = {
    for ((targetId, sourceUri) <- dependencySources)
      if (!interruptIndexing())
        try {
          val path = sourceUri.osPathFromUri
          val svOpt = scalaTargetMap.get(targetId).map(_.getScalaVersion)
            .orElse {
              ScalaVersions.scalaBinaryVersionFromJarName(path.toNIO.getFileName.toString)
            }
          val dialectOpt = svOpt.map { sv =>
            ScalaVersions.dialectForScalaVersion(
              sv,
              includeSource3 = true
            )
          }
          if (path.isJar)
            addSourceJarSymbols(
              targetId,
              path,
              symbolIndex,
              toplevelSymbolsCache,
              dialectOpt,
              ignoreErrors = ignoreToplevelSymbolsErrors
            )
          else if (os.isDir(path))
            symbolIndex.addSourceDirectory(targetId.module, path.toAbsPath, dialectOpt)
          else
            logger.log(s"unexpected dependency (not a directory nor a JAR): $path")
        }
        catch {
          case e: ToplevelSymbolsCache.ToplevelSymbolsCacheException =>
            throw new Exception(s"Error processing $sourceUri", e)
          case NonFatal(e) if ignoreToplevelSymbolsErrors =>
            logger.log(s"error processing $sourceUri: $e")
            scribe.error(s"error processing $sourceUri", e)
        }
  }

  private def doExpireSymbolDocDefinitions(
    source: os.Path,
    target: b.BuildTargetIdentifier,
    dialectOpt: Option[Dialect]
  ): Unit =
    try {
      val sourceToIndex0 =
        server.bspData.mappedTo(target, source).map(_.compilerPath).getOrElse(source)
      if (os.exists(sourceToIndex0))
        // Since the `symbols` here are toplevel symbols,
        // we cannot use `symbols` for expiring the cache for all symbols in the source.
        server.symbolDocs.expireSymbolDefinition(
          target.module,
          sourceToIndex0.toAbsPath,
          dialectOpt
        )
    }
    catch {
      case NonFatal(e) =>
        scribe.error(source.toString(), e)
    }

  private def targetScalaVersionOpt(
    target: b.BuildTargetIdentifier,
    data: Seq[TargetData]
  ): Option[String] =
    data.iterator
      .flatMap(_.buildTargetInfo.get(target).iterator)
      .find(_ => true)
      .flatMap(_.asScalaBuildTarget)
      .map(_.getScalaVersion)

  private def sourceDialect(
    target: b.BuildTargetIdentifier,
    data: Seq[TargetData]
  ): Option[Dialect] =
    targetScalaVersionOpt(target, data).map { scalaVersion =>
      ScalaVersions.dialectForScalaVersion(
        scalaVersion,
        includeSource3 = true
      )
    }

  private def doIndexWorkspaceSourceSymbols(
    source: os.Path,
    sourceItem: Option[os.Path],
    target: b.BuildTargetIdentifier,
    data: Seq[TargetData]
  ): Unit = {

    val (symbols, methodSymbols, topLevelSymbols) =
      doIndexWorkspaceSourceSymbols0(source, sourceItem, target, data)

    for (tl <- topLevelSymbols)
      server.symbolIndex.addToplevelSymbol(
        tl.module,
        tl.relUri,
        tl.path,
        tl.symbol,
        tl.dialectOpt
      )

    server.symbolSearchIndex.didChange(source, symbols, methodSymbols)
  }

  private final case class TopLevelSymbol(
    module: GlobalSymbolIndex.Module,
    relUri: String,
    path: SourcePath,
    symbol: String,
    dialectOpt: Option[Dialect]
  )

  private def doIndexWorkspaceSourceSymbols0(
    source: os.Path,
    sourceItem: Option[os.Path],
    target: b.BuildTargetIdentifier,
    data: Seq[TargetData]
  ): (Seq[WorkspaceSymbolInformation], Seq[WorkspaceSymbolInformation], Seq[TopLevelSymbol]) =
    try {
      import scala.meta.internal.semanticdb.Scala.*
      val sourceToIndex0 =
        server.bspData.mappedTo(target, source).map(_.compilerPath).getOrElse(source)
      val symbols         = new ArrayBuffer[WorkspaceSymbolInformation]
      val methodSymbols   = new ArrayBuffer[WorkspaceSymbolInformation]
      val topLevelSymbols = new ArrayBuffer[TopLevelSymbol]

      if (os.exists(sourceToIndex0)) {
        val dialectOpt = sourceDialect(target, data)
        val reluri     = source.toIdeallyRelativeURI(sourceItem)
        val input      = sourceToIndex0.toInput
        SemanticdbDefinition.foreach(
          new Mtags()(using NopReportContext),
          input,
          dialectOpt,
          includeMembers = true,
          logger = logger.log(_)
        ) {
          case SemanticdbDefinition(info, occ, owner) =>
            if (info.isExtension)
              for (range <- occ.range)
                methodSymbols += WorkspaceSymbolInformation(
                  info.symbol,
                  info.kind,
                  range.toLsp
                )
            else if (info.kind.isRelevantKind)
              for (range <- occ.range)
                symbols += WorkspaceSymbolInformation(
                  info.symbol,
                  info.kind,
                  range.toLsp
                )

            if (
              sourceItem.isDefined &&
              !info.symbol.isPackage &&
              (owner.isPackage || source.isScalaScript)
            )
              topLevelSymbols += TopLevelSymbol(
                target.module,
                reluri,
                SourcePath.Standard(source.toNIO),
                info.symbol,
                dialectOpt
              )
        }(using NopReportContext)

        (symbols.toSeq, methodSymbols.toSeq, topLevelSymbols.toSeq)
      }
      else
        (Nil, Nil, Nil)
    }
    catch {
      case NonFatal(e) =>
        scribe.error(source.toString(), e)
        (Nil, Nil, Nil)
    }

  private def addSourceJarSymbols(
    targetId: b.BuildTargetIdentifier,
    path: os.Path,
    symbolIndex: OnDemandSymbolIndex,
    toplevelSymbolsCache: ToplevelSymbolsCache,
    dialectOpt: Option[Dialect],
    ignoreErrors: Boolean
  )(implicit ctx: SourcePath.Context): Unit = {

    def compute()(implicit ctx: SourcePath.Context): Seq[(String, os.SubPath)] = {
      var zf: ZipFile = null
      try {
        zf = new ZipFile(path.toIO)
        zf.entries()
          .asScala
          .iterator
          .flatMap { entry =>
            if (entry.getName.endsWith(".scala") || entry.getName.endsWith(".java")) {
              val sourcePath = SourcePath.ZipEntry(path.toNIO, entry.getName, entry.getTime)
              val subPath    = os.sub / entry.getName.split("/").toSeq
              val input      = sourcePath.toInput
              try
                symbolIndex
                  .indexSource(targetId.module, input, dialectOpt)
                  .topLevels
                  .iterator
                  .map(_ -> subPath)
              catch {
                case e: TokenizeException =>
                  throw new Exception(
                    s"Error parsing ${sourcePath.uri} with dialect $dialectOpt",
                    e
                  )
              }
            }
            else
              Nil
          }
          .toVector
      }
      catch {
        case e: java.util.zip.ZipException if ignoreErrors =>
          logger.log(s"Ignoring error when reading source JAR $path: $e")
          scribe.error(s"Ignoring error when reading source JAR $path", e)
          Vector.empty[(String, os.SubPath)]
      }
      finally
        if (zf != null)
          zf.close()
    }

    val viaCacheOpt = toplevelSymbolsCache.get(
      os.Path(path.toNIO, os.pwd),
      () =>
        compute()
          .groupBy(_._1)
          .map { case (key, values) => key -> values.map(_._2) }
    )
    val toplevels =
      try
        viaCacheOpt
          .map(_.toVector.flatMap { case (key, values) => values.map(key -> _) })
          .getOrElse(compute())
          .toList
          .map {
            case (sym, subPath) =>
              (sym, SourcePath.ZipEntry(path.toNIO, subPath.segments.mkString("/"), -1))
          }
      catch {
        case e: java.util.zip.ZipException =>
          logger.log(s"Ignoring error when reading source JAR $path: $e")
          scribe.error(s"Ignoring error when reading source JAR $path", e)
          Nil
      }

    try symbolIndex.addIndexedSourceJar(targetId.module, path.toAbsPath, toplevels, dialectOpt)
    catch {
      case e: java.util.zip.ZipException =>
        logger.log(s"Ignoring error when reading source JAR $path: $e")
        scribe.error(s"Ignoring error when reading source JAR $path", e)
    }
  }

  private def jarOf(org: String, name: String, ver: String) = {
    val files = coursierapi.Fetch.create()
      .addDependencies(coursierapi.Dependency.of(org, name, ver).withTransitive(false))
      .fetch()
      .asScala
      .toList
    assert(files.length == 1)
    files.head.toPath.toUri.toASCIIString
  }
  private lazy val scalaLibraryJar =
    jarOf("org.scala-lang", "scala-library", Properties.versionNumberString)

  // Sources of scalaLibraryJar, None if they can't be fetched
  private lazy val scalaLibrarySourcesJar: Option[String] =
    try {
      val files = coursierapi.Fetch.create()
        .addDependencies(
          coursierapi.Dependency
            .of("org.scala-lang", "scala-library", Properties.versionNumberString)
            .withTransitive(false)
        )
        .withClassifiers(Set("sources").asJava)
        .fetch()
        .asScala
        .toList
      files match {
        case List(file) => Some(file.toPath.toUri.toASCIIString)
        case _ =>
          scribe.warn(s"Expected one scala-library sources JAR, got $files")
          None
      }
    }
    catch {
      case NonFatal(e) =>
        scribe.warn("Could not fetch scala-library sources", e)
        None
    }

  private def classPathMillHack(
    classDir: String,
    classPath: List[String],
    workspace: os.Path
  ): Option[List[String]] = {
    val usesCompiledClassesAndSemanticDbFilesDest = {
      val classDir0 = classDir.osPathFromUri
      classDir0.startsWith(workspace) &&
      classDir0.subRelativeTo(workspace).segments.contains("compiledClassesAndSemanticDbFiles.dest")
    }
    if (usesCompiledClassesAndSemanticDbFilesDest) {
      var didUpdateClasspath = false
      val maybeUpdatedClasspath = classPath.map { uri =>
        var uri0 = uri
        val path = uri.osPathFromUri
        if (path.startsWith(workspace)) {
          val subPath = path.subRelativeTo(workspace)
          if (subPath.endsWith(os.rel / "compile.dest/classes") && !os.exists(path)) {
            val updatedSubPath = subPath / os.up / os.up / "compiledClassesAndSemanticDbFiles.dest"
            val updatedPath    = workspace / updatedSubPath
            didUpdateClasspath = true
            uri0 = updatedPath.toNIO.toUri.toASCIIString
          }
        }
        uri0
      }
      if (didUpdateClasspath) Some(maybeUpdatedClasspath)
      else None
    }
    else
      None
  }

  private def isSubstitutableScalaLibrary(fileName: String): Boolean =
    fileName.startsWith("scala-library-") &&
    fileName.endsWith(".jar")
  private def isScala3Library3(fileName: String): Boolean =
    fileName.endsWith(".jar") && {
      fileName.startsWith("scala3-library_3-") ||
      fileName.startsWith("scala3-library_sjs1_3-")
    }

  /** @param substituteScalaLibrary
    *   whether to swap the scala-library JAR of a build target for the one of the Scala version
    *   Plasmon runs on, which the Scala 3 presentation compiler needs (the Scala 2 one can't read
    *   it)
    */
  private def postProcessScalacOptionResult(
    res: b.ScalacOptionsResult,
    extraCp: List[String],
    millHack: Boolean,
    workspace: os.Path,
    substituteScalaLibrary: b.BuildTargetIdentifier => Boolean
  ): b.ScalacOptionsResult = {
    for (item <- res.getItems.asScala.toList) {
      var didUpdateClasspath = false
      val substitute         = substituteScalaLibrary(item.getTarget)
      var updatedClasspath = item.getClasspath.asScala.toList.flatMap { elem =>
        val path = elem.osPathFromUri
        if (substitute && isSubstitutableScalaLibrary(path.last)) {
          didUpdateClasspath = true
          Seq(scalaLibraryJar)
        }
        else if (substitute && isScala3Library3(path.last)) {
          didUpdateClasspath = true
          // Removing scala3-library_3
          Nil
        }
        else
          Seq(elem)
      }
      if (millHack)
        for (cp <- classPathMillHack(item.getClassDirectory, updatedClasspath, workspace)) {
          didUpdateClasspath = true
          updatedClasspath = cp
        }
      if (extraCp.nonEmpty) {
        didUpdateClasspath = true
        updatedClasspath = updatedClasspath ::: extraCp
      }
      if (didUpdateClasspath)
        item.setClasspath(updatedClasspath.asJava)
    }
    res
  }

  /** Adds the sources of the scala-library the presentation compiler uses, after the build's own
    *
    * postProcessScalacOptionResult swaps the scala-library JAR of Scala targets for the one of the
    * Scala version Plasmon runs on (and drops scala3-library_3), so the presentation compiler
    * resolves standard library symbols from that JAR. Some of them don't exist in the build's
    * scala-library, like the Char / Int extensions of Scala 3.8+: their definitions can only be
    * found in the sources of the newer one.
    *
    * These sources come last, so that definitions found in the build's own scala-library still
    * point there (when the same file is found in several source JARs, the first one wins, see
    * PatchedSymbolIndex). Replacing the build's sources isn't an option: Scalameta can't parse many
    * files of recent scala-library sources (capture checking syntax), so their members would lose
    * their definitions and Scaladoc.
    */
  private def postProcessDependencySourcesResult(
    res: b.DependencySourcesResult,
    scalaTargets: Set[b.BuildTargetIdentifier]
  ): b.DependencySourcesResult = {
    for {
      item <- res.getItems.asScala.toList
      if scalaTargets.contains(item.getTarget)
      sources <- Option(item.getSources).map(_.asScala.toList)
      if sources.exists(uri => isSubstitutableScalaLibrarySources(uri.osPathFromUri.last))
      pcSources <- scalaLibrarySourcesJar
      if !sources.contains(pcSources)
    }
      item.setSources((sources :+ pcSources).asJava)
    res
  }

  private def isSubstitutableScalaLibrarySources(fileName: String): Boolean =
    fileName.startsWith("scala-library-") && fileName.endsWith("-sources.jar")

  private def postProcessJavacOptionResult(
    res: b.JavacOptionsResult,
    extraCp: List[String],
    millHack: Boolean,
    workspace: os.Path
  ): b.JavacOptionsResult = {
    for (item <- res.getItems.asScala.toList) {
      var didUpdateClasspath = false
      var updatedClasspath   = item.getClasspath.asScala.toList
      if (millHack)
        for (cp <- classPathMillHack(item.getClassDirectory, updatedClasspath, workspace)) {
          didUpdateClasspath = true
          updatedClasspath = cp
        }
      if (extraCp.nonEmpty) {
        didUpdateClasspath = true
        updatedClasspath = updatedClasspath ::: extraCp
      }
      if (didUpdateClasspath)
        item.setClasspath(updatedClasspath.asJava)
    }
    res
  }
}

object IndexerActor {

  /** Where the BSP data of the build servers of `workingDir` is cached */
  def bspDataCache(workingDir: os.Path): os.Path =
    workingDir / Directories.state / "cache/bsp"

  /** Where the BSP data of `info` is cached, in the layout [[plasmon.bsp.ReplayBuildServer]] reads.
    * `None` for build servers outside of `workingDir`, whose data isn't cached.
    */
  def bspDataCacheDir(
    bspDataCache: os.Path,
    workingDir: os.Path,
    info: BuildServerInfo
  ): Option[os.Path] =
    Option.when(info.workspace.startsWith(workingDir)) {
      bspDataCache / info.cacheKey / info.workspace.subRelativeTo(workingDir)
    }
  final class IndexingInterruptedException extends Exception("Indexing interrupted")

  sealed abstract class Message extends Product with Serializable {

    /** Whether this message, waiting to be processed, should stop an ongoing indexing run */
    def interruptsIndexing: Boolean =
      this match {
        case _: Message.Index | Message.InterruptIndexing => true
        case _                                            => false
      }
  }
  object Message {
    case object InterruptIndexing extends Message
    final case class Index(
      targets: Map[BuildServerInfo, Seq[b.BuildTargetIdentifier]],
      toplevelCacheOnly: Option[Boolean],
      ignoreToplevelSymbolsErrors: Option[Boolean],
      persistTo: Option[os.Path],
      onDone: Option[Try[Unit] => Unit],
      mayReadFromBspCache: Boolean
    ) extends Message
    object Index {
      def sum(first: Index, others: Seq[Index]): Index = {
        var main      = first
        var persistTo = first.persistTo
        var onDone    = first.onDone
        for (msg <- others) {
          main = msg
          persistTo = msg.persistTo.orElse(persistTo)
          for (f <- msg.onDone)
            onDone = Some {
              onDone match {
                case Some(onDone0) =>
                  res => {
                    onDone0(res)
                    f(res)
                  }
                case None => f
              }
            }
        }
        main.copy(persistTo = persistTo, onDone = onDone)
      }
    }
    final case class ExpireSymbolDocDefinitions(
      source: os.Path,
      target: b.BuildTargetIdentifier,
      data: Seq[TargetData]
    ) extends Message
    final case class IndexWorkspaceSourceSymbols(
      source: os.Path,
      sourceItem: Option[os.Path],
      target: b.BuildTargetIdentifier,
      data: Seq[TargetData]
    ) extends Message
  }
}
