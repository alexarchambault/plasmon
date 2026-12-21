package plasmon

import ch.epfl.scala.bsp4j as b
import com.github.plokhotnyuk.jsoniter_scala.core.{
  JsonReader,
  JsonValueCodec,
  JsonWriter
}
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import org.eclipse.lsp4j as l
import plasmon.PlasmonEnrichments.*
import plasmon.bsp.{
  BspServers,
  BspServersActor,
  BspServersServerLike,
  BuildTool,
  PlasmonBuildClientImpl
}
import plasmon.ide.*
import plasmon.index.{
  BspData,
  IndexerServerLike,
  ReferenceIndex,
  SymbolSearchIndex
}
import plasmon.languageclient.*
import plasmon.pc.{
  InlayHintsOptions,
  JdkClasses,
  NopReportContext,
  PresentationCompilers,
  RemotePcHost,
  SourcepathMode
}
import plasmon.render.JsonCodecs.given
import plasmon.semdb.{
  InteractiveSemanticdbs,
  JavaInteractiveSemanticdb,
  SemanticdbIndexer,
  Semanticdbs
}
import plasmon.status.StatusActor
import plasmon.watch.{FileWatcher, WatchEvent}

import java.nio.file.NoSuchFileException
import java.util.concurrent.{CompletableFuture, TimeUnit}

import scala.collection.immutable.ListMap
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters.*
import scala.meta.Dialect
import scala.meta.internal.semanticdb as s
import scala.meta.internal.metals.{
  ClasspathSearch,
  Docstrings,
  ExcludedPackagesHandler,
  JdkSources
}
import scala.meta.internal.mtags.{
  GlobalSymbolIndex,
  IndexingExceptions,
  Mtags,
  OnDemandSymbolIndex,
  OpenClassLoader,
  SourcePath,
  SymbolIndexBucket,
  SymbolLocation
}
import scala.meta.internal.jpc.{CustomFileManager, JavaMetalsCompiler}
import scala.meta.internal.pc.PresentationCompilerConfigImpl
import scala.meta.parsers.ParseException
import scala.meta.tokenizers.TokenizeException
import scala.reflect.ClassTag
import scala.util.{Failure, Success}

// Many things here inspired by https://github.com/scalameta/metals/blob/030641d97ca5b982144898a54c3b60b2c08b9614/metals/src/main/scala/scala/meta/metals/MetalsLanguageServer.scala
// and earlier version of that file

/** All that's needed to answer official / spec LSP requests
  *
  * This knows nothing about build import, BSP servers, etc. This only interacts with builds via
  * `bspData` and `isCurrentlyCompiling`.
  */
final class Server(
  val javaHome: os.Path,
  val bloopJavaHome: () => os.Path,
  val workspaceOpt: () => Option[os.Path],
  val pools: ServerThreadPools,
  val workingDir: os.Path,
  onBuildTargetDidChange: b.DidChangeBuildTarget => Unit,
  reIndex: () => Unit,
  val logJsonrpcInput: Boolean,
  val tools: BuildTool.Tools,
  val enableBestEffortMode: Boolean,
  val reindexSource: os.Path => Unit,
  scala2Compat: Boolean,
  val sourcepath: Option[SourcepathMode],
  val stopBuildToolAfterLoad: Boolean = false,
  val jdkClasses: JdkClasses = JdkClasses.default
) extends IndexerServerLike with BspServersServerLike with AutoCloseable {

  /** The kinds of inlay hints `textDocument/inlayHint` requests get (none by default)
    *
    * Set from the command line, then from the initialization options and the settings of the
    * client.
    */
  @volatile var inlayHintsOptions: InlayHintsOptions = InlayHintsOptions.empty

  private var initializeParamsOpt0 = Option.empty[l.InitializeParams]
  def setInitializeParams(params: l.InitializeParams): Unit = {
    initializeParamsOpt0 = Some(params)

    if (isLanguageClientInstantiated)
      languageClient.underlying = underlyingLanguageClient()
  }

  /** Whether the client shows VS Code `$(name)` icon markers in labels (code lens titles, …).
    *
    * Like in Metals, the `icons` initialization option tells: `"vscode"`, or no value (what the VS
    * Code extension sends), keeps them; anything else (`"none"`, …) has them stripped.
    */
  def clientRendersCodicons: Boolean =
    initializeParamsOpt0
      .flatMap(params => Option(params.getInitializationOptions))
      .collect {
        case obj: com.google.gson.JsonObject => obj
      }
      .flatMap(obj => Option(obj.get("icons")))
      .filter(elem => elem.isJsonPrimitive && elem.getAsJsonPrimitive.isString)
      .forall(_.getAsString == "vscode")

  var onShutdown = Seq.empty[() => Unit]
  var onExit     = Seq.empty[() => Unit]

  /** Run Scala 2 presentation compilers, per Scala binary version, started when one is first needed
    */
  lazy val scala2PcHosts: Map[String, RemotePcHost] =
    RemotePcHost.scala2Hosts(javaHome)

  def shutdown(): CompletableFuture[Unit] = {
    bspServers.close()
    scala2PcHosts.values.foreach(_.close())
    onShutdown.foreach(_())
    var exited = false
    onExit = onExit :+ { () =>
      exited = true
    }
    // not the right scheduler…
    pools.pcThreadStopScheduler.schedule(
      new Runnable {
        def run(): Unit =
          if (!exited)
            onExit.foreach(_())
      },
      1L,
      TimeUnit.SECONDS
    )
    CompletableFuture.completedFuture(())
  }

  def exit(): Unit = {
    onExit.foreach(_())
  }

  private var indexerState0     = List.empty[String]
  private var indexerLoggerOpt0 = Option.empty[Logger]
  def updateIndexerState(state: List[String], loggerOpt: Option[Logger]): Unit = {
    indexerState0 = state
    indexerLoggerOpt0 = loggerOpt
    refreshStatus()
  }
  def currentIndexerState(): (List[String], Option[Logger]) =
    (indexerState0, indexerLoggerOpt0)

  // STATE
  /** What the server is restoring of what it had persisted - build servers, then modules.
    *
    * Started at initialization and left to run in the background, so that a client doesn't wait on
    * it. Whoever needs the workspace to be in the state it was left in has to wait for this: until
    * it completes, the server looks like one with nothing loaded (see
    * [[plasmon.servercommand.AutoLoad]]).
    */
  @volatile private var persistedImport0: Future[Unit] = Future.unit
  def persistedImport: Future[Unit]                    = persistedImport0
  def setPersistedImport(f: Future[Unit]): Unit = {
    persistedImport0 = f
  }

  // STATE
  /** Manual or automatic mode, see [[AutoMode]]. Set right after the indexer is created, which it
    * needs - `None` before that.
    */
  @volatile var autoModeOpt: Option[AutoMode] = None

  // STATE
  lazy val bspServers: BspServers = {
    val instance = new BspServers(
      Some(workingDir / Directories.state / "build-servers.json"),
      this,
      pools.bspServersActorContext
    )
    instance.onStateChange { (_, _) =>
      refreshStatus()
    }
    instance
  }

  // STATE
  // can't use workspace value here?
  val bspData: BspData = new BspData(workingDir, bspServers)

  // stateful
  private[plasmon] var isLanguageClientInstantiated = false
  private[plasmon] def underlyingLanguageClient(): PlasmonLanguageClient =
    (clientOpt, initializeParamsOpt0) match {
      case (Some(client), Some(initializeParams)) =>
        new PlasmonConfiguredLanguageClient(client, initializeParams)(using pools.configLcEc)
      case _ =>
        PlasmonNoopLanguageClient
    }
  lazy val languageClient: PlasmonDelegatingLanguageClient = {
    isLanguageClientInstantiated = true
    new PlasmonDelegatingLanguageClient(underlyingLanguageClient())
  }

  val workspace: () => os.Path =
    () => workspaceOpt().getOrElse(sys.error("no workspace"))

  private[plasmon] var clientOpt: Option[PlasmonLanguageClient] = None
  def setClient(client: PlasmonLanguageClient): Unit = {
    clientOpt = Some(client)
    if (isLanguageClientInstantiated)
      languageClient.underlying = underlyingLanguageClient()
  }

  val loggerManager = Logger.Manager.create { channel =>
    // send empty line to trigger output channel creation on client
    for (client <- clientOpt)
      client.log(
        PlasmonLanguageClient.LogMessage(
          channel.id,
          channel.label,
          List().asJava
        )
      )

    line =>
      val clientOpt0 = clientOpt

      val extra = if (clientOpt0.isEmpty) " (not sent to client)" else ""
      scribe.info(s"${channel.label}$extra: $line")

      // FIXME Keep messages until we have a client?
      for (client <- clientOpt0)
        client.log(
          PlasmonLanguageClient.LogMessage(
            channel.id,
            channel.label,
            List(line).asJava
          )
        )
  }

  // STATE
  lazy val editorState: EditorState = {
    val buffers = Buffers()
    new EditorState(
      buffers,
      None,
      new MutableMd5Fingerprints,
      new Trees(buffers, bspData)
    )
  }

  // STATE
  lazy val compilations = new Compilations(
    bspData,
    afterSuccessfulCompilation = postCompilation(_),
    onStartCompilation = () => {
      refreshStatus()
      scribe.info("nothing on start compilation (not implemented)")
    },
    bestEffortEnabled = enableBestEffortMode
  )(using pools.compilationEc)

  lazy val jdkCp: Seq[os.Path] = {
    val cp = jdkClasses.classPath(javaHome)
    if (cp.isEmpty)
      scribe.warn(
        s"No ${jdkClasses.description} found in Java home dir $javaHome, " +
          "presentation compilers won't find JDK classes"
      )
    else
      scribe.info(
        s"Reading JDK classes from ${cp.map(_.relativeTo(javaHome)).mkString(", ")} in $javaHome"
      )
    cp
  }

  lazy val jdkSources =
    JdkSources(Some(javaHome.toString)) match {
      case Left(err) =>
        scribe.warn(
          s"No JDK sources found under $javaHome (tried ${err.candidates.mkString(", ")})"
        )
        None
      case Right(path) =>
        Some(path.toOs)
    }

  private[plasmon] lazy val jdkContext = new SourcePath.Context

  private def newJavaFileManager(): CustomFileManager =
    new CustomFileManager(
      jdkCp.map(_.toNIO),
      JavaMetalsCompiler.COMPILER.getStandardFileManager(null, null, null),
      jdkContext
    )

  private[plasmon] lazy val javaFileManager = newJavaFileManager()

  private lazy val presentationCompilerConfig: PresentationCompilerConfigImpl =
    PresentationCompilerConfigImpl()

  // STATE
  lazy val presentationCompilers: PresentationCompilers = new PresentationCompilers(
    workspace = workingDir, // TODO by-name
    javaHome = javaHome,
    javaFileManager = () => javaFileManager,
    config0 = presentationCompilerConfig,
    bspData = bspData,
    buffers = editorState.buffers,
    symbolDocs = symbolDocs,
    symbolSearchIndex = symbolSearchIndex,
    patchedSymbolIndex = patchedSymbolIndex,
    index = symbolIndex,
    sh = pools.pcThreadStopScheduler,
    completionItemPriority = () => referenceIndex.completionItemPriority,
    javaUserLoggerMaker = targetId =>
      loggerManager.create(
        s"java-presentation-compiler-$targetId",
        s"Java Presentation Compiler $targetId"
      ).consumer,
    loggerManager = loggerManager,
    refreshStatus = refreshStatus,
    languageClient = languageClient,
    scala2Compat = scala2Compat,
    sourcepath = sourcepath,
    scala2PcHosts = scala2PcHosts,
    emitDiagnostics = { (_, module, uri, diags, code, _) =>
      val path = uri.toOsPath
      bspData.inverseSources(path) match {
        case Some(targetId) =>
          bspData.buildClientOf(targetId) match {
            case Some(client) =>
              client.onPcDiagnostics(module, path, diags, code)
            case None =>
              scribe.warn(
                s"No build client found for target ${targetId.getUri} of $path that we got ${diags.length} diagnostic(s) for"
              )
          }
        case None =>
          scribe.warn(s"No target ID found for $path that we got ${diags.length} diagnostic(s) for")
      }
    }
  )(using pools.compilerEces)

  // stateless
  def patchedSymbolIndex: PatchedSymbolIndex = new PatchedSymbolIndex(
    symbolIndex,
    workingDir,
    editorState.buffers,
    () => semanticdbs,
    editorState.trees,
    saveDefFileToDisk = true,
    bspData
  )

  def createBuildClient(buildToolId: String, buildToolName: String): PlasmonBuildClientImpl = {
    val client = new PlasmonBuildClientImpl(
      languageClient,
      editorState.buffers,
      editorState.trees,
      onBuildTargetDidChangeFunc = params =>
        if (params.getChanges.asScala.nonEmpty) {
          scribe.info(s"Some build targets changed ($params)")
          // The presentation compilers of these targets may have read their former class path
          // or byte code already. Build servers that compile targets on their own (rather than
          // upon our compile requests, after which we reset these compilers already, see
          // postCompilation) only tell us via these notifications.
          if (autoCompile)
            for (change <- params.getChanges.asScala)
              presentationCompilers.reset(change.getTarget)
          onBuildTargetDidChange(params)
        },
      buildToolId,
      buildToolName
    )
    client.onProgress { _ =>
      refreshStatus()
    }
    client
  }

  // STATE
  lazy val parserQueue = new ParserQueue(editorState.buffers, editorState.trees)

  // stateless
  private lazy val javaInteractiveSemanticdb =
    JavaInteractiveSemanticdb.create(
      // javac hands options such as -cp or -sourcepath to its file manager, which keeps them,
      // so each run gets its own file manager, rather than sharing the presentation compiler's
      () => newJavaFileManager(),
      workspace() /* TODO by-name */,
      workingDir,
      bspData,
      loggerManager.create("java-interactive", "Java Interactive").consumer
    )

  def computeInteractiveSemanticdb(
    path: os.Path,
    source: String,
    targetId: b.BuildTargetIdentifier
  ): s.TextDocument =
    if (path.isJavaFilename)
      javaInteractiveSemanticdb.textDocument(path, source, Some(targetId))
    else
      presentationCompilers.semanticdbTextDocument(path, source, targetId)

  // STATE
  // EVENT SOURCE: new semanticdb available for file
  lazy val interactiveSemanticdbs: InteractiveSemanticdbs =
    new InteractiveSemanticdbs(
      workingDir,
      editorState.buffers,
      onNewSemanticdb = onNewSemanticdb(_, _, _),
      computeInteractiveSemanticdb = computeInteractiveSemanticdb(_, _, _)
    )

  def semanticdbs: Semanticdbs = interactiveSemanticdbs

  // STATE
  // EVENT: upon unloading targets, do some clean-up
  lazy val referenceIndex = new ReferenceIndex(
    workingDir,
    () => semanticdbs,
    editorState.buffers,
    symbolIndex,
    editorState.trees,
    bspData,
    presentationCompilers
  )(using pools.referenceProviderEc)

  var indexerLogger = Option.empty[Logger]

  // stateless
  private def semanticDBIndexer = new SemanticdbIndexer(
    List(
      referenceIndex
      // implementationProvider,
      // testProvider
    ),
    bspData,
    workspace(), // TODO by-name
    indexerLogger.map(_.consumer).getOrElse(_ => ())
  )

  // STATE
  lazy val symbolIndex: OnDemandSymbolIndex =
    OnDemandSymbolIndex.empty(
      javaHome.toNIO,
      new Mtags()(using NopReportContext),
      onError = {
        case e @ (_: ParseException | _: TokenizeException) =>
          scribe.error("Ignoring parsing error", e)
        case e: IndexingExceptions.InvalidJarException =>
          scribe.warn(s"Ignoring invalid jar error for ${e.path}", e)
        case e: IndexingExceptions.PathIndexingException =>
          scribe.error(s"Ignoring issues while parsing: ${e.path}", e)
        case e: IndexingExceptions.InvalidSymbolException =>
          scribe.error(s"Ignoring error while searching for `${e.symbol}`", e)
        case e: NoSuchFileException =>
          // only comes for badly configured jar with `/Users` path added.
          scribe.warn("Ignoring index error", e)
        case e: Throwable =>
          scribe.error("Ignoring unexpected error during source scanning", e)
      },
      sourceJars = () => new OpenClassLoader,
      toIndexSource = (target, path) => {
        val mappedToOpt = bspData
          .mappedTo(new b.BuildTargetIdentifier(target.targetId), path.toOs)
        mappedToOpt match {
          case Some(mappedTo) =>
            val adjustBack = (range: s.Range) => {
              val newStartLineOpt = mappedTo.toUserLine(range.startLine).filter(_ >= 0)
              val newEndLineOpt   = mappedTo.toUserLine(range.endLine).filter(_ >= 0)
              (newStartLineOpt, newEndLineOpt) match {
                case (Some(newStartLine), Some(newEndLine)) =>
                  Some(s.Range(newStartLine, range.startCharacter, newEndLine, range.endCharacter))
                case _ =>
                  None
              }
            }
            (mappedTo.compilerPath.toAbsPath, adjustBack)
          case None =>
            (path.toOs.toAbsPath, Some(_))
        }
      }
    )(using NopReportContext)

  // STATE
  lazy val symbolSearchIndex = new SymbolSearchIndex(
    workingDir,
    javaHome,
    bspData,
    index = symbolIndex,
    saveClassFileToDisk = true,
    excludedPackageHandler = () => ExcludedPackagesHandler.default,
    classpathSearchIndexer = ClasspathSearch.Indexer.default
  )

  // STATE
  lazy val symbolDocs = new Docstrings(symbolIndex, () => symbolIndex.mtags)

  val status = new Status(this)

  val statusActor = new StatusActor(
    languageClient,
    status,
    30.milliseconds,
    pools.statusActorScheduler
  )(using pools.statusActorContext)

  def refreshStatusDetails(): Future[Option[(os.Path, Seq[PlasmonLanguageClient.StatusUpdate])]] = {
    val p = Promise[Option[(os.Path, Seq[PlasmonLanguageClient.StatusUpdate])]]()
    statusActor.send(
      StatusActor.Message.RefreshStatus(
        onDone = Some(res => p.complete(res))
      )
    )
    p.future
  }

  def refreshStatus(): Unit =
    refreshStatusDetails().onComplete {
      case Success(_) =>
      case Failure(ex) =>
        scribe.error("Failed to refresh status", ex)
    }(using pools.dummyEc)

  def close(): Unit = {
    scribe.info(s"Closing $this")
    bspServers.close()
    scala2PcHosts.values.foreach(_.close())
  }

  lazy val fileWatcher: FileWatcher =
    new FileWatcher(
      () => workingDir,
      bspData,
      watchFilter = {
        val bspDir = workingDir / ".bsp"
        path =>
          val name = path.last
          name.endsWith(".scala") || name.endsWith(".java") || name.endsWith(".semanticdb") ||
          path.startsWith(bspDir)
      },
      preprocessWatchEvent = event =>
        event match {
          case event0: WatchEvent.Delete if event0.path.isScalaOrJava =>
            val compileEventOpt = bspData.inverseSources(event0.path).map { id =>
              WatchEvent.Compile(GlobalSymbolIndex.BuildTarget(id.getUri))
            }
            Seq(event) ++ compileEventOpt.toSeq
          case event0: WatchEvent.CreateOrModify
              if event0.path.isScalaOrJava && !os.isDir(event0.path) =>
            if (!editorState.buffers.contains(event0.path))
              fileChangedOrCreatedUpdateState(event0.path, true)
            // Future(indexer.reindexWorkspaceSources(List(path)))(???),
            val extraEvents = bspData.inverseSources(event0.path).toSeq.flatMap { id =>
              val target = GlobalSymbolIndex.BuildTarget(id.getUri)
              Seq(
                if (sourcepath.nonEmpty) WatchEvent.ReloadSource(target, event0.path)
                else WatchEvent.Compile(target),
                WatchEvent.ComputeInteractiveSemanticdb(target, event0.path)
              )
            }
            Seq(event) ++ extraEvents
          case event0: WatchEvent.Overflow if event0.path.isScalaOrJava && !os.isDir(event0.path) =>
            if (!editorState.buffers.contains(event0.path))
              fileChangedOrCreatedUpdateState(event0.path, false)
            // Future(indexer.reindexWorkspaceSources(List(path)))(???),
            val extraEvents = bspData.inverseSources(event0.path).toSeq.flatMap { id =>
              val target = GlobalSymbolIndex.BuildTarget(id.getUri)
              Seq(
                WatchEvent.Compile(target),
                WatchEvent.ComputeInteractiveSemanticdb(target, event0.path)
              )
            }
            Seq(event) ++ extraEvents
          case _ =>
            Seq(event)
        },
      onFileWatchEvent = events =>
        events.foreach {
          case event: WatchEvent.Delete if event.path.isScalaOrJava =>
            if (!editorState.buffers.contains(event.path))
              editorState.fingerprints.removeIfDeleted(event.path)
            for (buildClient <- bspServers.list.flatMap(_._2).map(_.client))
              buildClient.didDelete(event.path)
          case event: WatchEvent.Compile =>
            val targetId = new b.BuildTargetIdentifier(event.targetId.targetId)
            if (sourcepath.nonEmpty)
              resetSourcepathCompilers(targetId)
            else if (compilations.canCompile(targetId))
              compilations
                .compileTarget(targetId)
                .onComplete {
                  case Success(_) =>
                  case Failure(ex) =>
                    scribe.error(
                      s"Error compiling target ${event.targetId.targetId} upon file watch event",
                      ex
                    )
                }(using pools.dummyEc)
          case event: WatchEvent.ReloadSource =>
            onSourcepathFileChanged(event.path).onComplete {
              case Success(_) =>
              case Failure(ex) =>
                scribe.error(s"Error reloading ${event.path} upon file watch event", ex)
            }(using pools.dummyEc)
          case event: WatchEvent.ComputeInteractiveSemanticdb =>
            Future {
              interactiveSemanticdbs.textDocument(event.path, event.targetId)
            }(using pools.indexingEc).onComplete {
              case Success(_) =>
              case Failure(ex) =>
                scribe.error(
                  s"Error computing semanticdb with presentation compiler of ${event.targetId} for ${event.path}",
                  ex
                )
            }(using pools.dummyEc)
          case event: WatchEvent.CreateOrModify
              if event.path.isScalaOrJava && !os.isDir(event.path) =>
            if (!editorState.buffers.contains(event.path))
              bspData.onCreate(event.path)
          case event: WatchEvent.Overflow if event.path.isScalaOrJava && !os.isDir(event.path) =>
          // nothing to do
          case event: WatchEvent.CreateOrModify if event.path.isSemanticdb =>
            Future {
              val it =
                bspData
                  .allScala
                  .filter(target => event.path.startsWith(target.classDirectory))
                  .map(_.id) ++
                  bspData
                    .allJava
                    .filter(target => event.path.startsWith(target.classDirectory))
                    .map(_.id)
              for (targetId <- it)
                semanticDBIndexer.onChange(
                  GlobalSymbolIndex.BuildTarget(targetId.getUri),
                  event.path
                )
            }(using pools.indexingEc).onComplete {
              case Success(_) =>
              case Failure(ex) =>
                scribe.error(s"Error updating semanticdb for ${event.path}", ex)
            }(using pools.indexingEc)
          case event: WatchEvent.Delete if event.path.isSemanticdb =>
            Future {
              semanticDBIndexer.onDelete(event.path)
            }(using pools.indexingEc).onComplete {
              case Success(_) =>
              case Failure(ex) =>
                scribe.error(s"Error updating semanticdb for ${event.path}", ex)
            }(using pools.indexingEc)
          case event: WatchEvent.Overflow if event.path.isSemanticdb =>
            Future {
              semanticDBIndexer.onOverflow(event.path)
            }(using pools.indexingEc).onComplete {
              case Success(_) =>
              case Failure(ex) =>
                scribe.error(s"Error updating semanticdb for ${event.path}", ex)
            }(using pools.indexingEc)
          case WatchEvent.Reindex =>
            reIndex()
          case other =>
            scribe.warn(s"Unhandled watch event $other")
        }
    )(using pools.fileWatcherEc)

  private def fileChangedOrCreatedUpdateState(path: os.Path, created: Boolean): Unit = {
    if (created)
      editorState.fingerprints.add(path, os.read(path))
  }

  private def onNewSemanticdb(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    semdb: s.TextDocument
  ) =
    semanticDBIndexer.onChange(module, path, semdb)

  /** Whether modules get built on their own accord - upon a file being opened or saved, say.
    *
    * Not with a source path: presentation compilers read the workspace's modules from their sources
    * then, and don't need built output. Explicit compile requests still go through.
    */
  def autoCompile: Boolean = sourcepath.isEmpty

  /** The targets whose presentation compilers read `targetId` from its sources, with a source path:
    * `targetId`'s own, and those of the targets depending on it.
    */
  private def sourcepathReaders(targetId: b.BuildTargetIdentifier): Set[b.BuildTargetIdentifier] =
    bspData.allInverseDependencies(targetId).toSet + targetId

  /** With a source path, presentation compilers read `targetId` from its sources rather than from
    * built output. Once those changed in ways a compiler can't take in on the fly - a file gone,
    * events lost - the compilers that read them are started over.
    */
  def resetSourcepathCompilers(targetId: b.BuildTargetIdentifier): Unit =
    if (sourcepath.nonEmpty)
      for (id <- sourcepathReaders(targetId))
        presentationCompilers.reset(id)

  /** With a source path, has the presentation compilers reading `path`'s target pick up what `path`
    * now holds on disk, having been saved or otherwise changed.
    *
    * Each loaded compiler reads the file afresh and re-enters what it defines, in place. One that
    * can't get away with that - a definition it used to know is gone, or the file is not on its
    * source path yet, having just been created - is started over instead.
    */
  def onSourcepathFileChanged(path: os.Path): Future[Unit] =
    if (sourcepath.isEmpty) Future.successful(())
    else
      bspData.inverseSources(path) match {
        case None =>
          Future.successful(())
        case Some(targetId) =>
          implicit val ec: ExecutionContext = pools.dummyEc
          Future
            .traverse(sourcepathReaders(targetId).toSeq) { id =>
              presentationCompilers.reloadSourcepathFile(id, path).map { needsReset =>
                if (needsReset) {
                  scribe.info(
                    s"Starting presentation compiler of ${id.getUri} over after $path changed"
                  )
                  presentationCompilers.reset(id)
                }
              }
            }
            .map(_ => ())
      }

  private def postCompilation(targetIds: Seq[b.BuildTargetIdentifier]): Unit = {
    // FIXME Do more
    refreshStatus()
    // With a source path, presentation compilers don't read what a build produces - and a build
    // may well be the build tool's own doing (Scala CLI watches sources itself)
    if (autoCompile)
      for (targetId <- targetIds)
        presentationCompilers.reset(targetId)
    // What the presentation compilers say about a file can change once what it depends on got
    // built: have the client ask again, like Metals does
    refreshPcDecorations()
  }

  /** Has the client query again inlay hints and semantic tokens, if it can be asked to */
  def refreshPcDecorations(): Unit = {
    def logFailure(name: String)(f: java.util.concurrent.CompletableFuture[Void]): Unit =
      f.whenComplete { (_, ex) =>
        if (ex != null)
          scribe.warn(s"Error asking the client to refresh $name", ex)
      }
    logFailure("inlay hints")(languageClient.refreshInlayHints())
    logFailure("semantic tokens")(languageClient.refreshSemanticTokens())
  }

  def readAllSemanticdbs(): Unit =
    semanticDBIndexer.onTargetRoots

  def resetCaches(): Unit = {

    // Ideally, during indexing, these shouldn't be accessed by LSP requests
    // (borked results)

    interactiveSemanticdbs.reset()
    semanticDBIndexer.reset()
    symbolIndex.clear()
    symbolDocs.reset()
    bspData.clearTargetData
    presentationCompilers.reset()

    for (client <- bspServers.list.flatMap(_._2).map(_.client))
      client.clearDiagnostics()

    jdkContext.reset()
    javaFileManager.resetCache()
  }

  def serverJson(exclude: os.Path => Boolean): Server.ServerJson =
    Server.ServerJson(
      javaHome = javaHome.toString,
      bloopJavaHome = bloopJavaHome().toString,
      workspaceOpt = workspaceOpt().map(_.toString),
      workingDir = workingDir.toString,
      logJsonrpcInput = logJsonrpcInput,
      tools = tools.tools,
      enableBestEffortMode = enableBestEffortMode,
      scala2Compat = scala2Compat,
      sourcepath = sourcepath.map(_.id),
      initParams = initializeParamsOpt0,
      bspServers = bspServers.actor.asJson,
      bspData = bspData.asJson,
      isLanguageClientInstantiated = isLanguageClientInstantiated,
      client = clientOpt.map(_.toString),
      editorState = editorState.asJson,
      compilations = compilations.asJson,
      jdkCp = jdkCp,
      jdkSources = jdkSources,
      presentationCompilers = presentationCompilers.asJson,
      parserQueue = parserQueue.asJson,
      interactiveSemanticdbs = interactiveSemanticdbs.asJson,
      referenceIndex = referenceIndex.asJson,
      symbolSearchIndex = symbolSearchIndex.asJson,
      status = status.asJson,
      fileWatcher = fileWatcher.asJson,
      symbolIndex = Server.SymbolIndexJson(symbolIndex, exclude)
    )
}

object Server {
  sealed abstract class WatchEvent extends Product with Serializable {
    def process(server: Server): Unit
  }

  object WatchEvent {
    sealed abstract class FileChange extends WatchEvent {
      def path: os.Path
    }
    final case class FileCreated(path: os.Path) extends FileChange {
      def process(server: Server): Unit =
        ???
    }
    final case class FileChanged(path: os.Path) extends FileChange {
      def process(server: Server): Unit =
        ???
    }
    final case class FileDeleted(path: os.Path) extends FileChange {
      def process(server: Server): Unit =
        ???
    }
    final case class BuildTargetEvents(events: Seq[b.BuildTargetEvent]) extends WatchEvent {
      def process(server: Server): Unit =
        ???
    }

    private def normalizeSamePathFileChanges(changes: Seq[FileChange]): Seq[FileChange] = {
      def helper(current: Option[FileChange], list: List[FileChange]): Option[FileChange] =
        list match {
          case Nil => current
          case h :: t =>
            h match {
              case _: FileCreated =>
                val current0 = current match {
                  case Some(_: FileDeleted) => FileChanged(h.path)
                  case _                    => h
                }
                helper(Some(current0), t)
              case _: FileChanged =>
                val current0 = current match {
                  case Some(_: FileCreated) => current
                  case _                    => Some(h)
                }
                helper(current0, t)
              case _: FileDeleted =>
                val current0 = current match {
                  case Some(_: FileCreated) => None
                  case _                    => Some(h)
                }
                helper(current0, t)
            }
        }

      helper(None, changes.toList).toSeq
    }

    def normalize(changes: Seq[WatchEvent]): Seq[WatchEvent] = {
      val allBuildTargetEvents = changes.collect {
        case e: BuildTargetEvents => e
      }
      val finalBuildTargetEvents =
        if (allBuildTargetEvents.lengthCompare(1) <= 0) allBuildTargetEvents
        else Seq(BuildTargetEvents(allBuildTargetEvents.flatMap(_.events)))
      val fileChanges = changes
        .zipWithIndex
        .collect {
          case (c: FileChange, idx) => (c, idx)
        }
        .groupBy(_._1.path)
        .flatMap {
          case (_, changes0) =>
            assert(changes0.nonEmpty)
            normalizeSamePathFileChanges(changes0.map(_._1)).map((_, changes0.head._2))
        }
        .toVector
        .sortBy(_._2)
        .map(_._1)
      fileChanges ++ finalBuildTargetEvents
    }
  }

  // missing
  // - underlyingLanguageClient
  // - jdkContext
  // - javaFileManager
  // - symbolDocs
  final case class ServerJson(
    javaHome: String,
    bloopJavaHome: String,
    workspaceOpt: Option[String],
    workingDir: String,
    logJsonrpcInput: Boolean,
    tools: Map[String, Seq[String]],
    enableBestEffortMode: Boolean,
    scala2Compat: Boolean,
    sourcepath: Option[String],
    initParams: Option[l.InitializeParams],
    bspServers: BspServersActor.AsJson,
    bspData: BspData.AsJson,
    isLanguageClientInstantiated: Boolean,
    client: Option[String],
    editorState: EditorState.AsJson,
    compilations: Compilations.AsJson,
    jdkCp: Seq[os.Path],
    jdkSources: Option[os.Path],
    presentationCompilers: PresentationCompilers.AsJson,
    parserQueue: ParserQueue.AsJson,
    interactiveSemanticdbs: InteractiveSemanticdbs.AsJson,
    referenceIndex: ReferenceIndex.AsJson,
    symbolSearchIndex: SymbolSearchIndex.AsJson,
    status: Status.AsJson,
    fileWatcher: FileWatcher.AsJson,
    symbolIndex: SymbolIndexJson
  )

  final case class SymbolIndexJson(
    dialectBuckets: Map[String, SymbolIndexBucketJson],
    javaHome: String,
    indexedSources: Long,
    rootBucket: SymbolIndexBucketJson,
    dependees: Map[String, Seq[String]]
  )

  object SymbolIndexJson {
    def dialectToString(d: Dialect): String =
      if (d.toString == "Dialect()")
        "Dialect@" + Integer.toHexString(System.identityHashCode(d))
      else
        d.toString
    def apply(symbolIndex: OnDemandSymbolIndex, exclude: os.Path => Boolean): SymbolIndexJson =
      SymbolIndexJson(
        dialectBuckets = symbolIndex.dialectBuckets.toMap.map {
          case ((dialectOpt, mod), v) =>
            val key = mod.asString + dialectOpt.map(" - " + dialectToString(_)).getOrElse("")
            (key, SymbolIndexBucketJson(v, exclude))
        },
        javaHome = symbolIndex.javaHome.toString,
        indexedSources = symbolIndex.indexedSources,
        rootBucket = SymbolIndexBucketJson(symbolIndex.rootBucket, exclude),
        dependees = symbolIndex.dependees.toMap.map {
          case (k, v) =>
            (k.asString, v.toSeq.map(_.asString).sorted)
        }
      )
  }

  final case class SymbolIndexBucketJson(
    toplevels: Map[String, Seq[(String, String)]],
    definitions: Map[String, Seq[SymbolLocationJson]],
    sourceJars: Seq[String],
    dialect: Option[String],
    javaHome: String,
    javaOnly: Boolean
  )

  object SymbolIndexBucketJson {
    def apply(bucket: SymbolIndexBucket, exclude: os.Path => Boolean): SymbolIndexBucketJson =
      SymbolIndexBucketJson(
        toplevels = bucket.toplevels.trieMap.toMap
          .iterator
          .flatMap {
            case (k, v) =>
              val v0 = v
                .iterator
                .filter {
                  case (std: SourcePath.Standard, _) =>
                    !exclude(os.Path(std.path))
                  case (zip: SourcePath.ZipEntry, _) =>
                    !exclude(os.Path(zip.zipPath))
                }
                .map {
                  case (sourcePath, opt) =>
                    val optRepr = opt match {
                      case None             => "none"
                      case Some(Left(path)) => s"path:$path"
                      case Some(Right(mod)) => s"mod:${mod.asString}"
                    }
                    (sourcePath.uri, optRepr)
                }
                .toVector
                .sorted
              if (v.size == v0.length || v0.nonEmpty)
                Seq((k, v0))
              else
                Nil
          }
          .toVector
          .sortBy(_._1)
          .to(ListMap),
        definitions = bucket.definitions.trieMap.toMap
          .iterator
          .flatMap {
            case (k, v) =>
              val v0 = v
                .toVector
                .filter { loc =>
                  loc.path match {
                    case std: SourcePath.Standard =>
                      !exclude(os.Path(std.path))
                    case zip: SourcePath.ZipEntry =>
                      !exclude(os.Path(zip.zipPath))
                  }
                }
                .sortBy(l =>
                  (
                    l.path.uri,
                    l.range.fold(0)(_.startLine),
                    l.range.fold(0)(_.startCharacter),
                    l.range.fold(0)(_.endLine),
                    l.range.fold(0)(_.endCharacter)
                  )
                )
                .map(SymbolLocationJson(_))
              if (v.size == v0.length || v0.nonEmpty)
                Seq((k, v0))
              else
                Nil
          }
          .toVector
          .sortBy(_._1)
          .to(ListMap),
        sourceJars = bucket.sourceJars.list().map(_.toString),
        dialect = bucket.dialectOpt.map(SymbolIndexJson.dialectToString),
        javaHome = bucket.javaHome.toString,
        javaOnly = bucket.javaOnly
      )
  }

  final case class SymbolLocationJson(
    path: String,
    range: Option[String]
  )

  object SymbolLocationJson {
    def apply(loc: SymbolLocation): SymbolLocationJson =
      SymbolLocationJson(
        path = loc.path.uri,
        range = loc.range.map { r =>
          s"${r.startLine}:${r.startCharacter} - ${r.endLine}:${r.endCharacter}"
        }
      )
  }

  object ServerJson {
    given JsonValueCodec[ServerJson] =
      JsonCodecMaker.make
  }
}
