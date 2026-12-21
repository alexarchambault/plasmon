package plasmon.command

import caseapp.core.RemainingArgs
import com.github.plokhotnyuk.jsoniter_scala.core.{
  JsonReaderException,
  JsonValueCodec,
  readFromString
}
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import com.google.gson.{JsonArray, JsonDeserializer}
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.jsonrpc.Launcher
import plasmon.handlers as h
import plasmon.PlasmonEnrichments.*
import plasmon.bsp.{BuildServerInfo, BuildTool}
import plasmon.ide.Directories
import plasmon.index.Indexer
import plasmon.internal.{BinaryName, BuildVersion, DebugInput}
import plasmon.jsonrpc.{
  CommandHandler,
  Handlers,
  JsonrpcServer,
  NotificationHandler,
  RequestHandler
}
import plasmon.languageclient.PlasmonLanguageClient
import plasmon.protocol
import plasmon.protocol.CommandClient
import plasmon.pc.{InlayHintsOptions, JdkClasses, SourcepathMode}
import plasmon.servercommand.*
import plasmon.util.{ThreadUtil, TimerThreadsHack}
import plasmon.watch.WatchEvent

import java.io.RandomAccessFile
import java.net.{StandardProtocolFamily, UnixDomainSocketAddress}
import java.nio.channels.{ClosedByInterruptException, ServerSocketChannel}
import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.time.{Instant, ZoneId}
import java.util.{Locale, Map as JMap}
import java.util.concurrent.{
  CompletableFuture,
  CountDownLatch,
  ScheduledFuture
}

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.{
  DoubleMult,
  Duration,
  DurationInt,
  FiniteDuration
}
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Properties, Success, Using}
import scala.util.control.NonFatal

object Server extends caseapp.Command[ServerOptions] {

  def remoteCommands = Seq[ServerCommand[?]](
    About,
    Check,
    Compile,
    Import,
    Index,
    Inspect,
    Repl,
    BspAdd,
    BspBuildTargets,
    BspClean,
    BspCompile,
    BspList,
    BspReload,
    BspRemove,
    BspRequest,
    BuildToolAdd,
    BuildToolLoad,
    Diagnostics,
    Exit,
    InteractiveUnload,
    LspCodeAction,
    LspCodeLens,
    LspCompletion,
    LspDefinition,
    LspDiagnostics,
    LspDidChange,
    LspDidOpen,
    LspDocumentHighlight,
    LspHover,
    LspInlayHints,
    LspPrepareRename,
    LspRename,
    LspSelectionRange,
    LspSemanticTokens,
    LspSignatureHelp,
    LspTypeDefinition,
    ModuleList,
    ModuleLoad,
    ModuleLoadAll,
    RefreshStatus,
    ShowIndex,
    Withdraw
  )

  private lazy val stringSeqCodec: JsonValueCodec[Seq[String]] = JsonCodecMaker.make

  /** The Scala CLI command, from the value of `--scala-cli`: either a single executable, or a JSON
    * array of strings for a command with arguments (like `["java", "-jar", "scala-cli.jar"]`)
    */
  def scalaCliCommand(optionValue: Option[String]): Seq[String] =
    optionValue match {
      case None =>
        if (Properties.isWin) Seq("scala-cli.exe")
        else Seq("scala-cli")
      case Some(value) if value.trim.startsWith("[") =>
        val command =
          try readFromString(value)(using stringSeqCodec)
          catch {
            case e: JsonReaderException =>
              throw new IllegalArgumentException(
                s"Malformed --scala-cli value $value (expected a JSON array of strings)",
                e
              )
          }
        if (command.isEmpty)
          throw new IllegalArgumentException("Empty --scala-cli command")
        command
      case Some(value) =>
        Seq(value)
    }

  /** Sends logs to stderr, or to `logToFileOpt`, and their lines to `onLogLine` too */
  def initLogging(
    logToFileOpt: Option[os.Path],
    onLogLine: Option[String => Unit] = None
  ): Unit = {
    import scribe.file.*
    import scribe.format.*
    import scribe.output.LogOutput
    import scribe.output.format.OutputFormat
    import scribe.writer.*
    import scribe.*
    val format = formatter"$date $levelPaddedRight ${scribe.format.messages}"
    val writer = logToFileOpt match {
      case None => SystemErrWriter
      case Some(logToFile) =>
        FileWriter(pathBuilder = PathBuilder.static(logToFile.toNIO)).flushAlways
    }
    val writers = Seq(writer) ++ onLogLine.toSeq.map { f =>
      new Writer {
        def write(record: LogRecord, output: LogOutput, outputFormat: OutputFormat): Unit =
          f(output.plainText)
      }
    }
    writers
      .foldLeft(Logger.root.clearModifiers().clearHandlers()) { (logger, writer) =>
        logger.withHandler(
          writer = writer,
          formatter = format,
          minimumLevel = Some(Level.Info),
          modifiers = Nil
        )
      }
      .replace()
  }

  override def main(progName: String, args: Array[String]): Unit =
    if (progName.isEmpty && args.headOption.flatMap(_.headOption).exists(_ != '-'))
      Command.main("", args)
    else
      try super.main(progName, args)
      finally TimerThreadsHack.cleanup()

  private lazy val isArm64 =
    Option(System.getProperty("os.arch")).map(_.toLowerCase(Locale.ROOT)).exists {
      case "aarch64" | "arm64" => true
      case _                   => false
    }
  def defaultJvmId =
    if (Properties.isWin && isArm64)
      "system|liberica:24"
    else
      "system|17"

  /** Resolves a JVM id, skipping the `|`-separated alternatives whose JDK lacks the files the
    * presentation compilers read the JDK classes from (see [[plasmon.pc.JdkClasses]]).
    *
    * With `--jdk-classes jmods` and `system|17`, a system JDK without `jmods/` (Temurin 24+, like
    * the one `cs launch --jvm 24` starts the server with and puts in `JAVA_HOME`) gets us a JDK 17
    * instead, rather than presentation compilers that fail to start for lack of `java.lang.Object`.
    * With the default `ct-sym`, this only skips JREs and the like.
    */
  private def resolveJavaHome(jvmId: String, jdkClasses: JdkClasses): os.Path = {
    val alternatives        = jvmId.split('|').map(_.trim).filter(_.nonEmpty).toList
    lazy val manager        = coursierapi.JvmManager.create()
    def resolve(id: String) = os.Path(manager.get(id), os.pwd)
    def loop(remaining: List[String]): os.Path =
      remaining match {
        case Nil         => resolve(jvmId)
        case last :: Nil => resolve(last)
        case id :: others =>
          val homeOpt =
            try Some(resolve(id))
            catch {
              case NonFatal(e) =>
                scribe.info(s"Could not get JVM $id, trying ${others.mkString("|")}", e)
                None
            }
          homeOpt match {
            case Some(home) if jdkClasses.classPath(home).nonEmpty => home
            case Some(home) =>
              scribe.info(
                s"No ${jdkClasses.description} in $home (JVM $id), " +
                  s"trying ${others.mkString("|")}"
              )
              loop(others)
            case None => loop(others)
          }
      }
    loop(alternatives)
  }

  /** A server running in this process, for whoever started it with [[start]].
    *
    * Commands run the way they do when sent over the command socket, with their output going to the
    * client passed along them.
    */
  final class InProcess(
    val server: plasmon.Server,
    runCommand0: (protocol.Command, CommandClient) => protocol.CommandResult,
    awaitExit0: () => Unit
  ) {

    /** Runs a command, returns its exit code */
    def runCommand(request: protocol.Command, client: CommandClient): Int =
      runCommand0(request, client).getExitCode

    /** Returns once the server is asked to exit (`plasmon exit`) */
    def awaitExit(): Unit = awaitExit0()
  }

  def run(options: ServerOptions, remainingArgs: RemainingArgs): Unit = {

    if (remainingArgs.all.nonEmpty) {
      System.err.println(
        s"Unexpected arguments passed to server command: ${remainingArgs.all.mkString(" ")}"
      )
      sys.exit(1)
    }

    start(options, None)
  }

  /** What whoever runs a server in its own process wants to hear of it, see [[start]].
    *
    * @param client
    *   the language client of the server, that gets what it'd send an editor (status, logs, …)
    * @param onLogLine
    *   called with the lines of the log of the server
    */
  final case class Hooks(
    client: Option[PlasmonLanguageClient] = None,
    onLogLine: Option[String => Unit] = None
  )

  /** Sets a server up and serves LSP and / or commands until it exits.
    *
    * With `inProcess`, the server is handed to it rather than serving LSP or waiting for `plasmon
    * exit`: it serves the server however it likes, for as long as it runs. The command socket is up
    * either way.
    */
  def start(
    options: ServerOptions,
    inProcess: Option[InProcess => Unit],
    hooks: Hooks = Hooks()
  ): Unit = {

    // Without LSP there is no client to tell us what to work on, so the working directory it is
    val autoInit = options.autoInit.getOrElse(!options.lsp)

    val heartBeatPeriodOpt =
      options.heartBeat.map(_.trim).filter(_.nonEmpty).map(Duration(_)).collect {
        case f: FiniteDuration => f
      }

    val workingDir = options.workingDir
      .filter(_.trim.nonEmpty)
      .map(os.Path(_, os.pwd))
      .getOrElse(os.pwd)

    for (dir <- options.stateDir.map(_.trim).filter(_.nonEmpty))
      Directories.setState(os.SubPath(dir))
    val stateDir = workingDir / Directories.state

    withLockFile(stateDir / "lock") {

      // Sending something to stderr, so that an output channel for the server output gets created in vscode
      System.err.println(s"Plasmon ${BuildVersion.fullVersion} starting")
      val isNativeImage = sys.props.contains("org.graalvm.nativeimage.imagecode")
      System.err.println(
        if (isNativeImage)
          s"Running on native-image (executable path: ${BinaryName.pathOpt.map(_.toString).getOrElse("[unknown]")})"
        else
          "Running on " +
            sys.props.get("java.vendor").toSeq
              .++(sys.props.get("java.vm.name").toSeq)
              .mkString(" ") +
            " " + sys.props("java.version") +
            s" (server JAR URI: ${getClass.getProtectionDomain.getCodeSource.getLocation.toURI})"
      )

      initLogging(
        if (options.logToStderr.getOrElse(autoInit)) None
        else Some(stateDir / "log"),
        hooks.onLogLine
      )

      scribe.info("Starting from scribe")

      scribe.info(s"Options: $options")

      scribe.info(s"Default locale: ${Locale.getDefault}")

      var workspaceOpt = Option.empty[os.Path]

      val bspSockets = options.bsp.map(_.trim).filter(_.nonEmpty).map(os.Path(_, os.pwd))

      val pools = ServerCommandThreadPools.noobNaiveDontUsePools()

      val jdkClasses = options.jdkClasses.map(_.trim).filter(_.nonEmpty) match {
        case None => JdkClasses.default
        case Some(id) =>
          JdkClasses.parse(id).getOrElse {
            sys.error(
              s"Unrecognized JDK classes source '$id' " +
                s"(expected one of ${JdkClasses.all.map(_.id).mkString(", ")})"
            )
          }
      }
      scribe.info(s"JDK classes from: ${jdkClasses.id}")

      val inlayHintsOptions = options.inlayHints.map(_.trim).filter(_.nonEmpty) match {
        case None => InlayHintsOptions.empty
        case Some(value) =>
          InlayHintsOptions.parse(value) match {
            case Left(err)    => sys.error(err)
            case Right(value) => value
          }
      }

      val javaHome = options.javaHome.filter(_.trim.nonEmpty).map(os.Path(_, os.pwd))
        .getOrElse {
          val jvmId = options.jvm.map(_.trim).filter(_.nonEmpty).getOrElse(defaultJvmId)
          resolveJavaHome(jvmId, jdkClasses)
        }
      scribe.info(s"Java home: $javaHome")

      val bloopJavaHome = () => {
        val value = options.bloopJavaHome.filter(_.trim.nonEmpty).map(os.Path(_, os.pwd))
          .orElse {
            options.bloopJvm.map(_.trim).filter(_.nonEmpty).map { jvmId =>
              os.Path(coursierapi.JvmManager.create().get(jvmId), os.pwd)
            }
          }
          .getOrElse {
            // FIXME Detect if that's < Java 17, and download a hard-coded JDK 17 instead
            javaHome
          }
        scribe.info(s"Bloop Java home: $value")
        value
      }

      scribe.info(s"Java home: $javaHome")
      scribe.info(
        s"Location: ${Option(getClass.getProtectionDomain.getCodeSource).map(_.getLocation).orNull}"
      )

      Locale.setDefault(Locale.US)

      val formerJavaHome = System.getProperty("java.home")
      try {
        System.setProperty("java.home", javaHome.toString)
        javax.tools.ToolProvider.getSystemJavaCompiler
          .getStandardFileManager(null, null, null)
      }
      finally
        if (formerJavaHome == null)
          System.clearProperty("java.home")
        else
          System.setProperty("java.home", formerJavaHome)

      val tools = BuildTool.Tools(
        javaHome = javaHome,
        tools = Map(
          "scala-cli" -> scalaCliCommand(options.scalaCli)
        )
      )

      val scala2Compat = options.scala2Compat.getOrElse(false)
      scribe.info(
        if (scala2Compat) "Using the Scala 3 presentation compiler for Scala 2"
        else "Using the Scala 2 presentation compiler for Scala 2, if it can be fetched"
      )

      val sourcepathMode: Option[SourcepathMode] =
        if (options.sourcepath.getOrElse(false)) {
          val mode = options.sourcepathMode match {
            case None => SourcepathMode.Logical
            case Some(id) =>
              SourcepathMode.parse(id).getOrElse {
                sys.error(
                  s"Unrecognized source path mode '$id' " +
                    s"(expected one of ${SourcepathMode.all.map(_.id).mkString(", ")})"
                )
              }
          }
          scribe.info(s"Reading workspace modules from their sources (${mode.id} source path)")
          Some(mode)
        }
        else None

      var indexer: Indexer = null
      lazy val server: plasmon.Server = new plasmon.Server(
        javaHome,
        bloopJavaHome,
        () => workspaceOpt,
        pools.serverPools,
        workingDir = workingDir,
        onBuildTargetDidChange = { params =>
          if (options.ignoreBuildTargetDidChange)
            scribe.info(s"Ignoring build target did change notification $params")
          else {
            scribe.info(s"Queueing re-index request upon build target change $params")
            server.fileWatcher.enqueue(WatchEvent.Reindex)
          }
        },
        reIndex = { () =>
          server.languageClient.buildChangeDetected(
            PlasmonLanguageClient.BuildChangeDetails()
          )
        },
        logJsonrpcInput = options.logJsonrpcInput.getOrElse(false),
        tools = tools,
        enableBestEffortMode = options.bestEffort.getOrElse(true),
        reindexSource = indexer.reindexWorkspaceSource(_),
        scala2Compat = scala2Compat,
        sourcepath = sourcepathMode,
        stopBuildToolAfterLoad = options.stopBuildToolAfterLoad,
        jdkClasses = jdkClasses
      )

      server.inlayHintsOptions = inlayHintsOptions

      // Early on, so that the client hears of the logs that come before anything is served
      for (client <- hooks.client)
        server.setClient(client)

      indexer = new Indexer(server)
      server.indexerLogger = Some(indexer.logger)

      val autoMode = new plasmon.AutoMode(
        server,
        indexer,
        pools,
        plasmon.AutoMode.stateFile(workingDir)
      )
      for (auto <- options.auto)
        autoMode.set(auto)
      scribe.info(s"Starting in ${autoMode.modeName} mode")
      server.autoModeOpt = Some(autoMode)
      indexer.onStateChange { (indexerState, loggerOpt) =>
        server.updateIndexerState(indexerState, loggerOpt)
      }

      var lastClientHeartBeatTime = Option.empty[Instant]

      def heartBeatRunnable(period: FiniteDuration, onMissingClient: Instant => Unit): Runnable = {

        val maxElapsed = 2.5 * period

        () =>
          try {
            val now = Instant.now()
            val noMoreClientSinceOpt = lastClientHeartBeatTime.filter { lastHeartBeatTime =>
              val elapsed = (now.toEpochMilli() - lastHeartBeatTime.toEpochMilli()).toInt.millis
              elapsed > maxElapsed
            }
            noMoreClientSinceOpt match {
              case Some(noMoreClientSince) =>
                onMissingClient(noMoreClientSince)
              case None =>
                scribe.info("Sending heart beat request")
                server.languageClient.heartBeat()
            }
          }
          catch {
            case t: Throwable =>
              scribe.error("Caught exception during heart beat check, ignoring it", t)
          }
      }

      def init(params: l.InitializeParams, commands: Seq[String]): l.InitializeResult = {
        val updateWorkspaceOpt = {
          val viaFoldersOpt = Option(params.getWorkspaceFolders)
            .flatMap(_.asScala.headOption)
            .map(_.getUri.osPathFromUri)
          def viaRootUriOpt = {
            def rootUri = params.getRootUri
            Option(rootUri).map(_.osPathFromUri)
          }
          def rootPath = params.getRootPath
          def viaRootPathOpt = Option(rootPath)
            .map(Paths.get(_).maybeToRealPath)
            .map(os.Path(_))
          viaFoldersOpt.orElse(viaRootUriOpt).orElse(viaRootPathOpt)
        }
        workspaceOpt = updateWorkspaceOpt.orElse(workspaceOpt)
        server.setInitializeParams(params)

        for (hintsOptions <- Option(params.getInitializationOptions).flatMap(h.InlayHints.settings))
          server.inlayHintsOptions = server.inlayHintsOptions ++ hintsOptions

        val cap = new l.ServerCapabilities
        cap.setTextDocumentSync {
          val textDocumentSyncOptions = new l.TextDocumentSyncOptions
          textDocumentSyncOptions.setChange(l.TextDocumentSyncKind.Full)
          textDocumentSyncOptions.setSave(new l.SaveOptions(true))
          textDocumentSyncOptions.setOpenClose(true)
          textDocumentSyncOptions
        }
        cap.setDocumentOnTypeFormattingProvider(
          new l.DocumentOnTypeFormattingOptions("\n", List("\"", "{").asJava)
        )
        cap.setDefinitionProvider(true)
        cap.setReferencesProvider(true)
        cap.setDocumentHighlightProvider(true)
        cap.setTypeDefinitionProvider(true)
        cap.setSelectionRangeProvider(true)
        cap.setInlayHintProvider(true)
        cap.setCodeActionProvider {
          val options = new l.CodeActionOptions(List(l.CodeActionKind.QuickFix).asJava)
          options.setResolveProvider(false)
          options
        }
        cap.setRenameProvider(new l.RenameOptions(true))
        cap.setSemanticTokensProvider {
          val options = new l.SemanticTokensWithRegistrationOptions(h.SemanticTokens.legend)
          options.setFull(true)
          options.setRange(false)
          options
        }
        cap.setHoverProvider(true)
        cap.setCompletionProvider(new l.CompletionOptions(true, List(".", "*").asJava))
        cap.setCodeLensProvider(new l.CodeLensOptions(false))
        cap.setExecuteCommandProvider(new l.ExecuteCommandOptions(commands.toList.asJava))
        cap.setSignatureHelpProvider(new l.SignatureHelpOptions(List("(", "[", ",").asJava))

        server.refreshStatus()

        if (options.importPersistedTargets || bspSockets.nonEmpty) {
          val loadBsp =
            if (options.importPersistedTargets)
              server.bspServers.loadFromDisk(
                scribe.info(_),
                pools.bspEces,
                () => pools.bloopThreads
              )
            else
              Future.successful(())
          // Before the modules, so that those persisted for these build servers get loaded too
          def addBspSockets(): Future[Unit] = {
            implicit val ec: ExecutionContext = pools.dummyEc
            bspSockets.foldLeft(Future.successful(())) { (acc, socket) =>
              acc.flatMap { _ =>
                val buildTool =
                  BuildTool.Bsp(BuildServerInfo.Socket(workingDir, socket))
                server.bspServers
                  .add(
                    buildTool,
                    scribe.info(_),
                    pools.bspEces,
                    () => pools.bloopThreads,
                    tools
                  )
                  .transform { res =>
                    val errorOpt = res match {
                      case Success(Right(())) => None
                      case Success(Left(err)) => Some(err)
                      case Failure(ex)        => Some(ex.toString)
                    }
                    for (err <- errorOpt) {
                      scribe.error(s"Error adding BSP server listening on $socket: $err")
                      server.languageClient.showMessage(
                        new l.MessageParams(
                          l.MessageType.Error,
                          s"Error adding BSP server listening on $socket: $err"
                        )
                      )
                    }
                    Success(())
                  }
              }
            }
          }
          def loadModules =
            if (options.importPersistedTargets)
              indexer.loadFromDisk(
                toplevelCacheOnly = false,
                ignoreToplevelSymbolsErrors = true,
                mayReadFromBspCache = true
              )
            else
              Future.successful(())
          val init = {
            implicit val ec: ExecutionContext = pools.dummyEc
            for {
              _ <- loadBsp
              _ <- addBspSockets()
              _ <- loadModules
              _ <- Future {
                server.refreshStatus()
              }
            } yield ()
          }
          server.setPersistedImport(init)
          init.onComplete {
            case Success(()) =>
            case Failure(ex) =>
              scribe.error("Error initializing server", ex)
              server.languageClient.showMessage(
                new l.MessageParams(
                  l.MessageType.Error,
                  s"Error restoring the previously loaded build tools and modules: $ex"
                )
              )
          }(using pools.dummyEc)
        }

        val watchedFilesSupport = for {
          capabilities <- Option(params.getCapabilities)
          workspace    <- Option(capabilities.getWorkspace)
        } yield workspace.getDidChangeWatchedFiles
        if (watchedFilesSupport.forall(_ == null))
          scribe.info("Client doesn't support file watching")

        if (heartBeatPeriodOpt.nonEmpty && !options.lsp)
          scribe.warn("Ignoring --heartbeat: there is no LSP client to check on")
        for (heartBeatPeriod <- heartBeatPeriodOpt if options.lsp) {
          var f: ScheduledFuture[?] = null
          val runnable = heartBeatRunnable(
            heartBeatPeriod,
            noMoreClientSince => {
              scribe.warn(
                s"No heart beat from client since ${noMoreClientSince.atZone(ZoneId.systemDefault()).toLocalDateTime()}, stopping server"
              )
              server.exit()
              f.cancel(false)
            }
          )
          lastClientHeartBeatTime = Some(Instant.now())
          f = pools.clientHealthCheckScheduler.scheduleAtFixedRate(
            runnable,
            heartBeatPeriod.length,
            heartBeatPeriod.length,
            heartBeatPeriod.unit
          )
        }

        new l.InitializeResult(cap)
      }

      def baseHandlers(commands: Seq[String]) = Handlers(
        notificationHandlers = Nil,
        requestHandlers = Seq(
          RequestHandler.of[l.InitializeParams, l.InitializeResult]("initialize") {
            (params, _) =>
              Future {
                init(params, commands)
              }(using server.pools.requestsEces).asJava
          }
        ),
        commandHandlers = Nil
      )

      val handlers = Handlers.sum(
        h.Hover.handlers(
          server,
          pools.cancelTokensEces,
          pools.hoverStuffEc
        ),
        h.Definition.handlers(
          server,
          pools.cancelTokensEces,
          pools.definitionStuffEc
        ),
        h.ref.Reference.handlers(
          server,
          pools.cancelTokensEces,
          pools.definitionStuffEc
        ),
        h.Completion.handlers(server, pools.cancelTokensEces),
        h.codelens.CodeLens.handlers(server),
        h.SetTrace.handlers(),
        h.docchange.DocumentChange.handlers(server),
        h.SignatureHelp.handlers(server, pools.cancelTokensEces),
        h.DocumentHighlight.handlers(server, pools.cancelTokensEces),
        h.TypeDefinition.handlers(server, pools.cancelTokensEces),
        h.SelectionRange.handlers(server, pools.cancelTokensEces),
        h.SemanticTokens.handlers(server, pools.cancelTokensEces),
        h.InlayHints.handlers(server, pools.cancelTokensEces),
        h.Rename.handlers(server, pools.cancelTokensEces),
        h.CodeActions.handlers(server, pools.cancelTokensEces),
        h.ontypefmt.OnTypeFormatting.handlers(server, server.pools.onTypeFormattingEc),
        h.PlasmonCommands.handlers(server, indexer, pools),
        h.Mode.handlers(autoMode),
        Handlers(
          Seq(
            NotificationHandler.of[Boolean]("metals/windowStateDidChange") { (focused, logger) =>
              server.refreshStatus()
              if (options.suspendWatcher)
                if (focused) {
                  logger.log("Focused")
                  server.fileWatcher.resume()
                }
                else {
                  logger.log("Not focused")
                  server.fileWatcher.suspend()
                }
            },
            NotificationHandler.of[Object]("metals/didFocusTextDocument") { (param, _) =>
              // adapted from Metals didFocus stuff
              val uriOpt = param match {
                case str: String => Some(str)
                case arr: JsonArray
                    if arr.size() == 1 && arr.get(0).isJsonPrimitive && arr.get(
                      0
                    ).getAsJsonPrimitive.isString => Some(arr.get(0).getAsJsonPrimitive.getAsString)
                case l: java.util.List[?] if l.size() == 1 && l.get(0).isInstanceOf[String] =>
                  Some(l.get(0).asInstanceOf[String])
                case (str: String) :: Nil => Some(str)
                case _ =>
                  scribe.warn(
                    s"Unexpected notification params received for didFocusTextDocument: $param" +
                      (if (param == null) "" else s" (${param.getClass})")
                  )
                  None
              }
              for (uri <- uriOpt) {
                val path = uri.osPathFromUri
                server.editorState.focusedDocument = Some(path)
                autoMode.focused(path)
              }
              server.refreshStatus()
            },
            NotificationHandler.of[l.InitializedParams]("initialized") { (_, _) =>
            },
            NotificationHandler.of[Unit]("exit") { (_, _) =>
              server.exit()
            }
          ),
          Seq(
            RequestHandler.of[Unit, Object]("shutdown") { (_, _) =>
              server.shutdown().thenApply(_ => null)
            }
          ),
          Seq(
            CommandHandler.of("plasmon/clientHeartBeat") { (_, _) =>
              lastClientHeartBeatTime = Some(Instant.now())
              CompletableFuture.completedFuture(null)
            },
            CommandHandler.of("plasmon/showSymbolIndex") { (_, _) =>
              CompletableFuture.completedFuture(null)
            }
          )
        )
      )

      val commandNames = handlers.commandHandlers.map(_.commandName)

      if (autoInit) {
        scribe.info(s"Auto-initializing server on $workingDir")
        val params = new l.InitializeParams
        params.setProcessId(ProcessHandle.current().pid().toInt)
        params.setCapabilities(new l.ClientCapabilities)
        params.setClientInfo(new l.ClientInfo("plasmon", BuildVersion.version))
        params.setWorkspaceFolders(
          List(
            new l.WorkspaceFolder(
              workingDir.toNIO.toUri.toASCIIString,
              workingDir.lastOpt.getOrElse("root")
            )
          ).asJava
        )
        init(params, commandNames)
      }

      val lspServer = new JsonrpcServer(
        Handlers.sum(
          baseHandlers(commandNames),
          h.ExecuteCommand.handlers(server, handlers.commandHandlers),
          handlers
        ),
        server.loggerManager.create("lsp-requests", "Requests")
      )

      val commandSocketPath =
        options.socket.filter(_.trim.nonEmpty)
          .map(os.Path(_, os.pwd))
          .getOrElse(stateDir / "socket")

      scribe.info(s"commandSocketPath=$commandSocketPath")
      val actualCommandSocketPath = Command.actualSocket(commandSocketPath, isServer = true)
      if (!os.exists(actualCommandSocketPath / os.up))
        os.makeDir.all(actualCommandSocketPath / os.up)
      scribe.info(s"actualCommandSocketPath=$actualCommandSocketPath")
      Runtime.getRuntime.addShutdownHook(
        new Thread("cleanup-socket-file") {
          setDaemon(true)
          override def run(): Unit =
            os.remove(actualCommandSocketPath)
        }
      )
      val addr                       = UnixDomainSocketAddress.of(actualCommandSocketPath.toNIO)
      val commandServerSocketChannel = ServerSocketChannel.open(StandardProtocolFamily.UNIX)
      scribe.info(s"Listening for commands on $addr")
      commandServerSocketChannel.bind(addr)

      val commandServerThread: Thread = new Thread("command-server") {
        setDaemon(true)
        override def run(): Unit =
          try
            CommandSocketServer.run(
              commandServerSocketChannel,
              client => remoteCommands.map(_.instance(server, indexer, client, lspServer, pools)),
              logJsonrpc = options.logJsonrpcInput.getOrElse(false)
            )
          catch {
            case _: ClosedByInterruptException =>
              scribe.info("Command server thread exiting on interruption")
            case _: InterruptedException =>
              scribe.info("Command server thread exiting on interruption")
            case e: Throwable =>
              scribe.error("Exception in command server thread", e)
              throw e
          }
      }

      server.onShutdown = server.onShutdown :+ { () =>
        if (commandServerThread.isAlive())
          commandServerThread.interrupt()
      }
      commandServerThread.start()

      val done = new CountDownLatch(1)

      server.onExit = server.onExit :+ { () =>
        if (done.getCount > 0)
          done.countDown()
      }

      if (options.exitWithParentProc) {
        // Read now rather than when it matters: once the parent is gone this process is
        // reparented, and what we would find then is whatever adopted it
        val parentOpt = ProcessHandle.current().parent()
        if (parentOpt.isPresent) {
          val parent = parentOpt.get()
          scribe.info(s"Stopping when parent process ${parent.pid()} does")
          parent.onExit().thenAccept { _ =>
            scribe.warn(s"Parent process ${parent.pid()} exited, stopping server")
            try server.shutdown().get()
            catch {
              case t: Throwable =>
                scribe.error("Error shutting the server down, exiting anyway", t)
            }
            server.exit()
          }
        }
        else
          scribe.warn("--exit-with-parent-proc passed, but this process has no parent to watch")
      }

      val currentOut = System.out

      /** Serves commands alone, with nobody on the other end of stdin / stdout.
        *
        * The command socket is already up by now, so there is nothing left to start: what remains
        * is to stay alive until `plasmon exit` says otherwise.
        */
      def serveCommandsOnly(): Unit = {
        scribe.info("Serving commands only, LSP disabled")
        done.await()
        scribe.info("Exited because of exit")
        server.close()
      }

      def serveLsp(): Unit =
        ThreadUtil.withFixedThreadPool("plasmon-jsonrpc", 4) { pool =>

          val (serverInput, serverOutput) =
            if (options.logJsonrpcInput.getOrElse(false))
              DebugInput.debug(
                System.in,
                currentOut,
                (line, isOut) => scribe.info(s"LSP ${if (isOut) ">" else "<"} $line")
              )
            else
              (System.in, currentOut)

          val builder: Launcher.Builder[PlasmonLanguageClient] =
            new Launcher.Builder[PlasmonLanguageClient] {
              def endpointOpt(): Option[l.jsonrpc.Endpoint] =
                localServices.asScala.toVector match {
                  case Seq(e: l.jsonrpc.Endpoint) => Some(e)
                  case _                          => None
                }
              override def createRemoteEndpoint(jsonHandler: l.jsonrpc.json.MessageJsonHandler)
                : l.jsonrpc.RemoteEndpoint =
                endpointOpt() match {
                  case Some(localEndpoint) =>
                    // same as https://github.com/eclipse-lsp4j/lsp4j/blob/v0.20.1/org.eclipse.lsp4j.jsonrpc/src/main/java/org/eclipse/lsp4j/jsonrpc/Launcher.java#L345-L356,
                    // but for the local endpoint creation
                    val remoteEndpoint = new l.jsonrpc.RemoteEndpoint(
                      wrapMessageConsumer(
                        new l.jsonrpc.json.StreamMessageConsumer(output, jsonHandler)
                      ),
                      localEndpoint,
                      Option(exceptionHandler)
                        .getOrElse(l.jsonrpc.RemoteEndpoint.DEFAULT_EXCEPTION_HANDLER)
                    )
                    jsonHandler.setMethodProvider(remoteEndpoint)
                    remoteEndpoint
                  case None =>
                    super.createRemoteEndpoint(jsonHandler)
                }
              override def getSupportedMethods: JMap[String, l.jsonrpc.json.JsonRpcMethod] =
                if (endpointOpt().isDefined)
                  lspServer.supportedMethods.asJava
                else
                  super.getSupportedMethods
            }
          val launcher = builder
            .setExecutorService(pool)
            .setInput(serverInput)
            .setOutput(serverOutput)
            .setRemoteInterface(classOf[PlasmonLanguageClient])
            .setLocalService(lspServer)
            .configureGson { gsonBuilder =>
              val d: JsonDeserializer[Void] = (_, _, _) => null
              gsonBuilder.registerTypeAdapter(classOf[Void], d)
              gsonBuilder.registerTypeAdapter(Void.TYPE, d)
            }
            .setExceptionHandler { t =>
              scribe.info("Error during LSP processing", t)
              l.jsonrpc.RemoteEndpoint.DEFAULT_EXCEPTION_HANDLER.apply(t)
            }
            .create()

          val remoteClient = launcher.getRemoteProxy
          server.setClient(remoteClient)

          ThreadUtil.withCachedThreadPool("plasmon-server-exit-watcher") { exitPool =>
            implicit val ec = ExecutionContext.fromExecutorService(exitPool)
            val stdinFuture = Future {
              launcher.startListening().get()
              "stdin"
            }
            val exitFuture = Future {
              done.await()
              "exit"
            }
            val first = Future.firstCompletedOf(Seq(stdinFuture, exitFuture))
            val res   = Await.result(first, Duration.Inf)
            scribe.info(s"Exited because of $res")
          }

          server.close()
        }

      def serveInProcess(f: InProcess => Unit): Unit =
        ThreadUtil.withCachedThreadPool("plasmon-in-process-commands") { commandPool =>
          val instance = new InProcess(
            server,
            (request, client) => {
              val connectionClient = new ConnectionCommandClient
              connectionClient.connect(client)
              new CommandServerImpl(
                connectionClient,
                client0 =>
                  remoteCommands.map(_.instance(server, indexer, client0, lspServer, pools)),
                commandPool
              ).runCommand(request).get()
            },
            () => done.await()
          )
          f(instance)
          server.close()
        }

      Console.withOut(System.err) {
        try {
          System.setOut(System.err)
          inProcess match {
            case Some(f) => serveInProcess(f)
            case None =>
              if (options.lsp) serveLsp()
              else serveCommandsOnly()
          }
        }
        finally
          System.setOut(currentOut)
      }
    }
  }

  private def withLockFile[T](path: os.Path)(f: => T): T = {
    val pid = ProcessHandle.current().pid()
    System.err.println(s"PID: $pid")
    System.err.println(s"Waiting for lock on $path")
    os.makeDir.all(path / os.up)
    Using.resource(new RandomAccessFile(path.toIO, "rw")) { raf =>
      System.err.println("Opened lock file")
      Using.resource(raf.getChannel.lock()) { _ =>
        System.err.println("Lock acquired")
        raf.setLength(0L)
        raf.write(s"pid=$pid".getBytes(StandardCharsets.UTF_8))

        try f
        finally raf.setLength(0L)
      }
    }
  }
}
