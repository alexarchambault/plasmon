package plasmon.bsp

import bloop.rifle.BloopThreads
import plasmon.{HasState, Logger}
import plasmon.servercommand.BspUtil

import java.util.concurrent.{ExecutorService, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}

import scala.annotation.tailrec
import scala.util.Try

class BspServersActor(
  server: BspServersServerLike
)(implicit ctx: castor.Context) extends plasmon.PlasmonActor[BspServersActor.Message]
    with HasState[String] with AutoCloseable {

  import BspServersActor.*

  // Read from any thread, written by the actor (add / remove) and by close(): kept in a single
  // reference, so that readers never see the three views out of sync with each other
  private val stateRef = new AtomicReference(State.empty)
  // Set once and for all by close(): connections added afterwards get closed right away
  private val closed = new AtomicBoolean(false)

  def connections: Seq[(BuildTool, Seq[BspConnection])]         = stateRef.get().connections
  def byWorkspaceAndName: Map[(os.Path, String), BspConnection] = stateRef.get().byWorkspaceAndName
  def byInfo: Map[BuildServerInfo, BspConnection]               = stateRef.get().byInfo

  def languageClient         = server.languageClient
  protected def progressId   = "bsp"
  protected def progressName = "BSP"

  /** Shuts down all build servers. Idempotent, and safe to call from any thread, even while the
    * actor is adding build servers: those get shut down too, as soon as they're started.
    */
  override def close(): Unit = {
    scribe.info(s"Closing $this")
    closed.set(true)
    closeAll()
  }

  /** Takes all connections out of the state, and shuts them down */
  private def closeAll(): Unit = {
    val conns = stateRef.getAndSet(State.empty).connections.flatMap(_._2)
    if (conns.nonEmpty)
      inState("Closing BSP connections", progress = "Closing BSP connections") {
        conns.foreach(closeConnection(_))
      }
  }

  /** Shuts down a connection. Each step is guarded, so that a dead or hung server still gets its
    * process closed (and doesn't wedge the actor).
    */
  private def closeConnection(
    conn: BspConnection,
    shutdownTimeoutSeconds: Long = 2L,
    hard: Boolean = false
  ): Unit = {
    try conn.client.close()
    catch {
      case t: Throwable =>
        scribe.error(s"Error closing BSP build client ${conn.info.label}", t)
    }
    try conn.conn.buildShutdown().get(shutdownTimeoutSeconds, TimeUnit.SECONDS)
    catch {
      case t: Throwable =>
        scribe.error(s"Error waiting for BSP server shutdown for ${conn.info.label}", t)
    }
    try conn.conn.onBuildExit()
    catch {
      case t: Throwable =>
        scribe.error(s"Error asking BSP server to exit for ${conn.info.label}", t)
    }
    try
      if (hard)
        conn.proc.hardClose(conn.logger)
      else
        conn.proc.close()
    catch {
      case t: Throwable =>
        scribe.error(s"Error shutting down BSP server process for ${conn.info.label}", t)
    }
  }

  var activeMessages: Seq[Message] = Nil

  override def runBatch(msgs: Seq[Message]): Unit =
    try {
      assert(activeMessages.isEmpty)
      activeMessages = msgs
      super.runBatch(msgs)
      msgs.foreach {
        case add: Message.Add =>
          val res = Try {
            val maybeError = tryAdd(
              add.buildTool,
              add.launchers,
              add.log,
              add.bspPool,
              add.bloopThreads,
              add.echo
            )
            maybeError match {
              case Left(err) =>
                scribe.error(s"Error adding build tool ${add.buildTool}: $err")
              case Right(()) =>
            }
            maybeError
          }
          add.onDone(res)
        case addAllFromFile: Message.AddAllFromFile =>
          def proceed(): Try[Unit] =
            Try {
              val buildTools = inState(
                "Reading saved BSP servers from disk",
                progress = "Reading saved BSP servers from disk"
              ) {
                Persist.load(addAllFromFile.path, server.tools)
              }
              for (buildTool <- buildTools) {
                val maybeError = tryAdd(
                  buildTool,
                  buildTool.extraLaunchers :+ buildTool.launcher(server.tools),
                  addAllFromFile.log,
                  addAllFromFile.bspPool,
                  addAllFromFile.bloopThreads
                )
                maybeError match {
                  case Left(err) =>
                    scribe.error(s"Error adding build tool $buildTool: $err")
                  case Right(()) =>
                }
              }
            }
          val res = addAllFromFile.state match {
            case Some(state) =>
              inState(state) {
                proceed()
              }
            case None =>
              proceed()
          }
          addAllFromFile.onDone(res)
        case remove0: Message.Remove =>
          val res = Try(remove(remove0.info, remove0.hard))
          remove0.onDone(res)
      }
    }
    finally
      activeMessages = Nil

  /** `echo` is where a build tool's own output goes besides its logger - the console of whoever
    * asked for the load, for the build tools that have something to say while they start.
    */
  private def tryAdd(
    buildTool: BuildTool,
    launchers: Seq[BuildServerLauncher],
    log: String => Unit,
    bspPool: ExecutorService,
    bloopThreads: () => BloopThreads,
    echo: Option[String => Unit] = None
  ): Either[String, Unit] =
    if (closed.get()) Left(closedMessage)
    else inState(
      s"Adding ${buildTool.description(server.workingDir)}",
      progress = s"Adding ${buildTool.description(server.workingDir)}"
    ) {
      val connections = launchers.map { launcher =>
        val (logger, ownOutputLogger) = createLoggers(
          server.loggerManager,
          server.workingDir,
          launcher.info.workspace,
          launcher.info.id,
          launcher.info.label
        )
        // Named, since this lands among the lines the command prints itself, and interleaved with
        // whatever the other launchers of the same build tool have to say
        val outputLogger =
          echo.filter(_ => buildTool.echoesOutput).fold(ownOutputLogger) { echo0 =>
            ownOutputLogger.alsoLogTo { line =>
              echo0(if (line.isEmpty) "" else s"[${launcher.preliminaryDisplayName}] $line")
            }
          }
        val conn = inState(
          s"Starting ${launcher.preliminaryDisplayName} BSP server",
          Some(logger),
          progress = s"Starting ${launcher.preliminaryDisplayName} BSP server"
        ) {
          BspUtil.bspServerFromInfo(
            launcher,
            log,
            () =>
              server.createBuildClient(
                launcher.info.id,
                BspConnection.enhancedName(launcher.preliminaryDisplayName)
              ),
            server.languageClient,
            launcher.info.id,
            launcher.preliminaryDisplayName,
            bspPool,
            bloopThreads,
            server.javaHome,
            server.bloopJavaHome,
            logger,
            outputLogger,
            server.logJsonrpcInput
          )
        }
        scribe.info(
          s"${launcher.preliminaryDisplayName} BSP server initialization result: ${conn.params}"
        )
        conn
      }

      add(buildTool, connections)
    }

  /** Adds connections to the state, or shuts them down if the BSP servers are being closed */
  private[bsp] def add(buildTool: BuildTool, conns: Seq[BspConnection]): Either[String, Unit] = {
    @tailrec
    def loop(): Either[String, Unit] =
      if (closed.get()) {
        conns.foreach(closeConnection(_))
        Left(closedMessage)
      }
      else {
        val current = stateRef.get()
        current.add(buildTool, conns) match {
          case Left(err) => Left(err)
          case Right(updated) =>
            if (stateRef.compareAndSet(current, updated)) Right(())
            else loop()
        }
      }
    loop().flatMap { _ =>
      // close() may have drained the state right before we updated it: our connections are then
      // still in it, and nobody else is going to shut them down
      if (closed.get()) {
        closeAll()
        Left(closedMessage)
      }
      else
        Right(())
    }
  }

  private def remove(info: BuildServerInfo, hard: Boolean): Option[BuildTool] = {
    // Taking the connection out of the state first, so that close() doesn't shut it down too
    val previous = stateRef.getAndUpdate(_.remove(info))
    previous.byInfo.get(info).flatMap { conn =>
      // Leaving graceful shutdowns some more time than close() does
      closeConnection(conn, shutdownTimeoutSeconds = if (hard) 2L else 10L, hard = hard)
      val buildToolOpt = previous.buildToolOf(info)
      if (buildToolOpt.isEmpty)
        scribe.error(s"No build tool found for $info (should not happen)")
      buildToolOpt
    }
  }

  // private def health(): Map[BuildServerInfo, Boolean] = {
  //   byInfo.map {
  //     case (info, conn) =>
  //       info -> conn.conn
  //   }
  //   ???
  // }

  def asJson: BspServersActor.AsJson = {
    val state0 = state()
    BspServersActor.AsJson(
      connections = connections.map {
        case (buildTool, conns) =>
          (buildTool, conns.map(_.asJson))
      },
      state = state0._1,
      stateLogger = state0._2.map(_.toString),
      awaitingMessages = awaitingMessages.toSeq.map(_.toString),
      activeMessages = activeMessages.map(_.toString)
    )
  }
}

object BspServersActor {

  private def closedMessage = "BSP servers are being shut down"

  /** Connections, grouped by build tool and indexed by workspace / name and by info, updated as a
    * whole
    */
  private[bsp] final case class State(
    connections: Seq[(BuildTool, Seq[BspConnection])],
    byWorkspaceAndName: Map[(os.Path, String), BspConnection],
    byInfo: Map[BuildServerInfo, BspConnection]
  ) {
    def add(buildTool: BuildTool, conns: Seq[BspConnection]): Either[String, State] = {
      val errorOpt = conns
        .iterator
        .flatMap { conn0 =>
          if (byWorkspaceAndName.contains((conn0.info.workspace, conn0.name)))
            Iterator(s"A connection for '${conn0.name}' in ${conn0.info.workspace} already exists")
          else if (byInfo.contains(conn0.info))
            Iterator(s"A connection for ${conn0.info} already exists")
          else
            Iterator.empty
        }
        .find(_ => true)

      errorOpt.toLeft {
        State(
          connections =
            if (connections.exists(_._1 == buildTool))
              connections.map {
                case (`buildTool`, currentConns) => (buildTool, currentConns ++ conns)
                case other                       => other
              }
            else
              connections :+ (buildTool -> conns),
          byWorkspaceAndName =
            byWorkspaceAndName ++ conns.map(conn0 => (conn0.info.workspace, conn0.name) -> conn0),
          byInfo = byInfo ++ conns.map(conn0 => conn0.info -> conn0)
        )
      }
    }

    def buildToolOf(info: BuildServerInfo): Option[BuildTool] =
      connections.find(_._2.exists(_.info == info)).map(_._1)

    def remove(info: BuildServerInfo): State =
      byInfo.get(info) match {
        case None => this
        case Some(conn) =>
          State(
            connections = connections.flatMap {
              case (buildTool, conns) =>
                if (conns.exists(_.info == info)) {
                  val remainingConns = conns.filter(_.info != info)
                  if (remainingConns.isEmpty) Nil
                  else Seq((buildTool, remainingConns))
                }
                else
                  Seq((buildTool, conns))
            },
            byWorkspaceAndName = byWorkspaceAndName - (conn.info.workspace -> conn.name),
            byInfo = byInfo - conn.info
          )
      }
  }

  private[bsp] object State {
    val empty: State = State(Nil, Map.empty, Map.empty)
  }
  sealed abstract class Message extends Product with Serializable
  object Message {
    final case class Add(
      buildTool: BuildTool,
      launchers: Seq[BuildServerLauncher],
      log: String => Unit,
      bspPool: ExecutorService,
      bloopThreads: () => BloopThreads,
      echo: Option[String => Unit],
      onDone: Try[Either[String, Unit]] => Unit
    ) extends Message
    final case class AddAllFromFile(
      path: os.Path,
      log: String => Unit,
      bspPool: ExecutorService,
      bloopThreads: () => BloopThreads,
      state: Option[String],
      onDone: Try[Unit] => Unit
    ) extends Message
    final case class Remove(
      info: BuildServerInfo,
      hard: Boolean,
      onDone: Try[Option[BuildTool]] => Unit
    ) extends Message
  }

  private def createLoggers(
    loggerManager: Logger.Manager,
    serverWorkingDir: os.Path,
    bspWorkspace: os.Path,
    id: String,
    label: String
  ): (Logger, Logger) = {
    val relPath = bspWorkspace.relativeTo(serverWorkingDir)
    val (pathPart, labelSuffix) = (relPath.ups, relPath.segments) match {
      case (0, Seq())    => ("wd", "")
      case (n, segments) => (("up-" * n) + segments.mkString("-"), s" $relPath")
    }
    val mainLogger = loggerManager.create(s"bsp-$id-$pathPart", label + labelSuffix)
    val outputLogger =
      loggerManager.create(s"bsp-output-$id-$pathPart", label + " (output)" + labelSuffix)
    (mainLogger, outputLogger)
  }

  final case class AsJson(
    connections: Seq[(BuildTool, Seq[BspConnection.AsJson])],
    state: Seq[String],
    stateLogger: Option[String],
    awaitingMessages: Seq[String],
    activeMessages: Seq[String]
  )
}
