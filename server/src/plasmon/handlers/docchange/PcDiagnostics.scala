package plasmon.handlers.docchange

import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.bsp.Diagnostics
import plasmon.ide.FutureCancelToken

import java.util.concurrent.{
  CancellationException,
  ConcurrentHashMap,
  Executors,
  ScheduledFuture,
  TimeUnit
}

import scala.concurrent.{ExecutionContext, Promise}
import scala.util.{Failure, Success}

/** Has presentation compilers type check the files whose build client reports their diagnostics
  *
  * Presentation compilers otherwise only compute diagnostics as a side effect of the requests they
  * get (hover, completion, …), on the files of these requests. Clients that get no diagnostics from
  * compilations (like notebooks, whose code is only ever type checked by presentation compilers)
  * want them as their files change, and get them this way, via the build client of their files.
  */
object PcDiagnostics {

  /** How long to wait after a change before type checking, so that a burst of changes (typing) only
    * gets type checked once
    *
    * Kept short, so that diagnostics show up right after users stop typing: a type check started
    * too early gets cancelled by the next change anyway (see `running`).
    */
  private def delayMs = 50L

  private lazy val scheduler = Executors.newSingleThreadScheduledExecutor { r =>
    val t = new Thread(r, "plasmon-pc-diagnostics")
    t.setDaemon(true)
    t
  }

  private val scheduled = new ConcurrentHashMap[os.Path, ScheduledFuture[?]]

  /** Cancels the type check of files that's been sent to their presentation compiler, by path */
  private val running = new ConcurrentHashMap[os.Path, Promise[Boolean]]

  /** Type checks `path` with its presentation compiler a bit later, if the build client of its
    * module reports presentation compiler diagnostics
    */
  def schedule(server: Server, path: os.Path): Unit =
    for {
      targetId <- server.bspData.inverseSources(path)
      client   <- server.bspData.buildClientOf(targetId)
      if client.diagnosticTypes.contains(Diagnostics.Type.PresentationCompiler)
    } {
      lazy val task: ScheduledFuture[?] = scheduler.schedule(
        (() => {
          scheduled.remove(path, task)
          typeCheck(server, path, targetId)
        }): Runnable,
        delayMs,
        TimeUnit.MILLISECONDS
      )
      Option(scheduled.put(path, task)).foreach(_.cancel(false))
      // a type check of the former code is useless now: if it's still waiting for the
      // presentation compiler, it's skipped
      Option(running.remove(path)).foreach(_.trySuccess(true))
    }

  /** Type checks the files opened in the editor, see [[schedule]] */
  def scheduleOpened(server: Server): Unit =
    for (path <- server.editorState.buffers.open)
      schedule(server, path)

  private def typeCheck(
    server: Server,
    path: os.Path,
    targetId: ch.epfl.scala.bsp4j.BuildTargetIdentifier
  ): Unit = {
    given ExecutionContext = server.pools.documentChangeEc
    val cancel             = Promise[Boolean]()
    val token              = FutureCancelToken(cancel.future)
    Option(running.put(path, cancel)).foreach(_.trySuccess(true))
    // the diagnostics get reported by the presentation compiler itself, see the emitDiagnostics
    // passed to the presentation compilers
    val resOpt = server.presentationCompilers.compile(
      new l.TextDocumentIdentifier(path.toNIO.toUri.toASCIIString),
      targetId,
      token
    )
    for (res <- resOpt)
      res.onComplete { res0 =>
        running.remove(path, cancel)
        res0 match {
          case Success(_)                        =>
          case Failure(_: CancellationException) =>
          case Failure(ex) => scribe.warn(s"Error type checking $path for diagnostics", ex)
        }
      }
  }
}
