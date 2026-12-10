package plasmon.ide

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import plasmon.PlasmonEnrichments.XtensionStringDoc
import plasmon.bsp.PlasmonBuildClientImpl

import java.util.concurrent.{CancellationException, LinkedBlockingQueue, TimeUnit}

import scala.concurrent.{Future, Promise}
import scala.meta.Dialect
import scala.meta.internal.mtags.GlobalSymbolIndex
import scala.util.Try

class ParserQueue(
  buffers: Buffers,
  trees: Trees
) extends AutoCloseable {

  import ParserQueue.*

  private val queue             = new LinkedBlockingQueue[Element]
  @volatile private var stopped = false

  /** Fails the checks nobody is going to run anymore, once the parser thread is gone */
  private def failPending(): Unit = {
    lazy val ex = new CancellationException("Parser queue closed")
    Iterator.continually(queue.poll()).takeWhile(_ != null).foreach(_.promise.tryFailure(ex))
  }

  private val parserThread: Thread =
    new Thread("parser") {
      setDaemon(true)
      override def run(): Unit =
        try
          while (true)
            for (elem <- Option(queue.poll(1L, TimeUnit.SECONDS)))
              try
                elem.promise.complete {
                  Try {
                    // the code parsed is the buffer's, if it didn't change while parsing (if it
                    // did, the change queued another check, which reports the errors of the new
                    // code)
                    val before = buffers.get(elem.path)
                    if (before.nonEmpty) {
                      val diags = trees.didChange(elem.dialect, elem.path)
                      if (buffers.get(elem.path) == before)
                        elem.buildClient.onSyntaxError(elem.module, elem.path, diags, before)
                    }
                  }
                }
              catch {
                // Try lets InterruptedException-s through
                case t: Throwable =>
                  elem.promise.tryFailure(t)
                  throw t
              }
        catch {
          case _: InterruptedException =>
          // normal exit
          case t: Throwable =>
            scribe.error("Exception caught in parser thread", t)
        }
        finally {
          stopped = true
          failPending()
          scribe.info("Parser thread exiting")
        }
    }

  parserThread.start()

  def check(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    buildClient: PlasmonBuildClientImpl,
    dialect: Dialect
  ): Future[Unit] =
    if (path.last.isScalaFilename) {
      val promise = Promise[Unit]()
      queue.offer(Element(module, path, promise, buildClient, dialect))
      // the parser thread may have drained the queue for the last time before we added to it
      if (stopped)
        failPending()
      promise.future
    }
    else
      Future.successful(())

  def close(): Unit = {
    parserThread.interrupt()
  }

  def asJson: ParserQueue.AsJson =
    ParserQueue.AsJson()
}

object ParserQueue {
  private final case class Element(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    promise: Promise[Unit],
    buildClient: PlasmonBuildClientImpl,
    dialect: Dialect
  )

  final case class AsJson()

  given JsonValueCodec[AsJson] =
    JsonCodecMaker.make
}
