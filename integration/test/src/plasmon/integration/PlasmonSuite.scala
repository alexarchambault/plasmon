package plasmon.integration

import java.util.concurrent.TimeoutException

import scala.concurrent.{Await, Future}
import scala.concurrent.duration.{Duration, DurationLong, FiniteDuration, IntMult}
import scala.util.{Failure, Success, Try}

trait PlasmonSuite extends munit.FunSuite {
  def retryCount =
    if (System.getenv("CI") == null) 0
    else 2

  override def test(options: munit.TestOptions)(body: => Any)(implicit
    loc: munit.Location
  ): Unit = {
    val className = getClass.getName
    val (classNameInit, classNameLast) = {
      val a = className.split('.')
      (a.init, a.last)
    }
    super.test(options) {
      // munit starts its timeout right before running this
      val start                     = System.nanoTime()
      def elapsed(): FiniteDuration = (System.nanoTime() - start).nanos
      PlasmonSuite.lock.synchronized {
        System.err.println(
          s"${Console.BLUE}Running ${classNameInit.mkString(".")}" + "." +
            s"${Console.BOLD}$classNameLast${Console.RESET}${Console.BLUE}" + "." +
            s"${Console.BOLD}${options.name}${Console.RESET}"
        )
        TestLogs.capturing(className, options.name) {
          def handleError(ex: Throwable, willRetry: Boolean): Unit = {
            val color = if (willRetry) Console.YELLOW else Console.RED
            val msg   = if (willRetry) "Attempt failed" else "Failed"
            System.err.println(
              s"$color$msg: ${classNameInit.mkString(".")}" + "." +
                s"${Console.BOLD}$classNameLast${Console.RESET}$color" + "." +
                s"${Console.BOLD}${options.name}${Console.RESET}"
            )
            ex.printStackTrace(System.err)
            // When the console is redirected, System.err already is the log file.
            if (!TestLogs.quietConsole)
              TestLogs.current.foreach { log =>
                log.println(s"$msg: $className.${options.name}")
                ex.printStackTrace(log.stream)
              }
          }
          val res = {
            def attempt(): Try[Any] =
              Try(body).flatMap {
                case f: Future[?] =>
                  // shouldn't be a problem to await that, given that munit doesn't run tests concurrently
                  Try(Await.result(f, munitTimeout))
                case other =>
                  Success(other)
              }

            def helper(remaining: Int): Any =
              attempt() match {
                case Success(any) =>
                  any
                case Failure(ex) =>
                  // Past the timeout, munit reports a failure whatever happens next
                  val retry = remaining > 0 && elapsed() < munitTimeout
                  handleError(ex, retry)
                  if (retry)
                    helper(remaining - 1)
                  else
                    throw ex
              }

            val res0 = helper(retryCount)
            // munit doesn't interrupt synchronous tests: its timeout only marks them as failed
            // once they return. Fail here too, so that the log of the test, with whatever made it
            // slow, is kept rather than deleted as the one of a successful test.
            val elapsed0 = elapsed()
            if (elapsed0 > munitTimeout)
              throw new TimeoutException(
                s"Test passed, but took ${elapsed0.toSeconds} s, more than its $munitTimeout timeout"
              )
            res0
          }
          System.err.flush()
          res
        }
      }
    }
  }

  override def munitTimeout: Duration =
    (2 * (1 + retryCount)) * TestUtil.baseTimeout
}

object PlasmonSuite {
  private val lock = new Object
}
