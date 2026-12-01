package plasmon.pc

import java.util.concurrent.atomic.AtomicInteger

import scala.concurrent.{Await, ExecutionContext, Future, Promise}
import scala.concurrent.duration.DurationInt

/** Uncached presentation compilers must be shut down only once the requests sent to them complete
  */
class UncachedCompilerShutdownTests extends munit.FunSuite {

  private given ExecutionContext = ExecutionContext.global

  private def awaitShutdowns(count: AtomicInteger, expected: Int): Unit = {
    val deadline = System.currentTimeMillis() + 10000L
    while (count.get() < expected && System.currentTimeMillis() < deadline)
      Thread.sleep(10L)
  }

  test("shut down only after the returned future completes") {
    val shutdowns = new AtomicInteger
    val promises  = List.fill(3)(Promise[Int]())
    val result = PresentationCompilers.shutdownOnceDone(() => shutdowns.incrementAndGet()) {
      Future.sequence(promises.map(_.future))
    }
    assertEquals(shutdowns.get(), 0)
    promises.head.success(1)
    promises(1).success(2)
    Thread.sleep(100L)
    assertEquals(shutdowns.get(), 0)
    promises(2).success(3)
    assertEquals(Await.result(result, 10.seconds), List(1, 2, 3))
    awaitShutdowns(shutdowns, 1)
    assertEquals(shutdowns.get(), 1)
  }

  test("shut down after a failed future") {
    val shutdowns = new AtomicInteger
    val promise   = Promise[Int]()
    val result =
      PresentationCompilers.shutdownOnceDone(() => shutdowns.incrementAndGet())(promise.future)
    assertEquals(shutdowns.get(), 0)
    promise.failure(new Exception("nope"))
    intercept[Exception](Await.result(result, 10.seconds))
    awaitShutdowns(shutdowns, 1)
    assertEquals(shutdowns.get(), 1)
  }

  test("shut down if the function throws") {
    val shutdowns = new AtomicInteger
    val result = PresentationCompilers.shutdownOnceDone[Int](() => shutdowns.incrementAndGet()) {
      throw new Exception("nope")
    }
    intercept[Exception](Await.result(result, 10.seconds))
    awaitShutdowns(shutdowns, 1)
    assertEquals(shutdowns.get(), 1)
  }
}
