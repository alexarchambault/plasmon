package plasmon.ide

import ch.epfl.scala.bsp4j as b
import plasmon.bsp.PlasmonBuildServer
import plasmon.index.{BspData, TargetData}

import java.lang.reflect.{InvocationHandler, Proxy}
import java.util.concurrent.{
  CancellationException,
  CompletableFuture,
  LinkedBlockingQueue,
  TimeUnit
}

import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Try}

class CompilationsTests extends munit.FunSuite {

  private given ExecutionContext = ExecutionContext.global

  private final case class CompileRequest(
    targets: Seq[b.BuildTargetIdentifier],
    result: CompletableFuture[b.CompileResult]
  )

  /** A build server whose compilations complete when the test says so */
  private def fakeBuildServer(
    requests: LinkedBlockingQueue[CompileRequest],
    compile: b.CompileParams => CompletableFuture[b.CompileResult] = _ =>
      new CompletableFuture[b.CompileResult]
  ): PlasmonBuildServer = {
    lazy val server: PlasmonBuildServer = Proxy
      .newProxyInstance(
        getClass.getClassLoader,
        Array(classOf[PlasmonBuildServer]),
        handler: InvocationHandler
      )
      .asInstanceOf[PlasmonBuildServer]
    lazy val handler: InvocationHandler = (_, method, args) =>
      method.getName match {
        case "buildTargetCompile" =>
          val params = args(0).asInstanceOf[b.CompileParams]
          val f      = compile(params)
          requests.add(CompileRequest(params.getTargets.asScala.toSeq, f))
          f
        case "hashCode" => System.identityHashCode(server)
        case "equals"   => args(0).asInstanceOf[AnyRef] eq server
        case "toString" => "fake-build-server"
        case other      => throw new UnsupportedOperationException(other)
      }
    server
  }

  private def target(name: String) =
    new b.BuildTargetIdentifier(s"file:///workspace/$name")

  private def compilations(
    buildServer: PlasmonBuildServer,
    targets: Seq[b.BuildTargetIdentifier],
    afterSuccessfulCompilation: Seq[b.BuildTargetIdentifier] => Unit = _ => ()
  ): Compilations = {
    val targetData = new TargetData
    targetData.buildServerOpt = Some(buildServer)
    for (t <- targets)
      targetData.targetToWorkspace(t) = os.root / "workspace"
    // the build servers aren't needed to find a target's build server
    val bspData = new BspData(os.root / "workspace", null)
    bspData.data = BspData.DataSeq(List(targetData))
    new Compilations(bspData, afterSuccessfulCompilation, () => (), bestEffortEnabled = false)
  }

  private def nextRequest(requests: LinkedBlockingQueue[CompileRequest]): CompileRequest =
    Option(requests.poll(10L, TimeUnit.SECONDS))
      .getOrElse(fail("No compilation request received"))

  private def result[T](f: Future[T]): Try[T] =
    Try(Await.ready(f, 10.seconds)).flatMap(_ => f.value.get)

  test("cancelAll fails running and queued compilations") {
    val requests   = new LinkedBlockingQueue[CompileRequest]
    val (t1, t2)   = (target("a"), target("b"))
    val compiler   = compilations(fakeBuildServer(requests), Seq(t1, t2))
    val running    = compiler.compileTarget(t1)
    val queued     = compiler.compileTarget(t2)
    val runningReq = nextRequest(requests)
    assertEquals(runningReq.targets, Seq(t1))

    compiler.cancelAll()

    for (f <- Seq(running, queued))
      result(f) match {
        case Failure(_: CancellationException) =>
        case other                             => fail(s"Expected a cancellation, got $other")
      }
  }

  test("cancelAll cancels the running compilations of all build servers") {
    val (requests1, requests2) =
      (new LinkedBlockingQueue[CompileRequest], new LinkedBlockingQueue[CompileRequest])
    val (t1, t2) = (target("a"), target("b"))
    val compiler = {
      def targetData(buildServer: PlasmonBuildServer, t: b.BuildTargetIdentifier) = {
        val data = new TargetData
        data.buildServerOpt = Some(buildServer)
        data.targetToWorkspace(t) = os.root / "workspace"
        data
      }
      val bspData = new BspData(os.root / "workspace", null)
      bspData.data = BspData.DataSeq(List(
        targetData(fakeBuildServer(requests1), t1),
        targetData(fakeBuildServer(requests2), t2)
      ))
      new Compilations(bspData, _ => (), () => (), bestEffortEnabled = false)
    }
    val compilations = Seq(compiler.compileTarget(t1), compiler.compileTarget(t2))
    val reqs         = Seq(nextRequest(requests1), nextRequest(requests2))

    assertEquals(compiler.cancelAll(), 2)

    for (req <- reqs)
      assert(req.result.isCancelled, s"Compile request of ${req.targets} not cancelled")
    for (f <- compilations)
      result(f) match {
        case Failure(_: CancellationException) =>
        case other                             => fail(s"Expected a cancellation, got $other")
      }

    // nothing left running: new compilations get sent right away
    val next = compiler.compileTarget(t1)
    val req  = nextRequest(requests1)
    assertEquals(req.targets, Seq(t1))
    val compileRes = new b.CompileResult(b.StatusCode.OK)
    req.result.complete(compileRes)
    assertEquals(result(next).get, compileRes)
  }

  test("an exception after a compilation fails it, and the next compilation still runs") {
    val requests = new LinkedBlockingQueue[CompileRequest]
    val (t1, t2) = (target("a"), target("b"))
    val compiler = compilations(
      fakeBuildServer(requests),
      Seq(t1, t2),
      afterSuccessfulCompilation = targets =>
        if (targets.contains(t1)) throw new Exception("after compilation")
    )
    val first  = compiler.compileTarget(t1)
    val second = compiler.compileTarget(t2)

    val compileRes = new b.CompileResult(b.StatusCode.OK)
    nextRequest(requests).result.complete(compileRes)
    result(first) match {
      case Failure(ex) => assertEquals(ex.getMessage, "after compilation")
      case other       => fail(s"Expected a failure, got $other")
    }

    val secondReq = nextRequest(requests)
    assertEquals(secondReq.targets, Seq(t2))
    secondReq.result.complete(compileRes)
    assertEquals(result(second).get, compileRes)
  }

  test("a compile request throwing right away fails its compilation, and the next one still runs") {
    val requests   = new LinkedBlockingQueue[CompileRequest]
    val (t1, t2)   = (target("a"), target("b"))
    val compileRes = new b.CompileResult(b.StatusCode.OK)
    val compiler = compilations(
      fakeBuildServer(
        requests,
        params =>
          if (params.getTargets.asScala.contains(t1)) throw new RuntimeException("compile request")
          else CompletableFuture.completedFuture(compileRes)
      ),
      Seq(t1, t2)
    )
    val first  = compiler.compileTarget(t1)
    val second = compiler.compileTarget(t2)

    result(first) match {
      case Failure(ex) => assertEquals(ex.getMessage, "compile request")
      case other       => fail(s"Expected a failure, got $other")
    }
    assertEquals(result(second).get, compileRes)
    assertEquals(nextRequest(requests).targets, Seq(t2))
  }

  test("already completed compile requests complete their compilations") {
    val requests   = new LinkedBlockingQueue[CompileRequest]
    val targets    = (1 to 5).map(n => target(s"t$n"))
    val compileRes = new b.CompileResult(b.StatusCode.OK)
    val compiler = compilations(
      fakeBuildServer(requests, _ => CompletableFuture.completedFuture(compileRes)),
      targets
    )
    val results = targets.map(compiler.compileTarget)
    for (f <- results)
      assertEquals(result(f).get, compileRes)
    assertEquals(requests.asScala.toVector.flatMap(_.targets).toSet, targets.toSet)
  }

  test("compile requests are sent without holding the queue lock") {
    val requests                          = new LinkedBlockingQueue[CompileRequest]
    val t1                                = target("a")
    var compilerOpt: Option[Compilations] = None
    val compileRes                        = new b.CompileResult(b.StatusCode.OK)
    val compiler = compilations(
      fakeBuildServer(
        requests,
        _ => {
          // asJson takes the queue lock: this would hang if the lock were held by the caller
          val other = Future(compilerOpt.get.asJson)
          Await.result(other, 10.seconds)
          CompletableFuture.completedFuture(compileRes)
        }
      ),
      Seq(t1)
    )
    compilerOpt = Some(compiler)
    assertEquals(result(compiler.compileTarget(t1)).get, compileRes)
  }
}
