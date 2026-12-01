package plasmon.bsp

import ch.epfl.scala.bsp4j as b
import plasmon.{Logger, TestLogger}
import plasmon.ide.Buffers
import plasmon.languageclient.{PlasmonLanguageClient, PlasmonNoopLanguageClient}

import java.lang.reflect.{InvocationHandler, Method, Proxy}
import java.nio.channels.SocketChannel
import java.util.concurrent.{CompletableFuture, TimeUnit}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import scala.concurrent.ExecutionContext
import scala.util.Try

class BspServersActorTests extends munit.FunSuite {

  private val workspace = os.Path("/workspace")

  /** Counts the shutdown requests it receives (and never answers them if `hangOnShutdown`), records
    * `build/exit`, answers nothing else
    */
  private final class FakeBuildServer(hangOnShutdown: Boolean = false) {
    val shutdownCount = new AtomicInteger
    val exitCalled    = new AtomicBoolean
    val server: PlasmonBuildServer =
      Proxy.newProxyInstance(
        classOf[PlasmonBuildServer].getClassLoader,
        Array(classOf[PlasmonBuildServer]),
        new InvocationHandler {
          def invoke(proxy: Object, method: Method, args: Array[Object]): Object =
            method.getName match {
              case "buildShutdown" =>
                shutdownCount.incrementAndGet()
                if (hangOnShutdown) new CompletableFuture[Object]
                else CompletableFuture.completedFuture[Object](null)
              case "onBuildExit" =>
                exitCalled.set(true)
                null
              case "hashCode" => Integer.valueOf(System.identityHashCode(proxy))
              case "equals"   => java.lang.Boolean.valueOf(proxy eq args(0))
              case "toString" => "FakeBuildServer"
              case other      => throw new UnsupportedOperationException(other)
            }
        }
      ).asInstanceOf[PlasmonBuildServer]
  }

  // client, proc, and logger are left null: closing them fails, and the actor logs that and
  // goes on with the next shutdown step
  private def connection(
    info: BuildServerInfo,
    name: String,
    fake: FakeBuildServer = new FakeBuildServer
  ): BspConnection =
    BspConnection(
      new b.InitializeBuildResult(
        name,
        "0.1.0",
        b.Bsp4j.PROTOCOL_VERSION,
        new b.BuildServerCapabilities
      ),
      BuildServerLauncher(info, name, None),
      fake.server,
      null,
      None,
      null,
      null
    )

  private object FakeServer extends BspServersServerLike {
    def javaHome: os.Path                     = ???
    def logJsonrpcInput: Boolean              = false
    def enableBestEffortMode: Boolean         = false
    def bloopJavaHome: () => os.Path          = () => ???
    def workingDir: os.Path                   = workspace
    def loggerManager: Logger.Manager         = ???
    def tools: BuildTool.Tools                = ???
    def languageClient: PlasmonLanguageClient = PlasmonNoopLanguageClient
    def createBuildClient(buildToolId: String, buildToolName: String): PlasmonBuildClientImpl =
      ???
  }

  private def withActor[T](f: BspServersActor => T): T = {
    val ctx   = new castor.Context.Test()
    val actor = new BspServersActor(FakeServer)(using ctx)
    try f(actor)
    finally actor.close()
  }

  test("state add and remove keep all views consistent") {
    val mill   = BuildTool.Mill(workspace)
    val bloop  = BuildTool.Bloop(workspace)
    val conn1  = connection(BuildServerInfo.Mill(workspace), "mill-bsp")
    val conn2  = connection(BuildServerInfo.Bloop(workspace), "bloop")
    val state1 = BspServersActor.State.empty.add(mill, Seq(conn1)).toOption.get
    val state2 = state1.add(bloop, Seq(conn2)).toOption.get

    assertEquals(state2.connections, Seq(mill -> Seq(conn1), bloop -> Seq(conn2)))
    assertEquals(state2.byInfo.keySet, Set(conn1.info, conn2.info))
    assertEquals(
      state2.byWorkspaceAndName.keySet,
      Set(workspace -> "mill-bsp", workspace -> "bloop")
    )
    assertEquals(state2.buildToolOf(conn2.info), Some(bloop))

    assert(state2.add(mill, Seq(conn1)).isLeft)

    val state3 = state2.remove(conn1.info)
    assertEquals(state3.connections, Seq(bloop -> Seq(conn2)))
    assertEquals(state3.byInfo.keySet, Set(conn2.info))
    assertEquals(state3.byWorkspaceAndName.keySet, Set(workspace -> "bloop"))
    assertEquals(state3.remove(conn1.info), state3)
  }

  test("close shuts down each connection once, even if called several times") {
    val fake1 = new FakeBuildServer
    val fake2 = new FakeBuildServer
    withActor { actor =>
      assertEquals(
        actor.add(
          BuildTool.Mill(workspace),
          Seq(connection(BuildServerInfo.Mill(workspace), "mill-bsp", fake1))
        ),
        Right(())
      )
      assertEquals(
        actor.add(
          BuildTool.Bloop(workspace),
          Seq(connection(BuildServerInfo.Bloop(workspace), "bloop", fake2))
        ),
        Right(())
      )
      assertEquals(actor.connections.length, 2)

      actor.close()
      assert(actor.connections.isEmpty)
      assert(actor.byInfo.isEmpty)
      assert(actor.byWorkspaceAndName.isEmpty)

      actor.close()
    }
    assertEquals(fake1.shutdownCount.get(), 1)
    assertEquals(fake2.shutdownCount.get(), 1)
  }

  test("connections added after close are shut down right away") {
    val fake = new FakeBuildServer
    withActor { actor =>
      actor.close()
      val res =
        actor.add(
          BuildTool.Mill(workspace),
          Seq(connection(BuildServerInfo.Mill(workspace), "mill-bsp", fake))
        )
      assert(res.isLeft)
      assert(actor.connections.isEmpty)
      assertEquals(fake.shutdownCount.get(), 1)
    }
    assertEquals(fake.shutdownCount.get(), 1)
  }

  test("connections added concurrently with close are all shut down once") {
    val fakes = (0 until 50).map(_ => new FakeBuildServer)
    withActor { actor =>
      val threads: Seq[Thread] = fakes.zipWithIndex.map {
        case (fake, idx) =>
          val ws = workspace / s"project-$idx"
          val runnable: Runnable = () => {
            actor.add(
              BuildTool.Mill(ws),
              Seq(connection(BuildServerInfo.Mill(ws), "mill-bsp", fake))
            )
            ()
          }
          new Thread(runnable)
      }
      threads.take(25).foreach(_.start())
      actor.close()
      threads.drop(25).foreach(_.start())
      threads.foreach(_.join())
      assert(actor.connections.isEmpty)
    }
    for (fake <- fakes)
      assertEquals(fake.shutdownCount.get(), 1)
  }

  for (hard <- Seq(false, true))
    test(s"remove a connection whose server doesn't answer shutdown (hard: $hard)") {
      val ctx: castor.Context =
        new castor.Context.Simple(ExecutionContext.global, _.printStackTrace())
      val actor = new BspServersActor(FakeServer)(using ctx)
      try {
        val info        = BuildServerInfo.Bloop(workspace)
        val buildTool   = BuildTool.Bloop(workspace)
        val buildServer = new FakeBuildServer(hangOnShutdown = true)
        // closing it closes this channel
        val channel = SocketChannel.open()
        val proc    = BuildServerProcess.Socket(workspace / "bsp.sock", channel)
        val conn = BspConnection(
          params = new b.InitializeBuildResult(
            "fake",
            "0.1.0",
            b.Bsp4j.PROTOCOL_VERSION,
            new b.BuildServerCapabilities
          ),
          launcher = BuildServerLauncher(info, "Fake", None),
          conn = buildServer.server,
          proc = proc,
          remoteEndpoint = None,
          client = new PlasmonBuildClientImpl(
            PlasmonNoopLanguageClient,
            Buffers(),
            null,
            _ => (),
            "fake",
            "Fake"
          ),
          logger = TestLogger
        )
        assertEquals(actor.add(buildTool, Seq(conn)), Right(()))

        val done = new CompletableFuture[Try[Option[BuildTool]]]
        actor.send(BspServersActor.Message.Remove(info, hard, res => done.complete(res)))
        val res = done.get(30L, TimeUnit.SECONDS)

        assertEquals(res.get, Some(buildTool))
        assertEquals(buildServer.shutdownCount.get(), 1)
        assert(buildServer.exitCalled.get(), "build/exit not sent")
        assert(!channel.isOpen, "build server process not closed")
        assert(actor.connections.isEmpty)
        assert(actor.byWorkspaceAndName.isEmpty)
        assert(actor.byInfo.isEmpty)
      }
      finally actor.close()
    }
}
