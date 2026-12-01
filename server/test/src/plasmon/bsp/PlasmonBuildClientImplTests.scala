package plasmon.bsp

import ch.epfl.scala.bsp4j as b
import plasmon.ide.{Buffers, Trees}
import plasmon.languageclient.PlasmonNoopLanguageClient

class PlasmonBuildClientImplTests extends munit.FunSuite {

  private def withClient(f: PlasmonBuildClientImpl => Unit): Unit = {
    val buffers = Buffers()
    val client = new PlasmonBuildClientImpl(
      PlasmonNoopLanguageClient,
      buffers,
      new Trees(buffers, null),
      _ => (),
      "test",
      "Test"
    )
    try f(client)
    finally client.close()
  }

  private def start(client: PlasmonBuildClientImpl, taskId: String, targetUri: String): Unit = {
    val params = new b.TaskStartParams(new b.TaskId(taskId))
    params.setDataKind(b.TaskStartDataKind.COMPILE_TASK)
    params.setData(new b.CompileTask(new b.BuildTargetIdentifier(targetUri)))
    client.buildTaskStart(params)
  }

  private def progress(
    client: PlasmonBuildClientImpl,
    taskId: String,
    count: Long,
    total: Long
  ): Unit = {
    val params = new b.TaskProgressParams(new b.TaskId(taskId))
    params.setProgress(count)
    params.setTotal(total)
    client.buildTaskProgress(params)
  }

  private def finish(client: PlasmonBuildClientImpl, taskId: String): Unit =
    client.buildTaskFinish(new b.TaskFinishParams(new b.TaskId(taskId), b.StatusCode.OK))

  test("forget compiled targets once their task finishes") {
    withClient { client =>
      val uri = "file:///project/?id=a"
      start(client, "1", uri)
      assertEquals(client.trackedProgressUris(), Set(uri))
      progress(client, "1", 1L, 2L)
      assertEquals(client.progressFor(uri), Some((1L, 2L)))
      finish(client, "1")
      assertEquals(client.trackedProgressUris(), Set.empty[String])
      assertEquals(client.progressFor(uri), None)
    }
  }

  test("keep tracking a newer task for the same target when an older one finishes") {
    withClient { client =>
      val uri = "file:///project/?id=a"
      start(client, "1", uri)
      start(client, "2", uri)
      progress(client, "2", 3L, 4L)
      finish(client, "1")
      assertEquals(client.trackedProgressUris(), Set(uri))
      assertEquals(client.progressFor(uri), Some((3L, 4L)))
      finish(client, "2")
      assertEquals(client.trackedProgressUris(), Set.empty[String])
    }
  }
}
