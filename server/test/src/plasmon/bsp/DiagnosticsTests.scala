package plasmon.bsp

import ch.epfl.scala.bsp4j as b
import org.eclipse.lsp4j as l
import plasmon.ide.Buffers
import plasmon.languageclient.PlasmonNoopLanguageClient

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

class DiagnosticsTests extends munit.FunSuite {

  class RecordingLanguageClient extends PlasmonNoopLanguageClient {
    val published = new ConcurrentLinkedQueue[l.PublishDiagnosticsParams]
    override def publishDiagnostics(diagnostics: l.PublishDiagnosticsParams): Unit =
      published.add(diagnostics)
  }

  test("buffered diagnostics are published when the compilation task finishes") {
    val workspace = os.temp.dir(prefix = "plasmon-test")
    try {
      val file = workspace / "Foo.scala"
      os.write(file, "object Foo {\n  val n: Int = \"a\"\n}\n")
      val uri = file.toNIO.toUri.toASCIIString

      val languageClient = new RecordingLanguageClient
      val client = new PlasmonBuildClientImpl(
        languageClient,
        Buffers(),
        // only needed to adjust the positions of diagnostics of files edited since compilation
        null,
        _ => (),
        "fake",
        "Fake"
      )

      val target = new b.BuildTargetIdentifier(workspace.toNIO.toUri.toASCIIString)
      def publish(reset: Boolean, diags: b.Diagnostic*): Unit =
        client.onBuildPublishDiagnostics(
          new b.PublishDiagnosticsParams(
            new b.TextDocumentIdentifier(uri),
            target,
            diags.asJava,
            reset
          )
        )

      val error = new b.Diagnostic(
        new b.Range(new b.Position(1, 15), new b.Position(1, 18)),
        "Found: String, Required: Int"
      )
      error.setSeverity(b.DiagnosticSeverity.ERROR)

      publish(reset = true)
      publish(reset = false, error)

      def lastPublishedMessages(): Seq[String] =
        languageClient.published.asScala.toVector.lastOption.toSeq.flatMap { params =>
          assertEquals(params.getUri, uri)
          params.getDiagnostics.asScala.toVector.map(_.getMessage.getLeft)
        }

      // the error for the same file as the previous notification is buffered
      assertEquals(lastPublishedMessages(), Nil)

      client.buildTaskFinish(new b.TaskFinishParams(new b.TaskId("task-1"), b.StatusCode.ERROR))

      assertEquals(lastPublishedMessages(), Seq("Found: String, Required: Int"))
    }
    finally os.remove.all(workspace)
  }
}
