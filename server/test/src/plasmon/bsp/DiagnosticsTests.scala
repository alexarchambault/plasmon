package plasmon.bsp

import ch.epfl.scala.bsp4j as b
import org.eclipse.lsp4j as l
import plasmon.ide.{Buffers, ScalaTarget, Trees}
import plasmon.index.{BspData, TargetData}
import plasmon.languageclient.PlasmonNoopLanguageClient

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*
import scala.meta.internal.mtags.GlobalSymbolIndex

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

  /** A Scala 3 file of a build target, with diagnostics for it
    *
    * The build target gives the dialect its versions get tokenized with, to adjust the positions of
    * diagnostics about former versions.
    */
  private final class Setup(val workspace: os.Path) {
    val file = workspace / "Foo.scala"
    val uri  = file.toNIO.toUri.toASCIIString

    val targetId = new b.BuildTargetIdentifier(workspace.toNIO.toUri.toASCIIString + "?id=foo")
    val module   = GlobalSymbolIndex.BuildTarget(targetId.getUri)

    val buffers        = Buffers()
    val languageClient = new RecordingLanguageClient
    val diagnostics = {
      val info = new b.BuildTarget(
        targetId,
        List.empty[String].asJava,
        List("scala").asJava,
        List.empty[b.BuildTargetIdentifier].asJava,
        new b.BuildTargetCapabilities
      )
      val scalaInfo = new b.ScalaBuildTarget(
        "org.scala-lang",
        "3.8.4",
        "3",
        b.ScalaPlatform.JVM,
        List.empty[String].asJava
      )
      val scalac = new b.ScalacOptionsItem(
        targetId,
        List.empty[String].asJava,
        List.empty[String].asJava,
        (workspace / "out").toNIO.toUri.toASCIIString
      )
      val targetData = new TargetData
      targetData.scalaTargetInfo(targetId) = ScalaTarget(info, scalaInfo, scalac, None, None)
      val bspData = new BspData(workspace, null)
      bspData.data = BspData.DataSeq(List(targetData))
      new Diagnostics(buffers, languageClient, new Trees(buffers, bspData), "Fake")
    }
    diagnostics.setTypes(
      Set(
        Diagnostics.Type.Syntax,
        Diagnostics.Type.Compilation,
        Diagnostics.Type.PresentationCompiler
      )
    )

    /** Has the editor hold `content`, with the server publishing the diagnostics of the file again,
      * as it does on changes
      */
    def change(content: String, version: Int): Unit = {
      buffers.put(file, content, version)
      diagnostics.diagDidChange(file)
    }

    def latest(): l.PublishDiagnosticsParams = {
      val params = languageClient.published.asScala.toVector.lastOption.getOrElse {
        fail("No diagnostics published")
      }
      assertEquals(params.getUri, uri)
      params
    }

    /** The diagnostics published last, along with the version they're about */
    def latestDiags(): (Seq[(Range, String)], Option[Int]) = {
      val params = latest()
      val diags = params.getDiagnostics.asScala.toVector.map { d =>
        (Range(d.getRange), d.getMessage.getLeft)
      }
      (diags, Option(params.getVersion).map(_.intValue))
    }
  }

  private final case class Range(startLine: Int, startChar: Int, endLine: Int, endChar: Int)
  private object Range {
    def apply(range: l.Range): Range =
      Range(
        range.getStart.getLine,
        range.getStart.getCharacter,
        range.getEnd.getLine,
        range.getEnd.getCharacter
      )
  }

  private def diagnostic(range: Range, message: String, source: String): l.Diagnostic =
    new l.Diagnostic(
      new l.Range(
        new l.Position(range.startLine, range.startChar),
        new l.Position(range.endLine, range.endChar)
      ),
      message,
      l.DiagnosticSeverity.Error,
      source
    )

  private def withSetup(f: Setup => Unit): Unit = {
    val workspace = os.temp.dir(prefix = "plasmon-test")
    try {
      val setup = new Setup(workspace)
      os.write(setup.file, "")
      f(setup)
    }
    finally os.remove.all(workspace)
  }

  test("syntax errors follow their code, and get dropped once it changes") {
    withSetup { setup =>
      import setup.*
      val broken  = "object Foo {\n  val n =\n}\n"
      val message = "expression expected"

      // the error is about the closing brace
      buffers.put(file, broken, 1)
      diagnostics.onSyntaxError(
        module,
        file,
        List(diagnostic(Range(2, 0, 2, 1), message, "scalameta"))
      )
      assertEquals(latestDiags(), (Seq((Range(2, 0, 2, 1), message)), Some(1)))

      // Published again before the parser reports on the new code: the error moves along with
      // its code, rather than disappearing until the parser reports it again
      change("// a comment\n" + broken, 2)
      assertEquals(latestDiags(), (Seq((Range(3, 0, 3, 1), message)), Some(2)))
      change("// a comment\n" + broken.replace("\n}", "\n  }"), 3)
      assertEquals(latestDiags(), (Seq((Range(3, 2, 3, 3), message)), Some(3)))

      // the code of the error is gone: no telling if it's still there
      change("// a comment\nobject Foo {\n  val n =\n", 4)
      assertEquals(latestDiags(), (Nil, Some(4)))

      // back to the code it's about
      change(broken, 5)
      assertEquals(latestDiags(), (Seq((Range(2, 0, 2, 1), message)), Some(5)))

      // the parser reporting no errors for the current code removes it for good
      change("object Foo {\n  val n = 2\n}\n", 6)
      diagnostics.onSyntaxError(module, file, Nil)
      change(broken, 7)
      assertEquals(latestDiags(), (Nil, Some(7)))
    }
  }

  test("presentation compiler diagnostics follow their code, and get dropped once it changes") {
    withSetup { setup =>
      import setup.*
      val code    = "object Foo {\n  val n: Int = \"a\"\n}\n"
      val message = "Found: String, Required: Int"

      buffers.put(file, code, 1)
      diagnostics.onPcDiagnostics(
        module,
        file,
        Seq(diagnostic(Range(1, 15, 1, 18), message, "Scala 3 presentation compiler"))
      )
      assertEquals(latestDiags(), (Seq((Range(1, 15, 1, 18), message)), Some(1)))

      // code added before the error: it moves along with its code
      change("// a comment\n" + code, 2)
      assertEquals(latestDiags(), (Seq((Range(2, 15, 2, 18), message)), Some(2)))
      change("// a comment\n" + code.replace("val n", "  val n"), 3)
      assertEquals(latestDiags(), (Seq((Range(2, 17, 2, 20), message)), Some(3)))

      // the code of the error changed: no telling if it's still there
      change("// a comment\n" + code.replace("\"a\"", "\"ab\""), 4)
      assertEquals(latestDiags(), (Nil, Some(4)))

      // the presentation compiler reporting about the current code
      diagnostics.onPcDiagnostics(
        module,
        file,
        Seq(diagnostic(Range(2, 15, 2, 19), message, "Scala 3 presentation compiler"))
      )
      assertEquals(latestDiags(), (Seq((Range(2, 15, 2, 19), message)), Some(4)))
    }
  }

  test("diagnostics reported after their code changed are about the code that was checked") {
    withSetup { setup =>
      import setup.*
      val message = "Not found: p"

      // the presentation compiler type checks "p", and reports once users typed more
      buffers.put(file, "pla", 3)
      diagnostics.onPcDiagnostics(
        module,
        file,
        Seq(diagnostic(Range(0, 0, 0, 1), message, "Scala 3 presentation compiler")),
        Some("p")
      )
      // its code changed since then: no telling if it's still there
      assertEquals(latestDiags(), (Nil, Some(3)))

      // same for the parser
      buffers.put(file, "object Foo {\n  val n =\n}\n// a comment\n", 4)
      diagnostics.onSyntaxError(
        module,
        file,
        List(diagnostic(Range(2, 0, 2, 1), "expression expected", "scalameta")),
        Some("object Foo {\n  val n =\n}\n")
      )
      assertEquals(latestDiags(), (Seq((Range(2, 0, 2, 1), "expression expected")), Some(4)))
    }
  }

  test("build server diagnostics of former versions of the code point to the nearest code") {
    withSetup { setup =>
      import setup.*
      val code    = "object Foo {\n  val n: Int = \"a\"\n}\n"
      val message = "Found: String, Required: Int"
      os.write.over(file, code)
      buffers.put(file, code, 1)

      val error =
        new b.Diagnostic(new b.Range(new b.Position(1, 15), new b.Position(1, 18)), message)
      error.setSeverity(b.DiagnosticSeverity.ERROR)
      diagnostics.onBuildPublishDiagnostics(
        new b.PublishDiagnosticsParams(
          new b.TextDocumentIdentifier(uri),
          targetId,
          List(error).asJava,
          true
        )
      )
      assertEquals(latestDiags(), (Seq((Range(1, 15, 1, 18), message)), Some(1)))

      // unlike presentation compiler diagnostics, these stay until the next compilation, even
      // once their code changed
      change(code.replace("\"a\"", "\"ab\""), 2)
      val (diags, version) = latestDiags()
      assertEquals(diags.map(_._2), Seq(message))
      assertEquals(version, Some(2))
    }
  }

  test("diagnostics of buffers without a version are published without one") {
    withSetup { setup =>
      import setup.*
      val code = "object Foo {\n  val n =\n}\n"
      buffers.put(file, code)
      diagnostics.onSyntaxError(
        module,
        file,
        List(diagnostic(Range(2, 0, 2, 1), "expression expected", "scalameta"))
      )
      assertEquals(latestDiags(), (Seq((Range(2, 0, 2, 1), "expression expected")), None))

      // nor do those of files that aren't opened
      buffers.remove(file)
      os.write.over(file, code)
      diagnostics.diagDidChange(file)
      assertEquals(latestDiags()._2, None)
    }
  }
}
