package plasmon.integration

import com.eed3si9n.expecty.Expecty.expect
import org.eclipse.lsp4j as l
import plasmon.integration.TestUtil.*

import java.io.OutputStream

import scala.jdk.CollectionConverters.*

/** The LSP language features answered by the presentation compiler alone, beyond hover, definition
  * and completion (see [[BasicTests]] and [[CompletionTests]] for these).
  *
  * Replayed off a single-file Scala CLI recording: what's under test is what the presentation
  * compilers say, and how the server passes it on, not the build tool.
  */
class LspFeaturesTests extends PlasmonSuite {
  import LspFeaturesTests.*

  private def scalaCliValues: Seq[(Labelled[String], Seq[String], Labelled[String], String)] =
    for {
      (scalaVersionOpt, serverOpt, buildTool, jvm, testNameSuffix) <- scalaVersionBuildToolJvmValues
      if buildTool == SingleModuleBuildTool.ScalaCli()
      scalaVersion <- scalaVersionOpt
    } yield (scalaVersion, serverOpt, jvm, testNameSuffix)

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    mode                                           <- modes
  }
    test("document highlight" + testNameSuffix + mode.testNameSuffix) {
      val project = Project(mode, scalaVersion, jvm, serverOpt)
      project.run(
        """  def tw<1>ice(n: Int): Int = n * 2
          |  val first = twice(2) + twice(3)
          |  val second = fir<2>st + 1
          |""".stripMargin
      ) { (workspace, driver, positions, sourceFile, osOpt) =>
        for (pos <- Seq(1, 2))
          checkGsonFixture(
            project.fixture("document-highlight", s"highlights-$pos.json"),
            driver
              .documentHighlight(workspace / sourceFile, positions.lspPos(sourceFile, pos))
              .sortBy(h => (h.getRange.getStart.getLine, h.getRange.getStart.getCharacter))
              .toArray,
            osOpt,
            roundTrip = true
          )
      }
    }

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    mode                                           <- modes
  }
    test("type definition" + testNameSuffix + mode.testNameSuffix) {
      val project = Project(mode, scalaVersion, jvm, serverOpt)
      project.run(
        """  case class Box(n: Int)
          |  val b<1>ox = Box(2)
          |  def boxes = List(box, box)
          |  val cou<3>nt = box<2>es.length
          |""".stripMargin
      ) { (workspace, driver, positions, sourceFile, osOpt) =>
        // Box, in the same file, then List and Int, from the standard library
        for (pos <- Seq(1, 2, 3))
          checkJsoniterFixture(
            project.fixture("type-definition", s"type-definition-$pos.json"),
            goToTypeDefs(
              driver,
              workspace,
              workspace / sourceFile,
              positions.lspPos(sourceFile, pos)
            ),
            osOpt
          )
      }
    }

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    mode                                           <- modes
  }
    test("selection range" + testNameSuffix + mode.testNameSuffix) {
      val project = Project(mode, scalaVersion, jvm, serverOpt)
      project.run(
        """  val one = 1
          |  def total = List(1, 2).map(n => n + o<1>ne).sum
          |""".stripMargin
      ) { (workspace, driver, positions, sourceFile, osOpt) =>
        val ranges = driver.selectionRange(workspace / sourceFile, positions.lspPos(sourceFile, 1))
        expect(ranges.length == 1)
        // One line per range, from the innermost one outwards, with the code it selects
        val content = positions.content(sourceFile)
        val text = Iterator
          .iterate(ranges.head)(_.getParent)
          .takeWhile(_ != null)
          .map { range =>
            val start = range.getRange.getStart
            val end   = range.getRange.getEnd
            s"${start.getLine}:${start.getCharacter}-${end.getLine}:${end.getCharacter} " +
              textAt(content, range.getRange).replace("\r\n", "\n").replace("\n", "\\n")
          }
          .mkString("", "\n", "\n")
        checkTextFixture(project.fixture("selection-range", "selection-range-1.txt"), text, osOpt)
      }
    }

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    mode                                           <- modes
  }
    test("semantic tokens" + testNameSuffix + mode.testNameSuffix) {
      val project = Project(mode, scalaVersion, jvm, serverOpt)
      project.run(
        """  /** The answer */
          |  final val answer = 42
          |  def twice(n: Int): String = s"${n * 2}"
          |  var count: Long = answer.toLong
          |""".stripMargin
      ) { (workspace, driver, positions, sourceFile, osOpt) =>
        val tokens = driver.semanticTokens(workspace / sourceFile)
        expect(tokens != null)
        // One line per token, with its position, type, modifiers, and the code it spans
        val lines = positions.content(sourceFile).linesIterator.toVector
        val text = decodeSemanticTokens(tokens)
          .map { token =>
            val modifiers =
              if (token.modifiers.isEmpty) "" else token.modifiers.mkString(" [", ",", "]")
            s"${token.line}:${token.col} ${token.tokenType}$modifiers " +
              lines(token.line).slice(token.col, token.col + token.length)
          }
          .mkString("", "\n", "\n")
        checkTextFixture(project.fixture("semantic-tokens", "semantic-tokens.txt"), text, osOpt)
      }
    }
}

object LspFeaturesTests {

  /** A single `Foo.scala` file, whose `object Foo` holds the code of a test. */
  final case class Project(
    mode: TestMode,
    scalaVersion: Labelled[String],
    jvm: Labelled[String],
    serverOpt: Seq[String]
  ) {

    private val buildTool = SingleModuleBuildTool.Replayed(
      SingleModuleBuildTool.ScalaCli(),
      os.sub / "lsp-features-tests/scala-cli" /
        s"scala-${scalaVersion.recordingLabel}" / s"jvm-${jvm.label}"
    )

    def fixture(feature: String, name: String): os.Path =
      fixtureDir / "plasmon/integration/lsp-features-tests" / feature /
        s"scala-${scalaVersion.label}" / s"jvm-${jvm.label}" / name

    def run(objectBody: String, extraServerOpts: Seq[String] = Nil)(
      f: (os.Path, ServerDriver, Positions, os.SubPath, Option[OutputStream]) => Unit
    ): Unit = {
      val source =
        s"""//> using scala ${scalaVersion.value}
           |//> using jvm ${jvm.value}
           |
           |object Foo {
           |$objectBody}
           |""".stripMargin

      val (sourceFile, files) = buildTool.singleFile(os.sub / "Foo.scala", source)

      withWorkspaceServerPositions(
        mode = mode,
        extraServerOpts = Seq("--jvm", jvm.value) ++ serverOpt ++ extraServerOpts,
        timeout = Some(buildTool.defaultTimeout)
      )(files*) {
        (workspace, driver, positions, osOpt) =>
          buildTool.setup(workspace, driver, osOpt, compiles = false)
          f(workspace, driver, positions, sourceFile, osOpt)
      }
    }
  }

  /** The token types and modifiers of the legend the server advertises (those of Metals) */
  private val tokenTypes = Seq(
    "namespace",
    "type",
    "class",
    "enum",
    "interface",
    "struct",
    "typeParameter",
    "parameter",
    "variable",
    "property",
    "enumMember",
    "event",
    "function",
    "method",
    "macro",
    "keyword",
    "modifier",
    "comment",
    "string",
    "number",
    "regexp",
    "operator",
    "decorator"
  )
  private val tokenModifiers = Seq(
    "declaration",
    "definition",
    "readonly",
    "static",
    "deprecated",
    "abstract",
    "async",
    "modification",
    "documentation",
    "defaultLibrary"
  )

  final case class SemanticToken(
    line: Int,
    col: Int,
    length: Int,
    tokenType: String,
    modifiers: Seq[String]
  )

  /** Semantic tokens with absolute positions and names, rather than LSP's relative integers */
  def decodeSemanticTokens(tokens: l.SemanticTokens): Seq[SemanticToken] =
    tokens.getData.asScala.map(_.intValue).toVector.grouped(5)
      .foldLeft((0, 0, Vector.empty[SemanticToken])) {
        case ((line0, col0, acc), Vector(deltaLine, deltaCol, length, tpe, mods)) =>
          val line = line0 + deltaLine
          val col  = if (deltaLine == 0) col0 + deltaCol else deltaCol
          val token = SemanticToken(
            line,
            col,
            length,
            tokenTypes.lift(tpe).getOrElse(tpe.toString),
            tokenModifiers.indices.filter(idx => (mods & (1 << idx)) != 0).map(tokenModifiers)
          )
          (line, col, acc :+ token)
        case (_, other) =>
          sys.error(s"Malformed semantic tokens: ${other.length} integers left")
      }
      ._3

  /** The text a range covers, in `content`. */
  def textAt(content: String, range: l.Range): String = {
    val lineStarts = content.linesWithSeparators.scanLeft(0)(_ + _.length).toVector
    def offset(pos: l.Position): Int =
      math.min(content.length, lineStarts(pos.getLine) + pos.getCharacter)
    content.substring(offset(range.getStart), offset(range.getEnd))
  }

}
