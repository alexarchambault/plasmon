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

  private val inlayHintsSource =
    """  def twice[T](t: T) = List(t, t)
      |  val nums = twice(2)
      |  def sortedNums = nums.sorted
      |  val (first, second) = (nums.head, "a")
      |""".stripMargin

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    mode                                           <- modes
  }
    test("inlay hints" + testNameSuffix + mode.testNameSuffix) {
      val project = Project(mode, scalaVersion, jvm, serverOpt)
      project.run(
        inlayHintsSource,
        extraServerOpts = Seq(
          "--inlay-hints",
          "inferred-types,type-parameters,implicit-arguments,hints-in-pattern-match"
        )
      ) { (workspace, driver, positions, sourceFile, osOpt) =>
        checkTextFixture(
          project.fixture("inlay-hints", "inlay-hints.txt"),
          inlayHintsText(driver.inlayHints(workspace / sourceFile)),
          osOpt
        )
      }
    }

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    if scalaVersion.label == "3"
    mode <- lspOnlyModes
  }
    test("inlay hints settings" + testNameSuffix + mode.testNameSuffix) {
      val project            = Project(mode, scalaVersion, jvm, serverOpt)
      val client             = new MockLanguageClient {}
      val clientCapabilities = new l.ClientCapabilities
      clientCapabilities.setWorkspace {
        val cap = new l.WorkspaceClientCapabilities
        cap.setInlayHint(new l.InlayHintWorkspaceCapabilities(true))
        cap
      }
      project.run(
        inlayHintsSource,
        client = client,
        clientCapabilities = clientCapabilities
      ) { (workspace, driver, positions, sourceFile, osOpt) =>
        val lspDriver = driver match {
          case lsp: ServerDriver.Lsp => lsp
          case other                 => sys.error(s"Expected an LSP driver, got $other")
        }
        val path = workspace / sourceFile

        // none by default
        expect(driver.inlayHints(path).isEmpty)

        // VS Code sends the whole plasmon section, under its name
        val refreshes = client.inlayHintsRefreshes
        lspDriver.didChangeConfiguration(
          com.google.gson.JsonParser.parseString(
            """{"plasmon": {"inlayHints": {"inferredTypes": {"enable": true}}}}"""
          )
        )
        expect(client.awaitInlayHintsRefresh(refreshes, baseTimeout))
        checkTextFixture(
          project.fixture("inlay-hints", "inlay-hints-settings.txt"),
          inlayHintsText(driver.inlayHints(path)),
          osOpt
        )

        // a successful compilation can change what the hints say
        val refreshes0 = client.inlayHintsRefreshes
        driver.compile(path)
        expect(client.awaitInlayHintsRefresh(refreshes0, baseTimeout))
      }
    }

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    mode                                           <- modes
  }
    test("rename" + testNameSuffix + mode.testNameSuffix) {
      renameTest(mode, scalaVersion, jvm, serverOpt)
    }

  // One error per test: compilers can stop at the first errors (Scala 3 gets to the missing
  // members only when all names were found)
  /** An error, from <1> to <2> in `body`, and the code actions for it
    *
    * @param scala2Error
    *   the error as the Scala 2 compiler reports it
    * @param scala3Error
    *   the error as the Scala 3 compiler reports it
    * @param pcReportsIt
    *   whether presentation compilers for Scala 3 report it too (those for Scala 2 report nothing)
    */
  private final case class CodeActionsCase(
    name: String,
    body: String,
    scala2Error: String,
    scala3Error: String,
    pcReportsIt: Boolean
  )
  private val codeActionsCases = Seq(
    CodeActionsCase(
      "import missing symbol",
      "  def later = <1>Future<2>.successful(1)\n",
      "not found: value Future",
      "Not found: Future",
      pcReportsIt = true
    ),
    CodeActionsCase(
      "implement abstract members",
      "  val task = new <1>Runnable {}<2>\n",
      "object creation impossible, since method run in trait Runnable of type ()Unit is not defined",
      "object creation impossible, since def run(): Unit in trait Runnable is not defined",
      // reported by RefChecks, a phase presentation compilers don't run
      pcReportsIt = false
    )
  )

  for {
    (scalaVersion, serverOpt, jvm, testNameSuffix) <- scalaCliValues
    codeActionsCase                                <- codeActionsCases
    // The 2.13-compat presentation compiler is a Scala 3 one
    pcReportsIt = codeActionsCase.pcReportsIt &&
      (scalaVersion.label == "3" || scalaVersion.label.endsWith("-compat"))
    // The command line relies on the presentation compiler reporting the error here, with no
    // build server to report it
    mode <- if (pcReportsIt) modes else lspOnlyModes
  }
    test(s"code actions ${codeActionsCase.name}" + testNameSuffix + mode.testNameSuffix) {
      val project = Project(mode, scalaVersion, jvm, serverOpt)
      project.run(codeActionsCase.body) { (workspace, driver, positions, sourceFile, osOpt) =>
        val path = workspace / sourceFile

        // What an editor would get, and pass along with its requests. The build server would
        // report the errors, but builds are replayed here, with no diagnostics.
        val diagnostics = driver match {
          case _: ServerDriver.Lsp if !pcReportsIt =>
            val error =
              if (scalaVersion.label == "3") codeActionsCase.scala3Error
              else codeActionsCase.scala2Error
            val diag = new l.Diagnostic(
              new l.Range(positions.lspPos(sourceFile, 1), positions.lspPos(sourceFile, 2)),
              error
            )
            diag.setSeverity(l.DiagnosticSeverity.Error)
            Seq(diag)
          case lsp: ServerDriver.Lsp =>
            lsp.executeCommand("plasmon/enablePcDiagnostics", java.lang.Boolean.TRUE)
            lsp.didOpen(path, 0, os.read(path))
            lsp.awaitDiagnostics(path, baseTimeout).getDiagnostics.asScala.toSeq
          case _: ServerDriver.Cli =>
            Nil
        }

        val line  = positions.lspPos(sourceFile, 1).getLine
        val range = new l.Range(new l.Position(line, 0), new l.Position(line + 1, 0))

        val actions = driver.codeActions(path, range, diagnostics)
        checkTextFixture(
          project.fixture("code-actions", codeActionsCase.name.replace(' ', '-') + ".txt"),
          codeActionsText(actions),
          osOpt
        )

        // Not asked for
        expect(driver.codeActions(path, range, diagnostics, only = Seq("refactor")).isEmpty)
      }
    }

  private def renameTest(
    mode: TestMode,
    scalaVersion: Labelled[String],
    jvm: Labelled[String],
    serverOpt: Seq[String]
  ): Unit = {
    // Two files, for renames across files - and compiled, for their semanticdb
    val buildTool = SingleModuleBuildTool.Replayed(
      SingleModuleBuildTool.ScalaCli(),
      os.sub / "lsp-features-tests/two-files/scala-cli" /
        s"scala-${scalaVersion.recordingLabel}" / s"jvm-${jvm.label}"
    )
    def fixture(name: os.SubPath): os.Path =
      fixtureDir / "plasmon/integration/lsp-features-tests/rename" /
        s"scala-${scalaVersion.label}" / s"jvm-${jvm.label}" / name

    val (actualPath, files) = buildTool.singleModule(
      "test-mod",
      Map(
        os.sub / "Foo.scala" ->
          s"""//> using scala ${scalaVersion.value}
             |//> using jvm ${jvm.value}
             |
             |object Foo {
             |  def greet(name: String): String = {
             |    val pre<1>fix = "Hello, "
             |    prefix + name
             |  }
             |  def shout(name: String) = gre<2>et(name).toUpperCase
             |  def size = List(1).len<3>gth
             |}
             |""".stripMargin,
        os.sub / "Bar.scala" ->
          """object Bar {
            |  val message = Foo.greet("Bar")
            |}
            |""".stripMargin
      )
    )

    withWorkspaceServerPositions(
      mode = mode,
      extraServerOpts = Seq("--jvm", jvm.value) ++ serverOpt,
      timeout = Some(buildTool.defaultTimeout)
    )(files*) {
      (workspace, driver, positions, osOpt) =>
        buildTool.setup(workspace, driver, osOpt)

        val foo     = actualPath(os.sub / "Foo.scala")
        val bar     = actualPath(os.sub / "Bar.scala")
        val content = positions.content(foo)

        def checkFiles(step: String): Unit =
          for (file <- Seq(foo, bar))
            checkTextFixture(fixture(os.sub / step / file.last), os.read(workspace / file), osOpt)

        // A method, used in both files
        val greetRange = driver.prepareRename(workspace / foo, positions.lspPos(foo, 2))
        expect(greetRange.map(textAt(content, _)).contains("greet"))
        expect(driver.rename(workspace / foo, positions.lspPos(foo, 2), "welcome").isRight)
        checkFiles("method")

        // A local value, that the presentation compiler renames (the edits above left its
        // position alone)
        val prefixRange = driver.prepareRename(workspace / foo, positions.lspPos(foo, 1))
        expect(prefixRange.map(textAt(content, _)).contains("prefix"))
        expect(driver.rename(workspace / foo, positions.lspPos(foo, 1), "salutation").isRight)
        checkFiles("local")

        // A method of the standard library, that can't be renamed
        expect(driver.prepareRename(workspace / foo, positions.lspPos(foo, 3)).isEmpty)
        expect(driver.rename(workspace / foo, positions.lspPos(foo, 3), "size").isLeft)
        checkFiles("local")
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

    def run(
      objectBody: String,
      extraServerOpts: Seq[String] = Nil,
      client: l.services.LanguageClient = new MockLanguageClient {},
      clientCapabilities: l.ClientCapabilities = new l.ClientCapabilities
    )(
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
        client = client,
        clientCapabilities = clientCapabilities,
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

  /** Code actions, with their kind, title and edits */
  def codeActionsText(actions: Seq[l.CodeAction]): String =
    actions
      .map { action =>
        val edits = Option(action.getEdit)
          .flatMap(edit => Option(edit.getChanges))
          .toSeq
          .flatMap(_.asScala.values.flatMap(_.asScala))
          .map { edit =>
            val start = edit.getRange.getStart
            val end   = edit.getRange.getEnd
            s"  ${start.getLine}:${start.getCharacter}-${end.getLine}:${end.getCharacter} " +
              pprint.Util.literalize(edit.getNewText)
          }
        (s"${action.getKind} ${action.getTitle}" +: edits).mkString("\n")
      }
      .mkString("", "\n", "\n")

  /** One line per hint, with its position, kind and label */
  def inlayHintsText(hints: Seq[l.InlayHint]): String =
    hints
      .map { hint =>
        val label =
          if (hint.getLabel.isLeft) hint.getLabel.getLeft
          else hint.getLabel.getRight.asScala.map(_.getValue).mkString
        val pos = hint.getPosition
        s"${pos.getLine}:${pos.getCharacter} ${Option(hint.getKind).fold("-")(_.toString)} $label"
      }
      .mkString("", "\n", "\n")

  /** The text a range covers, in `content`. */
  def textAt(content: String, range: l.Range): String = {
    val lineStarts = content.linesWithSeparators.scanLeft(0)(_ + _.length).toVector
    def offset(pos: l.Position): Int =
      math.min(content.length, lineStarts(pos.getLine) + pos.getCharacter)
    content.substring(offset(range.getStart), offset(range.getEnd))
  }

}
