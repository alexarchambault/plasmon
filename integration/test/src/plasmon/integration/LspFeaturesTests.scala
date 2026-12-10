package plasmon.integration

import plasmon.integration.TestUtil.*

import java.io.OutputStream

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

}
