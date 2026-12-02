package plasmon.servercommand

import plasmon.bsp.{BuildServerInfo, BuildTool}

class FindLoadedBuildToolTests extends munit.FunSuite {

  private val workspace = os.root / "workspace"

  private def find(
    loaded: Seq[BuildTool],
    toolId: String,
    currentFile: Option[os.Path] = None
  ) =
    ProjectOps.findLoadedBuildTool(loaded, toolId, currentFile)

  test("Scala CLI for the workspace") {
    // discovery leaves it out once loaded, so unloading used to fail on it
    val scalaCli = BuildTool.ScalaCli(workspace, Nil)
    val mill     = BuildTool.Mill(workspace)
    assertEquals(find(Seq(mill, scalaCli), scalaCli.id), Right(scalaCli))
  }

  test("Scala CLI for sources") {
    val scalaCli = BuildTool.ScalaCli(workspace, Seq(workspace / "foo.sc"))
    assertEquals(find(Seq(scalaCli), scalaCli.id), Right(scalaCli))
  }

  test("generic BSP connection") {
    // its id has no entry in BuildToolDiscover.map
    val bsp = BuildTool.Bsp(
      BuildServerInfo.Bsp(workspace, Left(workspace / ".bsp/foo.json"))
    )
    assertEquals(find(Seq(BuildTool.Mill(workspace), bsp), bsp.id), Right(bsp))
  }

  test("not loaded") {
    assert(find(Seq(BuildTool.Mill(workspace)), BuildTool.Sbt.id).isLeft)
  }

  test("several Scala CLI directories: the one closest to the current file") {
    val a     = BuildTool.ScalaCli(workspace / "a", Nil)
    val b     = BuildTool.ScalaCli(workspace / "b", Nil)
    val inner = BuildTool.ScalaCli(workspace / "b" / "inner", Nil)
    val all   = Seq(a, b, inner)
    assertEquals(find(all, BuildTool.ScalaCli.id, Some(workspace / "a" / "A.scala")), Right(a))
    assertEquals(find(all, BuildTool.ScalaCli.id, Some(workspace / "b" / "B.scala")), Right(b))
    assertEquals(
      find(all, BuildTool.ScalaCli.id, Some(workspace / "b" / "inner" / "C.scala")),
      Right(inner)
    )
    assert(find(all, BuildTool.ScalaCli.id, Some(workspace / "c" / "C.scala")).isLeft)
    assert(find(all, BuildTool.ScalaCli.id, None).isLeft)
  }
}
