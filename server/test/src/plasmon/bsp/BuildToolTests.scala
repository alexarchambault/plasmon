package plasmon.bsp

class BuildToolTests extends munit.FunSuite {

  test("BSP ids depend on the connection details") {
    val workspace = os.root / "project"
    val a         = BuildTool.Bsp(BuildServerInfo.Bsp(workspace, workspace / ".bsp" / "a.json"))
    val b         = BuildTool.Bsp(BuildServerInfo.Bsp(workspace, workspace / ".bsp" / "b.json"))
    val c         = BuildTool.Bsp(BuildServerInfo.Socket(workspace, workspace / "bsp.sock"))

    val ids = Seq(a.id, b.id, c.id)
    assertEquals(ids.distinct.length, ids.length, ids)
    // the SHA-1 of empty input, which every BSP id used to end with
    for (id <- ids)
      assert(!id.endsWith("da39a3ee5e6b4b0d3255bfef95601890afd80709"), id)
    // stable across instances
    assertEquals(
      BuildTool.Bsp(BuildServerInfo.Bsp(workspace, workspace / ".bsp" / "a.json")).id,
      a.id
    )
  }
}
