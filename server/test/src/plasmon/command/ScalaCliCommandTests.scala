package plasmon.command

/** How the value of `plasmon server --scala-cli` becomes a command */
class ScalaCliCommandTests extends munit.FunSuite {

  test("single executable") {
    assertEquals(Server.scalaCliCommand(Some("/foo/scala-cli")), Seq("/foo/scala-cli"))
  }

  test("JSON array") {
    assertEquals(
      Server.scalaCliCommand(Some("""["java", "-jar", "/foo/scala-cli.jar"]""")),
      Seq("java", "-jar", "/foo/scala-cli.jar")
    )
  }

  test("malformed JSON array") {
    val ex = intercept[IllegalArgumentException] {
      Server.scalaCliCommand(Some("""["java", "-jar""""))
    }
    assert(ex.getMessage.contains("JSON array of strings"), clue = ex.getMessage)
  }

  test("empty JSON array") {
    intercept[IllegalArgumentException] {
      Server.scalaCliCommand(Some("[]"))
    }
  }
}
