package plasmon.ide

class BuffersTests extends munit.FunSuite {

  private val path = os.root / "workspace" / "Foo.scala"

  test("buffers keep the version the editor gave along with their content") {
    val buffers = Buffers()
    assertEquals(buffers.getWithVersion(path), None)

    buffers.put(path, "a", 1)
    assertEquals(buffers.get(path), Some("a"))
    assertEquals(buffers.getWithVersion(path), Some(("a", Some(1))))

    buffers.put(path, "b", 2)
    assertEquals(buffers.getWithVersion(path), Some(("b", Some(2))))
  }

  test("content put without a version has none, rather than that of former content") {
    val buffers = Buffers()
    buffers.put(path, "a", 1)
    buffers.put(path, "b")
    assertEquals(buffers.get(path), Some("b"))
    assertEquals(buffers.getWithVersion(path), Some(("b", None)))

    // a version given again is kept again
    buffers.put(path, "c", 3)
    assertEquals(buffers.getWithVersion(path), Some(("c", Some(3))))
  }

  test("removing a buffer drops its version too") {
    val buffers = Buffers()
    buffers.put(path, "a", 1)
    buffers.remove(path)
    assertEquals(buffers.get(path), None)
    assertEquals(buffers.getWithVersion(path), None)

    buffers.put(path, "b")
    assertEquals(buffers.getWithVersion(path), Some(("b", None)))
  }
}
