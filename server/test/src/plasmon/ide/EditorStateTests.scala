package plasmon.ide

class EditorStateTests extends munit.FunSuite {

  private def editorState(): EditorState =
    new EditorState(
      Buffers(),
      None,
      new MutableMd5Fingerprints,
      null // not used by updateFocusedDocument
    )

  test("focus a document that is on disk") {
    val state = editorState()
    val path  = os.root / "project" / "Foo.scala"
    state.updateFocusedDocument(path, Some("object Foo"), "object Foo {}")
    assertEquals(state.focusedDocument, Some(path))
    assertEquals(state.buffers.get(path), Some("object Foo {}"))
    assertEquals(
      state.fingerprints.getAllFingerprints.get(path).map(_.map(_.text)),
      Some(List("object Foo"))
    )
  }

  test("focus a document that is not on disk yet") {
    val state = editorState()
    val path  = os.root / "project" / "New.scala"
    state.updateFocusedDocument(path, None, "object New")
    assertEquals(state.focusedDocument, Some(path))
    assertEquals(state.buffers.get(path), Some("object New"))
    assertEquals(state.fingerprints.getAllFingerprints.get(path), None)
  }
}
