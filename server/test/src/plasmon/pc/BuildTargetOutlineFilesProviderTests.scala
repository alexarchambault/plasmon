package plasmon.pc

class BuildTargetOutlineFilesProviderTests extends munit.FunSuite {

  test("scalaSourceFiles keeps only Scala files, skips directories and missing roots") {
    val tmpDir = os.temp.dir(prefix = "plasmon-outline-files-tests")
    try {
      val root = tmpDir / "src"
      os.write(root / "A.scala", "object A", createFolders = true)
      os.write(root / "foo" / "bar" / "B.scala", "object B", createFolders = true)
      os.write(root / "foo" / "C.java", "class C {}", createFolders = true)
      os.write(root / "foo" / "notes.txt", "notes", createFolders = true)
      os.makeDir.all(root / "empty" / "nested.scala")
      val singleFile = tmpDir / "other" / "D.scala"
      os.write(singleFile, "object D", createFolders = true)
      val singleJavaFile = tmpDir / "other" / "E.java"
      os.write(singleJavaFile, "class E {}", createFolders = true)
      val missing = tmpDir / "missing"

      val files = BuildTargetOutlineFilesProvider.scalaSourceFiles(
        Seq(root, singleFile, singleJavaFile, missing, root)
      )

      val expected = Seq(
        root / "A.scala",
        root / "foo" / "bar" / "B.scala",
        singleFile
      )
      assertEquals(files.sorted, expected.sorted)
    }
    finally os.remove.all(tmpDir)
  }
}
