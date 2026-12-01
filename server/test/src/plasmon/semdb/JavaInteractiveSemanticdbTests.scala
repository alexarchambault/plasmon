package plasmon.semdb

import plasmon.PlasmonEnrichments.*
import plasmon.index.BspData

import scala.meta.internal.jpc.JavaMetalsCompiler
import scala.meta.internal.mtags.MD5

class JavaInteractiveSemanticdbTests extends munit.FunSuite {

  test("compiles the text it's passed rather than the on-disk file") {
    val tmpDir = os.temp.dir(prefix = "plasmon-java-semdb-test").dealias
    try {
      val workspace  = tmpDir / "workspace"
      val workingDir = tmpDir / "working-dir"
      val source     = workspace / "src" / "Foo.java"
      os.write(source, "class Foo { int value; }\n", createFolders = true)

      val semdb = JavaInteractiveSemanticdb.create(
        () => JavaMetalsCompiler.COMPILER.getStandardFileManager(null, null, null),
        workspace,
        workingDir,
        new BspData(workspace, null),
        _ => ()
      )

      // unsaved editor content, with the definitions moved a few lines down, and a new field
      val unsaved = "\n\n\nclass Foo { int value; int other; }\n"
      val doc     = semdb.textDocument(source, unsaved)

      assertEquals(doc.text, unsaved)
      assertEquals(doc.md5, MD5.compute(unsaved))
      assertEquals(doc.uri, "src/Foo.java")

      val definitionLines = doc.occurrences
        .filter(_.role.isDefinition)
        .map(occ => occ.symbol -> occ.range.map(_.startLine))
        .toMap
      // these would be on line 0, or missing, had the on-disk file been compiled
      assertEquals(definitionLines.get("Foo#value."), Some(Some(3)))
      assertEquals(definitionLines.get("Foo#other."), Some(Some(3)))
    }
    finally os.remove.all(tmpDir)
  }
}
