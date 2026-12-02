package plasmon.ide

import plasmon.PlasmonEnrichments.*

import scala.meta.internal.mtags.MD5

class MutableMd5FingerprintsTests extends munit.FunSuite {

  private def withTmpDir[T](f: os.Path => T): T = {
    val dir = os.temp.dir(prefix = "plasmon-md5-fingerprints-")
    try f(dir)
    finally os.remove.all(dir)
  }

  test("look up older snapshots and prune the newer ones") {
    withTmpDir { dir =>
      val path = dir / "A.scala"
      os.write(path, "object A { val v = 3 }")
      val fingerprints = new MutableMd5Fingerprints
      fingerprints.add(path, "object A")
      fingerprints.add(path, "object A { val v = 2 }")
      fingerprints.add(path, "object A { val v = 3 }")

      val sought = MD5.compute("object A { val v = 2 }")
      assertEquals(
        fingerprints.lookupText(path.toAbsPath, sought),
        Some("object A { val v = 2 }")
      )
      assertEquals(
        fingerprints.getAllFingerprints.get(path).map(_.map(_.text)),
        Some(List("object A { val v = 2 }"))
      )
    }
  }

  test("bound the number of snapshots per file") {
    val path         = os.pwd / "A.scala"
    val fingerprints = new MutableMd5Fingerprints
    for (i <- 1 to MutableMd5Fingerprints.maxFingerprintsPerFile * 3)
      fingerprints.add(path, s"object A { val v = $i }")
    val kept = fingerprints.getAllFingerprints(path).map(_.text)
    assertEquals(kept.length, MutableMd5Fingerprints.maxFingerprintsPerFile)
    assertEquals(
      kept.last,
      s"object A { val v = ${MutableMd5Fingerprints.maxFingerprintsPerFile * 3} }"
    )
  }

  test("deleted files") {
    withTmpDir { dir =>
      val path         = dir / "A.scala"
      val fingerprints = new MutableMd5Fingerprints
      fingerprints.add(path, "object A")
      assertEquals(fingerprints.lookupText(path.toAbsPath, MD5.compute("object B")), None)
      assertEquals(
        fingerprints.loadLastValid(
          path.toAbsPath,
          MD5.compute("object A"),
          java.nio.charset.StandardCharsets.UTF_8
        ),
        Some("object A")
      )
    }
  }

  test("drop the snapshots of deleted files only") {
    withTmpDir { dir =>
      val kept         = dir / "A.scala"
      val deleted      = dir / "B.scala"
      val recreated    = dir / "C.scala"
      val fingerprints = new MutableMd5Fingerprints
      for (path <- Seq(kept, deleted, recreated)) {
        os.write(path, "object A")
        fingerprints.add(path, "object A")
      }

      os.remove(deleted)
      os.remove(recreated)
      os.write(recreated, "object C")
      fingerprints.removeIfDeleted(deleted)
      fingerprints.removeIfDeleted(recreated)
      assertEquals(fingerprints.getAllFingerprints.keySet, Set(kept, recreated))

      os.remove(kept)
      fingerprints.removeDeleted()
      assertEquals(fingerprints.getAllFingerprints.keySet, Set(recreated))
    }
  }
}
