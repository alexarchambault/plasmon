package plasmon.index

class ToplevelSymbolsCacheTests extends munit.FunSuite {

  private def withCache[T](f: (os.Path, ToplevelSymbolsCache) => T): T = {
    val tmpDir = os.temp.dir(prefix = "plasmon-toplevel-symbols-cache-tests")
    try {
      val coursierCache = tmpDir / "coursier"
      val cache = new ToplevelSymbolsCache(
        tmpDir / "toplevel",
        coursierCache,
        tmpDir / "coursier-archives"
      )
      f(coursierCache / "https" / "repo.example.com" / "lib.jar", cache)
    }
    finally os.remove.all(tmpDir)
  }

  private def symbols(n: Int): Map[String, Seq[os.SubPath]] =
    Map(s"foo/Bar$n#" -> Seq(os.sub / "foo" / s"Bar$n.scala"))

  private def cacheDirContent(file: os.Path): Seq[String] = {
    val dir = file / os.up / os.up / os.up / os.up / "toplevel" / "v1" /
      "https" / "repo.example.com"
    os.list(dir).map(_.last).sorted
  }

  test("read from cache when the file is unchanged") {
    withCache { (file, cache) =>
      os.write(file, "a", createFolders = true)
      var computations = 0
      def compute()    = { computations += 1; symbols(1) }
      assertEquals(cache.get(file, () => compute()), Some(symbols(1)))
      assertEquals(cache.get(file, () => compute()), Some(symbols(1)))
      assertEquals(computations, 1)
      assertEquals(cacheDirContent(file), Seq("lib.jar.symbols"))
    }
  }

  test("recompute and overwrite the cache when the file mtime changes") {
    withCache { (file, cache) =>
      os.write(file, "a", createFolders = true)
      os.mtime.set(file, 1000000000000L)
      assertEquals(cache.get(file, () => symbols(1)), Some(symbols(1)))

      os.mtime.set(file, 1000000005000L)
      var computations = 0
      def compute()    = { computations += 1; symbols(2) }
      assertEquals(cache.get(file, () => compute()), Some(symbols(2)))
      assertEquals(computations, 1)
      // no temporary files left behind
      assertEquals(cacheDirContent(file), Seq("lib.jar.symbols"))
      // the new value was persisted
      assertEquals(cache.get(file, () => fail("should not recompute")), Some(symbols(2)))
    }
  }

  test("recover from a corrupted cache file") {
    withCache { (file, cache) =>
      os.write(file, "a", createFolders = true)
      assertEquals(cache.get(file, () => symbols(1)), Some(symbols(1)))
      val cacheFile =
        file / os.up / os.up / os.up / os.up / "toplevel" / "v1" / "https" /
          "repo.example.com" / "lib.jar.symbols"
      os.write.over(cacheFile, "not lz4")
      assertEquals(cache.get(file, () => symbols(2)), Some(symbols(2)))
      assertEquals(cache.get(file, () => fail("should not recompute")), Some(symbols(2)))
      assertEquals(cacheDirContent(file), Seq("lib.jar.symbols"))
    }
  }
}
