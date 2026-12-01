package plasmon.bsp

import com.google.gson.{JsonArray, JsonObject, JsonPrimitive}

class BspDataPortabilityTests extends munit.FunSuite {

  private def withJdk[T](version: String)(f: os.Path => T): T = {
    val tmpDir = os.temp.dir(prefix = "plasmon-bsp-data-portability-tests")
    try {
      val javaHome = tmpDir / "jdk"
      os.write(javaHome / "release", s"""JAVA_VERSION="$version"""" + "\n", createFolders = true)
      os.write(javaHome / "lib/src.zip", Array.emptyByteArray, createFolders = true)
      os.makeDir.all(javaHome / "jmods")
      os.makeDir.all(javaHome / "bin")
      f(javaHome)
    }
    finally os.remove.all(tmpDir)
  }

  private def replaceString(value: String): String =
    BspDataPortability.replaceJavaHomes(new JsonPrimitive(value)).getAsString

  test("JDK home as path or file: URI") {
    withJdk("17.0.7") { javaHome =>
      assertEquals(replaceString(javaHome.toString), "$JAVA_HOME_URI:17$")
      assertEquals(replaceString(javaHome.toString + "/"), "$JAVA_HOME_URI:17$")
      assertEquals(replaceString(javaHome.toNIO.toUri.toASCIIString), "$JAVA_HOME_URI:17$")
    }
  }

  test("JDK sub-paths are left as-is") {
    withJdk("21.0.2") { javaHome =>
      val subPaths = Seq(
        javaHome / "bin",
        javaHome / "jmods",
        javaHome / "lib",
        javaHome / "lib/src.zip",
        javaHome / "release"
      )
      for (p <- subPaths) {
        assertEquals(replaceString(p.toString), p.toString)
        val uri = p.toNIO.toUri.toASCIIString
        assertEquals(replaceString(uri), uri)
      }
    }
  }

  test("jre directory of a JDK 8") {
    withJdk("1.8.0_392") { javaHome =>
      os.makeDir.all(javaHome / "jre/lib")
      assertEquals(replaceString((javaHome / "jre").toString), "$JAVA_HOME_URI:8$")
      assertEquals(replaceString((javaHome / "jre/lib").toString), (javaHome / "jre/lib").toString)
    }
  }

  test("root and relative strings") {
    val values =
      Seq("/", "file:///", "file:/", "/..", "", ".", "..", "release", "jdk", "17", "-Xmx1g")
    for (value <- values)
      assertEquals(replaceString(value), value)
  }

  test("relative strings aren't resolved against the working directory") {
    withJdk("17.0.7") { javaHome =>
      val parent = javaHome / os.up
      val obj    = new JsonObject
      obj.addProperty("javaHome", "jdk")
      val arr = new JsonArray
      arr.add("jdk")
      obj.add("other", arr)
      val res = os.dynamicPwd.withValue(parent) {
        BspDataPortability.replaceJavaHomes(obj)
      }
      assertEquals(res, obj)
    }
  }

  test("javaHome field") {
    withJdk("11.0.22") { javaHome =>
      val obj = new JsonObject
      obj.addProperty("javaHome", javaHome.toNIO.toUri.toASCIIString)
      obj.addProperty("javaVersion", "17.0.7")
      obj.addProperty("src", (javaHome / "lib/src.zip").toString)
      val res = BspDataPortability.replaceJavaHomes(obj).getAsJsonObject
      assertEquals(res.get("javaHome").getAsString, "$JAVA_HOME_URI:11$")
      assertEquals(res.get("javaVersion").getAsString, "$JAVA_VERSION:17$")
      assertEquals(res.get("src").getAsString, (javaHome / "lib/src.zip").toString)
    }
  }

  test("majorFromJdkFiles doesn't look above the root") {
    assertEquals(BspDataPortability.majorFromJdkFiles(os.root), None)
  }
}
