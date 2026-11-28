package plasmon.ide

import org.eclipse.jdt.core.{JavaCore, ToolFactory}
import org.eclipse.jdt.core.compiler.ITerminalSymbols
import org.eclipse.jdt.core.formatter.{CodeFormatter, DefaultCodeFormatterConstants}
import org.eclipse.jdt.internal.formatter.DefaultCodeFormatterOptions
import org.eclipse.jface.text.Document

import scala.jdk.CollectionConverters.*
import scala.meta.inputs.Input

/** The Eclipse JDT calls the server makes (Java tokens for [[TokenEditDistance]], and the code
  * formatter of `JavaFormattingProvider`), to catch JDT updates changing them
  */
class JdtTests extends munit.FunSuite {

  private val tq = "\"\"\""

  private val source =
    s"""package a;
       |
       |public record Point(int x, int y) {
       |  /** Doc */
       |  String show() { return switch (x) { case 0 -> "origin"; default -> STR; }; }
       |  static final String STR = $tq
       |    text block
       |    $tq;
       |}
       |""".stripMargin

  test("tokenize") {
    val tokens = JavaTokens.tokenize(Input.VirtualFile("Point.java", source)).get
    assertEquals(tokens.map(_.text).mkString, source)
    val nonBlank = tokens.filter(_.text.exists(!_.isWhitespace))
    assertEquals(
      nonBlank.take(9).map(_.text).toSeq,
      Seq("package", "a", ";", "public", "record", "Point", "(", "int", "x")
    )
    assertEquals(nonBlank.head.id, ITerminalSymbols.TokenNamepackage)
    assert(nonBlank.exists(_.text == "/** Doc */"))
    assert(nonBlank.exists(_.text == "->"))
    assert(nonBlank.exists(t => t.text.startsWith(tq) && t.text.contains("text block")))
    assert(tokens.exists(_.isLF))
  }

  test("format") {
    val options = DefaultCodeFormatterOptions.getEclipseDefaultSettings.getMap.asScala.toMap ++
      Seq(
        JavaCore.COMPILER_SOURCE                         -> "17",
        JavaCore.COMPILER_CODEGEN_TARGET_PLATFORM        -> "17",
        JavaCore.COMPILER_COMPLIANCE                     -> "17",
        DefaultCodeFormatterConstants.FORMATTER_TAB_SIZE -> "2",
        DefaultCodeFormatterConstants.FORMATTER_TAB_CHAR -> JavaCore.SPACE
      )
    val formatter = ToolFactory.createCodeFormatter(options.asJava)
    val edit = formatter.format(
      CodeFormatter.F_INCLUDE_COMMENTS | CodeFormatter.K_COMPILATION_UNIT,
      source,
      0,
      source.length,
      0,
      null
    )
    assert(edit != null, "Formatter couldn't format the source")
    val doc = new Document(source)
    edit.apply(doc)
    val expected =
      s"""package a;
         |
         |public record Point(int x, int y) {
         |  /** Doc */
         |  String show() {
         |    return switch (x) {
         |    case 0 -> "origin";
         |    default -> STR;
         |    };
         |  }
         |
         |  static final String STR = $tq
         |      text block
         |      $tq;
         |}
         |""".stripMargin
    assertEquals(doc.get, expected)
  }
}
