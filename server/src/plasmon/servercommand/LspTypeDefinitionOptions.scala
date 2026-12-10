package plasmon.servercommand

import caseapp.{HelpMessage, Name}
import caseapp.core.help.Help
import caseapp.core.parser.Parser
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker

// format: off
@HelpMessage("Go to the definition of the type of the symbol or expression at a position in a source file\n\nPrints definitions as path:line:col:end-line:end-col, with 1-based lines and columns (unlike --line and --col, zero-based like LSP positions). --json prints them as LSP locations, zero-based.")
final case class LspTypeDefinitionOptions(
  @HelpMessage("URI of the file to look at, instead of passing it as an argument")
    uri: Option[String] = None,
  @HelpMessage("Line to look at, zero-based")
    line: Int,
  @HelpMessage("Column to look at, zero-based")
    col: Int,
  @HelpMessage("Load whatever the file needs before answering: start a server if none is running, then load a build tool and a module for the file if it has none")
    auto: Boolean = false,
  @HelpMessage("Don't print what is being loaded, nor the output of a build tool being started, nor the logs of the request (printed on stderr otherwise)")
  @Name("q")
    quiet: Boolean = false,
  @HelpMessage("Print the raw LSP response as JSON")
    json: Boolean = false
) extends HasAutoOption
// format: on

object LspTypeDefinitionOptions {
  implicit lazy val parser: Parser[LspTypeDefinitionOptions]        = Parser.derive
  implicit lazy val help: Help[LspTypeDefinitionOptions]            = Help.derive
  implicit lazy val codec: JsonValueCodec[LspTypeDefinitionOptions] = JsonCodecMaker.make
}
