package plasmon.servercommand

import caseapp.{HelpMessage, Name}
import caseapp.core.help.Help
import caseapp.core.parser.Parser
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker

// format: off
@HelpMessage("List the semantic tokens of a source file\n\nPrints tokens as line:col:end-line:end-col, followed by their type, their modifiers if any, and their text, with 1-based lines and columns. --json prints the LSP response, whose integers refer to the token types and modifiers of the legend the server advertises.")
final case class LspSemanticTokensOptions(
  @HelpMessage("URI of the file to look at, instead of passing it as an argument")
    uri: Option[String] = None,
  @HelpMessage("Load whatever the file needs before answering: start a server if none is running, then load a build tool and a module for the file if it has none")
    auto: Boolean = false,
  @HelpMessage("Don't print what is being loaded, nor the output of a build tool being started, nor the logs of the request (printed on stderr otherwise)")
  @Name("q")
    quiet: Boolean = false,
  @HelpMessage("Print the raw LSP response as JSON")
    json: Boolean = false
) extends HasAutoOption
// format: on

object LspSemanticTokensOptions {
  implicit lazy val parser: Parser[LspSemanticTokensOptions]        = Parser.derive
  implicit lazy val help: Help[LspSemanticTokensOptions]            = Help.derive
  implicit lazy val codec: JsonValueCodec[LspSemanticTokensOptions] = JsonCodecMaker.make
}
