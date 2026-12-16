package plasmon.servercommand

import caseapp.{HelpMessage, Name, ValueDescription}
import caseapp.core.help.Help
import caseapp.core.parser.Parser
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker

// format: off
@HelpMessage("List the inlay hints of a source file\n\nPrints hints as line:col, with 1-based lines and columns, followed by their kind and their label. --json prints them as LSP inlay hints, zero-based.")
final case class LspInlayHintsOptions(
  @HelpMessage("URI of the file to look at, instead of passing it as an argument")
    uri: Option[String] = None,
  @HelpMessage("Load whatever the file needs before answering: start a server if none is running, then load a build tool and a module for the file if it has none")
    auto: Boolean = false,
  @HelpMessage("Don't print what is being loaded, nor the output of a build tool being started, nor the logs of the request (printed on stderr otherwise)")
  @Name("q")
    quiet: Boolean = false,
  @HelpMessage("Print the raw LSP response as JSON")
    json: Boolean = false,
  @HelpMessage("Kinds of hints to list, comma-separated, rather than those the server was told to show: all, or some of inferred-types, implicit-conversions, implicit-arguments, type-parameters, by-name-parameters, named-parameters, hints-in-pattern-match, closing-labels, hints-x-ray-mode")
  @ValueDescription("inferred-types,implicit-arguments,…")
    kinds: Option[String] = None
) extends HasAutoOption
// format: on

object LspInlayHintsOptions {
  implicit lazy val parser: Parser[LspInlayHintsOptions]        = Parser.derive
  implicit lazy val help: Help[LspInlayHintsOptions]            = Help.derive
  implicit lazy val codec: JsonValueCodec[LspInlayHintsOptions] = JsonCodecMaker.make
}
