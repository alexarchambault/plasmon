package plasmon.servercommand

import caseapp.{HelpMessage, Name}
import caseapp.core.help.Help
import caseapp.core.parser.Parser
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker

// format: off
@HelpMessage("Rename the symbol at a position in a source file, and in the other sources of the workspace if it isn't local\n\nEdits the files on disk, and prints the ones that changed. --json prints the LSP workspace edit (on stdout, the files that changed going to stderr).")
final case class LspRenameOptions(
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
    json: Boolean = false,
  @HelpMessage("New name of the symbol")
  @Name("to")
    newName: String,
  @HelpMessage("Print what would be changed, without editing anything")
    dryRun: Boolean = false
) extends HasAutoOption
// format: on

object LspRenameOptions {
  implicit lazy val parser: Parser[LspRenameOptions]        = Parser.derive
  implicit lazy val help: Help[LspRenameOptions]            = Help.derive
  implicit lazy val codec: JsonValueCodec[LspRenameOptions] = JsonCodecMaker.make
}
