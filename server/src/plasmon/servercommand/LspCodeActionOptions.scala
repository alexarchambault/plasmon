package plasmon.servercommand

import caseapp.{HelpMessage, Name}
import caseapp.core.help.Help
import caseapp.core.parser.Parser
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker

// format: off
@HelpMessage("List the code actions of a range of a source file, and optionally apply one\n\nPrints actions as their kind followed by their title. --json prints them as LSP code actions.")
final case class LspCodeActionOptions(
  @HelpMessage("URI of the file to look at, instead of passing it as an argument")
    uri: Option[String] = None,
  @HelpMessage("Line to look at, zero-based")
    line: Int,
  @HelpMessage("Column to look at, zero-based")
    col: Int,
  @HelpMessage("Line of the end of the range to look at, zero-based (--line by default)")
    endLine: Option[Int] = None,
  @HelpMessage("Column of the end of the range to look at, zero-based (--col by default)")
    endCol: Option[Int] = None,
  @HelpMessage("Kinds of actions to list, like quickfix or source.organizeImports (all by default)")
    only: List[String] = Nil,
  @HelpMessage("Apply the edit of the action with this title to the files on disk")
    apply: Option[String] = None,
  @HelpMessage("Load whatever the file needs before answering: start a server if none is running, then load a build tool and a module for the file if it has none")
    auto: Boolean = false,
  @HelpMessage("Don't print what is being loaded, nor the output of a build tool being started, nor the logs of the request (printed on stderr otherwise)")
  @Name("q")
    quiet: Boolean = false,
  @HelpMessage("Print the raw LSP response as JSON")
    json: Boolean = false
) extends HasAutoOption
// format: on

object LspCodeActionOptions {
  implicit lazy val parser: Parser[LspCodeActionOptions]        = Parser.derive
  implicit lazy val help: Help[LspCodeActionOptions]            = Help.derive
  implicit lazy val codec: JsonValueCodec[LspCodeActionOptions] = JsonCodecMaker.make
}
