package plasmon.servercommand

import org.eclipse.lsp4j as l

/** Ranges and positions printed for humans by the `lsp …` commands.
  *
  * 1-based, the way compilers print positions, and editors and terminals read `path:line:col` -
  * unlike LSP positions (`--line` / `--col`, and the `--json` output), which are zero-based.
  */
object LspRanges {

  def position(pos: l.Position): String =
    s"${pos.getLine + 1}:${pos.getCharacter + 1}"

  /** `line:col`, or `line:col:end-line:end-col` for a non-empty range. */
  def range(range: l.Range): String =
    if (range.getStart == range.getEnd) position(range.getStart)
    else s"${position(range.getStart)}:${position(range.getEnd)}"
}
