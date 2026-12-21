package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.handlers.SemanticTokens
import plasmon.index.Indexer
import plasmon.protocol.CommandClient

import scala.jdk.CollectionConverters.*

final case class LspSemanticTokens(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspSemanticTokensOptions](client) {
  override def names = LspSemanticTokens.names
  def run(options: LspSemanticTokensOptions, args: RemainingArgs): Unit = {

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    val handler = SemanticTokens.handler(server, pools.cancelTokensEces)

    val params = new l.SemanticTokensParams(new l.TextDocumentIdentifier(uri))

    val tokens = handler.call(params, requestLogger(options.quiet)).get()

    if (options.json)
      printJson(tokens)
    else if (tokens != null) {
      val lines = server.editorState.buffers.get(path)
        .getOrElse(os.read(path))
        .linesIterator
        .toVector
      for (token <- LspSemanticTokens.decode(tokens, SemanticTokens.legend)) {
        val text = lines.lift(token.line).getOrElse("").slice(token.col, token.col + token.length)
        val modifiers =
          if (token.modifiers.isEmpty) "" else token.modifiers.mkString(" [", ",", "]")
        val range = new l.Range(
          new l.Position(token.line, token.col),
          new l.Position(token.line, token.col + token.length)
        )
        printLine(s"${LspRanges.range(range)} ${token.tokenType}$modifiers $text")
      }
    }
  }
}

object LspSemanticTokens extends ServerCommand[LspSemanticTokensOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspSemanticTokensOptions] =
    LspSemanticTokens(server, indexer, client, pool)
  override def names = List(
    List("lsp", "semantic-tokens"),
    List("lsp-semantic-tokens")
  )

  final case class Token(
    line: Int,
    col: Int,
    length: Int,
    tokenType: String,
    modifiers: Seq[String]
  )

  /** Semantic tokens with absolute positions and names, rather than LSP's relative integers. */
  def decode(tokens: l.SemanticTokens, legend: l.SemanticTokensLegend): Seq[Token] = {
    val types     = legend.getTokenTypes.asScala.toVector
    val modifiers = legend.getTokenModifiers.asScala.toVector
    tokens.getData.asScala.map(_.intValue).toVector.grouped(5).filter(_.length == 5)
      .foldLeft((0, 0, Vector.empty[Token])) {
        case (
              (line0, col0, acc),
              Vector(deltaLine: Int, deltaCol: Int, length: Int, tpe: Int, mods: Int)
            ) =>
          val line = line0 + deltaLine
          val col  = if (deltaLine == 0) col0 + deltaCol else deltaCol
          val token = Token(
            line,
            col,
            length,
            types.lift(tpe).getOrElse(tpe.toString),
            modifiers.indices.filter(idx => (mods & (1 << idx)) != 0).map(modifiers)
          )
          (line, col, acc :+ token)
        case (acc, _) => acc
      }
      ._3
  }
}
