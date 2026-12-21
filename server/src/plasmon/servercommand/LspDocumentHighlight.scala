package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.handlers.DocumentHighlight
import plasmon.index.Indexer
import plasmon.protocol.CommandClient

import java.util.Locale

import scala.jdk.CollectionConverters.*

final case class LspDocumentHighlight(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspDocumentHighlightOptions](client) {
  override def names = LspDocumentHighlight.names
  def run(options: LspDocumentHighlightOptions, args: RemainingArgs): Unit = {

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    val handler = DocumentHighlight.handler(server, pools.cancelTokensEces)

    val params = new l.DocumentHighlightParams(
      new l.TextDocumentIdentifier(uri),
      new l.Position(options.line, options.col)
    )

    val highlights = handler.call(params, requestLogger(options.quiet)).get()

    if (options.json)
      printJson(Option(highlights).getOrElse(Nil.asJava))
    else if (highlights != null)
      for (highlight <- highlights.asScala) {
        val kind = Option(highlight.getKind).getOrElse(l.DocumentHighlightKind.Text)
        printLine(
          s"${LspRanges.range(highlight.getRange)} ${kind.toString.toLowerCase(Locale.ROOT)}"
        )
      }
  }
}

object LspDocumentHighlight extends ServerCommand[LspDocumentHighlightOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspDocumentHighlightOptions] =
    LspDocumentHighlight(server, indexer, client, pool)
  override def names = List(
    List("lsp", "document-highlight"),
    List("lsp-document-highlight")
  )
}
