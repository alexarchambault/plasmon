package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.handlers.SelectionRange
import plasmon.index.Indexer
import plasmon.protocol.CommandClient

import scala.jdk.CollectionConverters.*

final case class LspSelectionRange(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspSelectionRangeOptions](client) {
  override def names = LspSelectionRange.names
  def run(options: LspSelectionRangeOptions, args: RemainingArgs): Unit = {

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    val handler = SelectionRange.handler(server, pools.cancelTokensEces)

    val params = new l.SelectionRangeParams(
      new l.TextDocumentIdentifier(uri),
      List(new l.Position(options.line, options.col)).asJava
    )

    val ranges = handler.call(params, requestLogger(options.quiet)).get()

    if (options.json)
      printJson(Option(ranges).getOrElse(Nil.asJava))
    else if (ranges != null)
      for {
        range <- ranges.asScala
        elem  <- Iterator.iterate(range)(_.getParent).takeWhile(_ != null)
      }
        printLine(LspRanges.range(elem.getRange))
  }
}

object LspSelectionRange extends ServerCommand[LspSelectionRangeOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspSelectionRangeOptions] =
    LspSelectionRange(server, indexer, client, pool)
  override def names = List(
    List("lsp", "selection-range"),
    List("lsp-selection-range")
  )
}
