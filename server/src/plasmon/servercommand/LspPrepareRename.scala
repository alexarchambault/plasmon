package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.handlers.Rename
import plasmon.index.Indexer
import plasmon.protocol.CommandClient

final case class LspPrepareRename(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspPrepareRenameOptions](client) {
  override def names = LspPrepareRename.names
  def run(options: LspPrepareRenameOptions, args: RemainingArgs): Unit = {

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    val handler = Rename.prepareHandler(server, pools.cancelTokensEces)

    val params = new l.PrepareRenameParams(
      new l.TextDocumentIdentifier(uri),
      new l.Position(options.line, options.col)
    )

    val range = handler.call(params, requestLogger(options.quiet)).get()

    if (options.json)
      printJson(range)
    else if (range == null) {
      printLine("Nothing to rename here", toStderr = true)
      ServerCommandInstance.exit(1)
    }
    else
      printLine(LspRanges.range(range))
  }
}

object LspPrepareRename extends ServerCommand[LspPrepareRenameOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspPrepareRenameOptions] =
    LspPrepareRename(server, indexer, client, pool)
  override def names = List(
    List("lsp", "prepare-rename"),
    List("lsp-prepare-rename")
  )
}
