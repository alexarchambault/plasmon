package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.jsonrpc.ResponseErrorException
import plasmon.Server
import plasmon.PlasmonEnrichments.*
import plasmon.handlers.Rename
import plasmon.index.Indexer
import plasmon.protocol.CommandClient

import java.util.concurrent.ExecutionException

import scala.jdk.CollectionConverters.*

final case class LspRename(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspRenameOptions](client) {
  override def names = LspRename.names
  def run(options: LspRenameOptions, args: RemainingArgs): Unit = {

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    val handler = Rename.handler(server, pools.cancelTokensEces)

    val params = new l.RenameParams(
      new l.TextDocumentIdentifier(uri),
      new l.Position(options.line, options.col),
      options.newName
    )

    val edit =
      try handler.call(params, requestLogger(options.quiet)).get()
      catch {
        // Why the symbol can't be renamed, for users rather than as a stack trace
        case e: ExecutionException if e.getCause.isInstanceOf[ResponseErrorException] =>
          printLine(
            e.getCause.asInstanceOf[ResponseErrorException].getResponseError.getMessage,
            toStderr = true
          )
          ServerCommandInstance.exit(1)
      }

    if (options.dryRun)
      for {
        (fileUri, edits) <- Option(edit.getChanges).toSeq.flatMap(_.asScala.toSeq).sortBy(_._1)
        textEdit         <- edits.asScala
      }
        printLine(
          s"${fileUri.osPathFromUri}:${LspRanges.range(textEdit.getRange)} ${textEdit.getNewText}",
          toStderr = options.json
        )
    else
      for (changed <- WorkspaceEdits.applyToDisk(edit))
        printLine(s"Edited $changed", toStderr = options.json)

    if (options.json)
      printJson(edit)
  }
}

object LspRename extends ServerCommand[LspRenameOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspRenameOptions] =
    LspRename(server, indexer, client, pool)
  override def names = List(
    List("lsp", "rename"),
    List("lsp-rename")
  )
}
