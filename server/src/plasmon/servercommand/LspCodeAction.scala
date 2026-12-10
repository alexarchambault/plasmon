package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.PlasmonEnrichments.*
import plasmon.handlers.CodeActions
import plasmon.index.Indexer
import plasmon.protocol.CommandClient

import scala.concurrent.Await
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*
import scala.meta.internal.metals.EmptyCancelToken

final case class LspCodeAction(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspCodeActionOptions](client) {
  override def names = LspCodeAction.names
  def run(options: LspCodeActionOptions, args: RemainingArgs): Unit = {

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    // No editor here to pass the errors of the file along: have the presentation compiler type
    // check it, for the server to know them (it reports them to the build client as it goes)
    for {
      targetId <- server.bspData.inverseSources(path)
      if !path.isDependencySource(server.workingDir)
      future <- server.presentationCompilers.compile(
        new l.TextDocumentIdentifier(uri),
        targetId,
        EmptyCancelToken
      )
    }
      Await.result(future, Duration.Inf)

    val handler = CodeActions.handler(server, pools.cancelTokensEces)

    val start = new l.Position(options.line, options.col)
    val end = new l.Position(
      options.endLine.getOrElse(options.line),
      options.endCol.getOrElse(options.col)
    )
    // No diagnostics here: the server adds those it knows of
    val context = new l.CodeActionContext(Nil.asJava)
    if (options.only.nonEmpty)
      context.setOnly(options.only.asJava)
    val params = new l.CodeActionParams(
      new l.TextDocumentIdentifier(uri),
      new l.Range(start, end),
      context
    )

    val actions = Option(handler.call(params, requestLogger(options.quiet)).get())
      .map(_.asScala.toSeq)
      .getOrElse(Nil)

    for (title <- options.apply)
      actions.find(_.getTitle == title) match {
        case None =>
          printLine(s"No code action titled '$title' here", toStderr = true)
          ServerCommandInstance.exit(1)
        case Some(action) if action.getEdit == null =>
          printLine(s"Code action '$title' has no edit to apply", toStderr = true)
          ServerCommandInstance.exit(1)
        case Some(action) =>
          for (changed <- WorkspaceEdits.applyToDisk(action.getEdit))
            printLine(s"Edited $changed", toStderr = options.json)
      }

    if (options.json)
      printJson(actions.asJava)
    else if (options.apply.isEmpty)
      for (action <- actions)
        printLine(s"${Option(action.getKind).getOrElse("-")} ${action.getTitle}")
  }
}

object LspCodeAction extends ServerCommand[LspCodeActionOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspCodeActionOptions] =
    LspCodeAction(server, indexer, client, pool)
  override def names = List(
    List("lsp", "code-action"),
    List("lsp-code-action")
  )
}
