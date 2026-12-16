package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.PlasmonEnrichments.*
import plasmon.handlers.TypeDefinition
import plasmon.index.Indexer
import plasmon.protocol.CommandClient

import scala.jdk.CollectionConverters.*

final case class LspTypeDefinition(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspTypeDefinitionOptions](client) {
  override def names = LspTypeDefinition.names
  def run(options: LspTypeDefinitionOptions, args: RemainingArgs): Unit = {

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    val handler = TypeDefinition.handler(server, pools.cancelTokensEces)

    val params = new l.TypeDefinitionParams(
      new l.TextDocumentIdentifier(uri),
      new l.Position(options.line, options.col)
    )

    val locations = handler.call(params, requestLogger(options.quiet)).get()

    if (options.json)
      printJson(Option(locations).getOrElse(Nil.asJava))
    else if (locations != null)
      for (location <- locations.asScala) {
        val path = Option(location.getUri)
          .filter(_.startsWith("file:"))
          .flatMap(_.maybeOsPathFromUri)
          .fold(location.getUri)(_.toString)
        printLine(s"$path:${LspRanges.range(location.getRange)}")
      }
  }
}

object LspTypeDefinition extends ServerCommand[LspTypeDefinitionOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspTypeDefinitionOptions] =
    LspTypeDefinition(server, indexer, client, pool)
  override def names = List(
    List("lsp", "type-definition"),
    List("lsp-type-definition")
  )
}
