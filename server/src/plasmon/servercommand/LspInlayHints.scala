package plasmon.servercommand

import caseapp.core.RemainingArgs
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.handlers.InlayHints
import plasmon.index.Indexer
import plasmon.pc.InlayHintsOptions
import plasmon.protocol.CommandClient

import java.util.Locale

import scala.jdk.CollectionConverters.*

final case class LspInlayHints(
  server: Server,
  indexer: Indexer,
  client: CommandClient,
  pools: plasmon.command.ServerCommandThreadPools
) extends ServerCommandInstance[LspInlayHintsOptions](client) {
  override def names = LspInlayHints.names
  def run(options: LspInlayHintsOptions, args: RemainingArgs): Unit = {

    val optionsOverride = options.kinds.map { kinds =>
      InlayHintsOptions.parse(kinds) match {
        case Left(err)    => ServerCommandInstance.usageError(err)
        case Right(value) => value
      }
    }

    val (path, uri) = FileArg.single(args.all, options.uri, server.workingDir)

    ensureFileContent(server, path)

    if (options.auto)
      AutoLoad(server, indexer, pools, path, printLine(_, toStderr = true), options.quiet)

    val handler = InlayHints.handler(server, pools.cancelTokensEces, optionsOverride)

    // the whole file
    val content = server.editorState.buffers.get(path).getOrElse(os.read(path))
    val lines   = content.linesWithSeparators.toVector
    val end     = new l.Position(lines.length, 0)
    val params = new l.InlayHintParams(
      new l.TextDocumentIdentifier(uri),
      new l.Range(new l.Position(0, 0), end)
    )

    val hints = handler.call(params, requestLogger(options.quiet)).get()

    if (options.json)
      printJson(Option(hints).getOrElse(Nil.asJava))
    else if (hints != null)
      for (hint <- hints.asScala) {
        val kind = Option(hint.getKind).fold("")(_.toString.toLowerCase(Locale.ROOT) + " ")
        printLine(s"${LspRanges.position(hint.getPosition)} $kind${LspInlayHints.label(hint)}")
      }
  }
}

object LspInlayHints extends ServerCommand[LspInlayHintsOptions] {
  def instance(
    server: Server,
    indexer: Indexer,
    client: CommandClient,
    lspServer: plasmon.jsonrpc.JsonrpcServer,
    pool: plasmon.command.ServerCommandThreadPools
  ): ServerCommandInstance[LspInlayHintsOptions] =
    LspInlayHints(server, indexer, client, pool)
  override def names = List(
    List("lsp", "inlay-hints"),
    List("lsp-inlay-hints")
  )

  def label(hint: l.InlayHint): String =
    if (hint.getLabel.isLeft) hint.getLabel.getLeft
    else hint.getLabel.getRight.asScala.map(_.getValue).mkString
}
