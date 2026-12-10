package plasmon.handlers

import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.PlasmonEnrichments.*
import plasmon.ide.CancelTokens
import plasmon.jsonrpc.{Handlers, RequestHandler}

import scala.concurrent.{ExecutionContextExecutorService, Future}
import scala.jdk.CollectionConverters.*
import scala.meta.internal.pc.SemanticTokens as PcSemanticTokens

object SemanticTokens {

  /** The token types and modifiers the integers of semantic tokens refer to, by index.
    *
    * The ones of Metals, that the presentation compilers emit their nodes with.
    */
  lazy val legend: l.SemanticTokensLegend =
    new l.SemanticTokensLegend(
      PcSemanticTokens.TokenTypes.asJava,
      PcSemanticTokens.TokenModifiers.asJava
    )

  def handler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): RequestHandler[l.SemanticTokensParams, l.SemanticTokens] =
    RequestHandler.of[l.SemanticTokensParams, l.SemanticTokens](
      "textDocument/semanticTokens/full"
    ) { (params, logger) =>
      CancelTokens.future { token =>
        val path = params.getTextDocument.getUri.osPathFromUri
        // The tokens of a file are computed from its Scalameta tokens, which only make sense for
        // Scala sources: no semantic tokens elsewhere, so that clients keep their own highlighting
        if (path.isScalaFilename)
          server.presentationCompilers.semanticTokens(params, token).map { tokens =>
            // Like Metals: no tokens means none could be computed (the file failed to parse, say),
            // which is better left to the client than reported as a file without any token
            if (tokens.getData.isEmpty) {
              logger.log("No semantic tokens")
              null
            }
            else
              tokens
          }(using server.pools.dummyEc)
        else {
          logger.log(s"Not a Scala file: $path")
          Future.successful(null)
        }
      }(using cancelTokensEces)
    }

  def handlers(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): Handlers =
    Handlers(Nil, Seq(handler(server, cancelTokensEces)), Nil)
}
