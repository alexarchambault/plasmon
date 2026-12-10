package plasmon.handlers

import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.ide.CancelTokens
import plasmon.jsonrpc.{Handlers, RequestHandler}

import java.util.List as JList

import scala.concurrent.ExecutionContextExecutorService

object DocumentHighlight {

  def handler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): RequestHandler[l.DocumentHighlightParams, JList[l.DocumentHighlight]] =
    RequestHandler.of[l.DocumentHighlightParams, JList[l.DocumentHighlight]](
      "textDocument/documentHighlight"
    ) { (params, _) =>
      CancelTokens.future { token =>
        server.presentationCompilers.documentHighlight(params, token)
      }(using cancelTokensEces)
    }

  def handlers(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): Handlers =
    Handlers(Nil, Seq(handler(server, cancelTokensEces)), Nil)
}
