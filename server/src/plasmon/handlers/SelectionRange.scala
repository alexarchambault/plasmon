package plasmon.handlers

import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.ide.CancelTokens
import plasmon.jsonrpc.{Handlers, RequestHandler}

import java.util.List as JList

import scala.concurrent.ExecutionContextExecutorService

object SelectionRange {

  def handler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): RequestHandler[l.SelectionRangeParams, JList[l.SelectionRange]] =
    RequestHandler.of[l.SelectionRangeParams, JList[l.SelectionRange]](
      "textDocument/selectionRange"
    ) { (params, _) =>
      CancelTokens.future { token =>
        server.presentationCompilers.selectionRange(params, token)
      }(using cancelTokensEces)
    }

  def handlers(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): Handlers =
    Handlers(Nil, Seq(handler(server, cancelTokensEces)), Nil)
}
