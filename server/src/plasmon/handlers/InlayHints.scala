package plasmon.handlers

import com.google.gson.JsonObject
import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.ide.CancelTokens
import plasmon.jsonrpc.{Handlers, NotificationHandler, RequestHandler}
import plasmon.pc.InlayHintsOptions

import java.util.List as JList
import java.util.concurrent.CompletableFuture

import scala.concurrent.ExecutionContextExecutorService
import scala.jdk.CollectionConverters.*

object InlayHints {

  /** @param optionsOverride
    *   kinds of hints to ask for, rather than those of the server
    */
  def handler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService,
    optionsOverride: Option[InlayHintsOptions] = None
  ): RequestHandler[l.InlayHintParams, JList[l.InlayHint]] =
    RequestHandler.of[l.InlayHintParams, JList[l.InlayHint]]("textDocument/inlayHint") {
      (params, logger) =>
        val options = optionsOverride.getOrElse(server.inlayHintsOptions)
        if (options.enabled.isEmpty) {
          // Nothing to ask the presentation compiler for
          logger.log("No inlay hint kind enabled")
          CompletableFuture.completedFuture(Nil.asJava)
        }
        else
          CancelTokens.future { token =>
            server.presentationCompilers.inlayHints(params, token, options)
          }(using cancelTokensEces)
    }

  /** The `inlayHints` settings in `json`, either at its root, or under `plasmon`
    *
    * Initialization options have them at the root, while VS Code sends settings under the name of
    * their section, `plasmon`.
    */
  def settings(json: Object): Option[InlayHintsOptions] = {
    def inlayHintsIn(obj: JsonObject): Option[JsonObject] =
      Option(obj.get("inlayHints")).filter(_.isJsonObject).map(_.getAsJsonObject)
    json match {
      case obj: JsonObject =>
        val plasmonObj =
          Option(obj.get("plasmon")).filter(_.isJsonObject).map(_.getAsJsonObject)
        inlayHintsIn(obj)
          .orElse(plasmonObj.flatMap(inlayHintsIn))
          .map(InlayHintsOptions.fromJson)
      case _ => None
    }
  }

  /** Applies the inlay hints settings of the client, and has it ask for hints again if they changed
    */
  def configurationHandler(server: Server): NotificationHandler[l.DidChangeConfigurationParams] =
    NotificationHandler.of[l.DidChangeConfigurationParams]("workspace/didChangeConfiguration") {
      (params, logger) =>
        for (options <- settings(params.getSettings)) {
          val former  = server.inlayHintsOptions
          val updated = former ++ options
          if (updated != former) {
            server.inlayHintsOptions = updated
            logger.log(
              "Inlay hints: " +
                (if (updated.enabled.isEmpty) "none"
                 else updated.enabled.map(_.id).mkString(", "))
            )
            server.languageClient.refreshInlayHints()
          }
        }
    }

  def handlers(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): Handlers =
    Handlers(
      Seq(configurationHandler(server)),
      Seq(handler(server, cancelTokensEces)),
      Nil
    )
}
