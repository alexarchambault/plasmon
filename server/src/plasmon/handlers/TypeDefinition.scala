package plasmon.handlers

import org.eclipse.lsp4j as l
import plasmon.Server
import plasmon.ide.CancelTokens
import plasmon.jsonrpc.{Handlers, RequestHandler}

import java.util.List as JList

import scala.concurrent.ExecutionContextExecutorService
import scala.jdk.CollectionConverters.*

object TypeDefinition {

  /** Where the type of the symbol at a position is defined.
    *
    * Unlike [[Definition]], there is no semanticdb fallback here: the type of an expression is only
    * known to the compiler. Locations go through the same mapping as definitions do in
    * `PresentationCompilers` (class files to sources JARs, generated sources to the user's ones).
    */
  def handler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): RequestHandler[l.TypeDefinitionParams, JList[l.Location]] =
    RequestHandler.of[l.TypeDefinitionParams, JList[l.Location]]("textDocument/typeDefinition") {
      (params, logger) =>
        CancelTokens.future { token =>
          server.presentationCompilers.typeDefinition(params, token).map { locations =>
            if (locations.isEmpty)
              logger.log("No type definition found via presentation compiler")
            else
              for (loc <- locations)
                logger.log(s"Found $loc")
            // like for definitions, the same location can come back several times (a class and
            // its companion)
            locations.distinct.asJava
          }(using server.pools.dummyEc)
        }(using cancelTokensEces)
    }

  def handlers(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): Handlers =
    Handlers(Nil, Seq(handler(server, cancelTokensEces)), Nil)
}
