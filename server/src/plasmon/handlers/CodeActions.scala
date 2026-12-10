package plasmon.handlers

import org.eclipse.lsp4j as l
import plasmon.{Logger, Server}
import plasmon.PlasmonEnrichments.*
import plasmon.ide.CancelTokens
import plasmon.jsonrpc.{Handlers, RequestHandler}

import java.util.List as JList

import scala.concurrent.{ExecutionContext, ExecutionContextExecutorService, Future}
import scala.jdk.CollectionConverters.*
import scala.meta.pc.CancelToken

/** Code actions, adapted from those of Metals (`scala.meta.internal.metals.codeactions`)
  *
  * For now, only quick fixes of compiler errors, that the presentation compilers compute:
  *   - importing a symbol that isn't found (`ImportMissingSymbol` in Metals),
  *   - implementing the abstract members of a class (`ImplementAbstractMembers` in Metals).
  *
  * The errors these fix are those of the request, plus those the server knows of for the file (from
  * the build server or the presentation compiler), so that a client that doesn't send them along
  * (like `plasmon lsp code-action`) gets the same actions.
  */
object CodeActions {

  /** The message of a diagnostic, as text */
  private def message(diag: l.Diagnostic): String =
    Option(diag.getMessage).fold("") { msg =>
      if (msg.isLeft) msg.getLeft else msg.getRight.getValue
    }

  // Messages, from the Metals ScalacDiagnostic

  private object SymbolNotFound {
    private val regex = """(n|N)ot found: (value|type|object)?\s?(\w+)(\s|\S)*""".r
    def unapply(diag: l.Diagnostic): Option[String] =
      message(diag).trim match {
        case regex(_, _, name, _) => Some(name)
        case _                    => None
      }
  }

  private object NotAMember {
    private val regex = """(?s)value (.+) is not a member of.*""".r
    def unapply(diag: l.Diagnostic): Option[String] =
      message(diag).trim match {
        case regex(name) => Some(name)
        case _           => None
      }
  }

  private object MissingImplementation {
    private val regexes = Seq(
      """(?s).*needs to be abstract.*""".r,
      """(?s).*object creation impossible.*""".r,
      """Declaration of given instance given_.+ not allowed here.*""".r
    )
    def unapply(diag: l.Diagnostic): Boolean = {
      val msg = message(diag).trim
      regexes.exists(_.matches(msg))
    }
  }

  private def before(a: l.Position, b: l.Position): Boolean =
    a.getLine < b.getLine || (a.getLine == b.getLine && a.getCharacter < b.getCharacter)

  private def overlaps(a: l.Range, b: l.Range): Boolean =
    !before(a.getEnd, b.getStart) && !before(b.getEnd, a.getStart)

  /** The diagnostics of the request, and those the server has for the file */
  private def diagnostics(server: Server, path: os.Path, params: l.CodeActionParams)
    : Seq[l.Diagnostic] = {
    val fromRequest = Option(params.getContext)
      .flatMap(ctx => Option(ctx.getDiagnostics))
      .toSeq
      .flatMap(_.asScala)
    val known = for {
      targetId <- server.bspData.inverseSources(path).toSeq
      client   <- server.bspData.buildClientOf(targetId).toSeq
      diag     <- client.diagnosticsFor(path) ++ client.pcDiagnosticsFor(path)
    } yield diag
    (fromRequest ++ known)
      .filter(d => d.getRange != null && overlaps(d.getRange, params.getRange))
      .distinctBy(d => (d.getRange, message(d)))
  }

  private def action(
    title: String,
    kind: String,
    diagnostic: l.Diagnostic,
    uri: String,
    edits: JList[l.TextEdit]
  ): l.CodeAction = {
    val action = new l.CodeAction(title)
    action.setKind(kind)
    action.setDiagnostics(List(diagnostic).asJava)
    action.setEdit(new l.WorkspaceEdit(Map(uri -> edits).asJava))
    action
  }

  private def importMissingSymbol(
    server: Server,
    params: l.CodeActionParams,
    diagnostic: l.Diagnostic,
    name: String,
    findExtensionMethods: Boolean,
    isScala3: Boolean,
    token: CancelToken
  )(implicit ec: ExecutionContext): Future[Seq[l.CodeAction]] = {
    // Like Metals: Scala 3 can only complete the name at its end
    val pos =
      if (isScala3) diagnostic.getRange.getEnd
      else diagnostic.getRange.getStart
    server.presentationCompilers
      .autoImports(
        new l.TextDocumentPositionParams(params.getTextDocument, pos),
        name,
        findExtensionMethods,
        token
      )
      .map { results =>
        results.asScala.toSeq.map { result =>
          action(
            s"Import '$name' from package '${result.packageName}'",
            l.CodeActionKind.QuickFix,
            diagnostic,
            params.getTextDocument.getUri,
            result.edits
          )
        }
      }
  }

  private def implementAbstractMembers(
    server: Server,
    params: l.CodeActionParams,
    diagnostic: l.Diagnostic,
    token: CancelToken
  )(implicit ec: ExecutionContext): Future[Seq[l.CodeAction]] =
    server.presentationCompilers
      .implementAbstractMembers(
        new l.TextDocumentPositionParams(params.getTextDocument, diagnostic.getRange.getStart),
        token
      )
      .map { edits =>
        if (edits.isEmpty) Nil
        else
          Seq(
            action(
              "Implement all members",
              l.CodeActionKind.QuickFix,
              diagnostic,
              params.getTextDocument.getUri,
              edits
            )
          )
      }

  /** Whether actions of `kind` were asked for */
  private def wanted(params: l.CodeActionParams, kind: String): Boolean =
    Option(params.getContext).flatMap(ctx => Option(ctx.getOnly)).map(_.asScala) match {
      case None => true
      case Some(only) =>
        only.isEmpty || only.exists(k => kind == k || kind.startsWith(k + "."))
    }

  def codeActions(
    server: Server,
    params: l.CodeActionParams,
    token: CancelToken,
    logger: Logger
  ): Future[Seq[l.CodeAction]] = {
    implicit val ec: ExecutionContext = server.pools.definitionProviderEc
    val path                          = params.getTextDocument.getUri.osPathFromUri
    if (!path.isScalaFilename || !wanted(params, l.CodeActionKind.QuickFix))
      Future.successful(Nil)
    else {
      val isScala3 = server.bspData.scalaVersion(path).exists(_.startsWith("3."))
      val diags    = diagnostics(server, path, params)
      logger.log(s"${diags.length} diagnostic(s) in range")
      val futures = diags.collect {
        case d @ SymbolNotFound(name) =>
          importMissingSymbol(server, params, d, name, false, isScala3, token)
        case d @ NotAMember(name) if isScala3 =>
          // maybe an extension method, to import
          importMissingSymbol(server, params, d, name, true, isScala3, token)
        case d @ MissingImplementation() =>
          implementAbstractMembers(server, params, d, token)
      }
      Future.sequence(futures).map(_.flatten.distinctBy(_.getTitle))
    }
  }

  def handler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): RequestHandler[l.CodeActionParams, JList[l.CodeAction]] =
    RequestHandler.of[l.CodeActionParams, JList[l.CodeAction]]("textDocument/codeAction") {
      (params, logger) =>
        CancelTokens.future { token =>
          implicit val ec: ExecutionContext = server.pools.definitionProviderEc
          codeActions(server, params, token, logger).map { actions =>
            logger.log(s"Found ${actions.length} code action(s)")
            actions.asJava
          }
        }(using cancelTokensEces)
    }

  def handlers(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): Handlers =
    Handlers(Nil, Seq(handler(server, cancelTokensEces)), Nil)
}
