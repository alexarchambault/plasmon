package plasmon.handlers

import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.jsonrpc.ResponseErrorException
import org.eclipse.lsp4j.jsonrpc.messages.{ResponseError, ResponseErrorCode}
import plasmon.{Logger, Server}
import plasmon.PlasmonEnrichments.*
import plasmon.ide.CancelTokens
import plasmon.jsonrpc.{Handlers, RequestHandler}

import java.util.List as JList

import scala.concurrent.{ExecutionContext, ExecutionContextExecutorService, Future}
import scala.jdk.CollectionConverters.*
import scala.meta.internal.mtags.{KeywordWrapper, SourcePath}
import scala.meta.pc.CancelToken

/** Renaming symbols
  *
  * Symbols local to a method are renamed by the presentation compiler, within their file. Others
  * are renamed wherever [[plasmon.index.ReferenceIndex]] finds references to them (the same ones as
  * `textDocument/references`), provided they're defined in the sources of a module of the
  * workspace: symbols of dependencies can't be renamed.
  *
  * This is a simpler take on the Metals `RenameProvider`: occurrences of a symbol under another
  * name (renamed imports, synthetic `apply` calls of case classes, …) are left alone rather than
  * renamed, and the files of renamed classes keep their name.
  */
object Rename {

  /** Where a symbol of the workspace occurs, for it to be renamed */
  private final case class Occurrences(
    name: String,
    range: l.Range,
    locations: Seq[l.Location]
  )

  private def contentOf(server: Server, path: os.Path): Option[String] =
    server.editorState.buffers.get(path).orElse {
      if (os.isFile(path)) Some(os.read(path)) else None
    }

  private def textAt(content: String, range: l.Range): Option[String] = {
    val lineStarts = content.linesWithSeparators.scanLeft(0)(_ + _.length).toVector
    def offset(pos: l.Position): Option[Int] =
      lineStarts.lift(pos.getLine).map(_ + pos.getCharacter).filter(_ <= content.length)
    for {
      start <- offset(range.getStart)
      end   <- offset(range.getEnd)
      if start <= end
    } yield content.substring(start, end)
  }

  private def stripBackticks(name: String): String =
    if (name.length >= 2 && name.startsWith("`") && name.endsWith("`"))
      name.substring(1, name.length - 1)
    else name

  private def contains(range: l.Range, pos: l.Position): Boolean = {
    def lte(a: l.Position, b: l.Position) =
      a.getLine < b.getLine || (a.getLine == b.getLine && a.getCharacter <= b.getCharacter)
    lte(range.getStart, pos) && lte(pos, range.getEnd)
  }

  /** Whether `path` is a source of the workspace, that can be edited */
  private def isWorkspaceSource(server: Server, path: os.Path): Boolean =
    !path.isDependencySource(server.workingDir) && server.bspData.inverseSources(path).nonEmpty

  private def workspaceOccurrences(
    server: Server,
    params: l.TextDocumentPositionParams,
    token: CancelToken,
    logger: Logger
  ): Future[Either[String, Occurrences]] = {
    implicit val ec: ExecutionContext = server.pools.definitionProviderEc
    val path                          = params.getTextDocument.getUri.osPathFromUri
    server.bspData.inverseSources(path) match {
      case None =>
        Future.successful(Left(s"No module found for $path"))
      case Some(targetId) =>
        val definitionParams = new l.DefinitionParams(params.getTextDocument, params.getPosition)
        Definition
          .definitionHandler(server, server.pools.requestsEces, ec)
          .call(definitionParams, logger)
          .asScala
          .flatMap { definitions0 =>
            val definitions = Option(definitions0).toSeq.flatMap(_.asScala)
            val outside = definitions
              .flatMap(loc => Option(loc.getUri).flatMap(_.maybeOsPathFromUri))
              .filter(!isWorkspaceSource(server, _))
            if (definitions.isEmpty)
              Future.successful(Left("No symbol found to rename"))
            else if (outside.nonEmpty)
              Future.successful(
                Left(
                  "Cannot rename a symbol defined outside of the sources of the workspace " +
                    s"(${outside.head})"
                )
              )
            else {
              val referenceParams = new l.ReferenceParams(
                params.getTextDocument,
                params.getPosition,
                new l.ReferenceContext(true)
              )
              val ctx = new SourcePath.Context
              val res =
                try
                  server.referenceIndex
                    .references(targetId.module, referenceParams, token)(using ctx)
                    .map(_.flatMap(_.locations).distinct)
                catch {
                  case t: Throwable =>
                    ctx.close()
                    throw t
                }
              res
                .andThen(_ => ctx.close())
                .map { locations =>
                  val atPosition = locations.find { loc =>
                    loc.getUri.maybeOsPathFromUri.contains(path) &&
                    contains(loc.getRange, params.getPosition)
                  }
                  atPosition match {
                    case None =>
                      Left("No symbol found to rename")
                    case Some(loc) =>
                      textAt(contentOf(server, path).getOrElse(""), loc.getRange) match {
                        case Some(name) =>
                          Right(Occurrences(stripBackticks(name), loc.getRange, locations))
                        case None =>
                          Left("No symbol found to rename")
                      }
                  }
                }
            }
          }
    }
  }

  def prepareHandler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): RequestHandler[l.PrepareRenameParams, l.Range] =
    RequestHandler.of[l.PrepareRenameParams, l.Range]("textDocument/prepareRename") {
      (params, logger) =>
        CancelTokens.future { token =>
          implicit val ec: ExecutionContext = server.pools.definitionProviderEc
          server.presentationCompilers.prepareRename(params, token).flatMap { localRange =>
            if (localRange.isPresent) {
              logger.log("Local symbol")
              Future.successful(localRange.get)
            }
            else
              workspaceOccurrences(server, params, token, logger).map {
                case Left(error) =>
                  logger.log(error)
                  null
                case Right(occurrences) =>
                  logger.log(
                    s"Found ${occurrences.locations.length} occurrence(s) of ${occurrences.name}"
                  )
                  occurrences.range
              }
          }
        }(using cancelTokensEces)
    }

  def handler(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): RequestHandler[l.RenameParams, l.WorkspaceEdit] =
    RequestHandler.of[l.RenameParams, l.WorkspaceEdit]("textDocument/rename") {
      (params, logger) =>
        CancelTokens.future { token =>
          implicit val ec: ExecutionContext = server.pools.definitionProviderEc
          val newName                       = params.getNewName.trim
          if (stripBackticks(newName).isEmpty)
            Future.failed(error("Empty new name"))
          else {
            val uri = params.getTextDocument.getUri
            server.presentationCompilers.rename(params, token).flatMap { localEdits =>
              if (!localEdits.isEmpty) {
                logger.log(s"Renaming local symbol (${localEdits.size} edit(s))")
                Future.successful(new l.WorkspaceEdit(Map(uri -> localEdits).asJava))
              }
              else
                workspaceOccurrences(server, params, token, logger).flatMap {
                  case Left(err) =>
                    Future.failed(error(err))
                  case Right(occurrences) =>
                    Future.successful(workspaceEdit(server, occurrences, newName, logger))
                }
            }
          }
        }(using cancelTokensEces)
    }

  private def workspaceEdit(
    server: Server,
    occurrences: Occurrences,
    newName: String,
    logger: Logger
  ): l.WorkspaceEdit = {
    val newName0 = KeywordWrapper.Scala3.backtickWrap(stripBackticks(newName))
    val changes = occurrences.locations
      .flatMap { loc =>
        loc.getUri.maybeOsPathFromUri.map((loc, _))
      }
      .groupBy(_._2)
      .toVector
      .sortBy(_._1)
      .flatMap {
        case (path, locs) =>
          val content = contentOf(server, path).getOrElse("")
          val edits = locs.map(_._1.getRange).distinct.flatMap { range =>
            // Skip occurrences under another name, like those of renamed imports
            textAt(content, range).filter(stripBackticks(_) == occurrences.name).map { _ =>
              new l.TextEdit(range, newName0)
            }
          }
          if (edits.isEmpty) None
          else {
            logger.log(s"Renaming ${edits.length} occurrence(s) in $path")
            Some(path.toNIO.toUri.toASCIIString -> edits.asJava)
          }
      }
    new l.WorkspaceEdit(changes.toMap.asJava)
  }

  private def error(message: String): ResponseErrorException =
    new ResponseErrorException(new ResponseError(ResponseErrorCode.InvalidRequest, message, null))

  def handlers(
    server: Server,
    cancelTokensEces: ExecutionContextExecutorService
  ): Handlers =
    Handlers(
      Nil,
      Seq(prepareHandler(server, cancelTokensEces), handler(server, cancelTokensEces)),
      Nil
    )
}
