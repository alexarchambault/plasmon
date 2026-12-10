// Originally based on https://github.com/scalameta/metals/blob/0ad0bc184f82dbd178d01f76913ea6bdfa98db14/metals/src/main/scala/scala/meta/internal/metals/Compilers.scala or earlier versions of that file

package plasmon.pc

import ch.epfl.scala.bsp4j as b
import com.github.plokhotnyuk.jsoniter_scala.core.{
  JsonValueCodec,
  writeToArrayReentrant
}
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import coursier.parse.RawJson
import dotty.tools.pc.{ScalaPresentationCompiler as Scala3PresentationCompiler, SourcePathReload}
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.jsonrpc.messages.Either as JEither
import plasmon.Logger
import plasmon.PlasmonEnrichments.*
import plasmon.ide.{
  AdjustLspData,
  ArchiveLocations,
  AdjustRange,
  Buffers,
  HoverExtParams,
  PatchedSymbolIndex,
  ReferencesResult,
  SbtBuildTool,
  ScalaTarget,
  SourceMapper
}
import plasmon.ide.Directories
import plasmon.index.{BspData, SymbolSearchImpl, SymbolSearchIndex}
import plasmon.languageclient.PlasmonLanguageClient
import plasmon.render.JsonCodecs.given
import plasmon.servercommand.BspUtil

import java.net.URI
import java.nio.file.Paths
import java.util.{Collections, List as JList, Map as JMap, Optional}
import java.util.concurrent.{
  CompletableFuture,
  ConcurrentHashMap,
  ExecutorService,
  ScheduledExecutorService,
  TimeoutException
}
import java.util.concurrent.atomic.AtomicReference
import javax.tools.JavaFileManager

import scala.annotation.tailrec
import scala.concurrent.{Await, ExecutionContext, ExecutionContextExecutorService, Future}
import scala.concurrent.duration.Duration
import scala.jdk.CollectionConverters.*
import scala.jdk.javaapi.FutureConverters
import scala.meta.inputs.{Input, Position}
import scala.meta.internal.{pc, semanticdb as s}
import scala.meta.internal.metals.{
  CompilerInlayHintsParams,
  CompilerOffsetParams,
  CompilerOffsetParamsUtils,
  CompilerRangeParamsUtils,
  CompilerVirtualFileParams,
  Docstrings,
  EmptyCancelToken,
  ScalaVersions,
  Testing
}
import scala.meta.internal.mtags.{GlobalSymbolIndex, MD5}
import scala.meta.internal.jpc.JavaPresentationCompiler
import scala.meta.internal.pc.{
  HasCompilerAccess,
  InlayHints,
  LogMessages,
  PcSymbolInformation
}
import scala.meta.pc.{
  AutoImportsResult,
  CancelToken,
  CodeActionId,
  CompileResult,
  CompletionItemPriority,
  HoverSignature,
  OffsetParams,
  PresentationCompiler,
  PresentationCompilerConfig,
  SymbolSearch,
  SyntheticDecorationsParams
}
import scala.util.{Failure, Properties, Success}
import scala.util.control.NonFatal

/** Manages lifecycle for presentation compilers in all build targets.
  *
  * We need a custom presentation compiler for each build target since build targets can have
  * different classpaths and compiler settings.
  */
class PresentationCompilers(
  workspace: os.Path,
  javaHome: os.Path,
  javaFileManager: () => JavaFileManager,
  config0: PresentationCompilerConfig,
  bspData: BspData,
  buffers: Buffers,
  symbolDocs: Docstrings,
  symbolSearchIndex: SymbolSearchIndex,
  patchedSymbolIndex: PatchedSymbolIndex,
  index: GlobalSymbolIndex,
  sh: ScheduledExecutorService,
  completionItemPriority: () => CompletionItemPriority,
  javaUserLoggerMaker: java.util.function.Function[
    String,
    java.util.function.Consumer[String]
  ],
  loggerManager: plasmon.Logger.Manager,
  refreshStatus: () => Unit,
  languageClient: PlasmonLanguageClient,
  scala2Compat: Boolean,
  sourcepath: Option[SourcepathMode],
  scala2PcHosts: Map[String, RemotePcHost],
  // the code argument is the user code that was type checked, if known
  emitDiagnostics: (
    Scala3PresentationCompiler,
    GlobalSymbolIndex.Module,
    URI,
    Seq[l.Diagnostic],
    Option[String],
    Logger
  ) => Unit
)(implicit ec: ExecutionContextExecutorService)
    extends AutoCloseable {

  import PresentationCompilers.*

  val interactiveCompilersStatuses = new ConcurrentHashMap[
    scala.meta.pc.PresentationCompiler,
    ::[(String, String)]
  ]

  private var debug: Boolean = Option(System.getenv("PLASMON_DEBUG")).contains("true")

  /** Enable or disable debugging
    *
    * @param debug
    * @return
    *   Whether the debugging value was changed
    */
  def setDebug(debug: Boolean): Boolean =
    (debug != this.debug) && {
      restartAll()
      this.debug = debug
      true
    }

  // stateless
  private val sourceMapper = SourceMapper(
    bspData,
    buffers
  )

  // stateful
  private val symbolSearch = new SymbolSearchImpl(
    symbolDocs,
    symbolSearchIndex,
    patchedSymbolIndex,
    index
  )

  def reset(): Unit =
    symbolSearch.reset()

  private val plugins = new CompilerPlugins

  private val outlineFilesProvider =
    new OutlineFilesProvider(bspData, buffers)

  // Not a TrieMap because we want to avoid loading duplicate compilers for the same build target.
  // Not a `j.u.c.ConcurrentHashMap` because it can deadlock in `computeIfAbsent` when the absent
  // function is expensive, which is the case here.
  val jcache: JMap[PresentationCompilerKey, MtagsPresentationCompiler] =
    Collections.synchronizedMap(
      new java.util.HashMap[PresentationCompilerKey, MtagsPresentationCompiler]
    )
  val jCompletionCache
    : JMap[PresentationCompilerKey, MtagsPresentationCompiler] =
    Collections.synchronizedMap(
      new java.util.HashMap[PresentationCompilerKey, MtagsPresentationCompiler]
    )

  def reset(targetId: b.BuildTargetIdentifier): Unit =
    for {
      key <- Seq(
        PresentationCompilerKey.ScalaBuildTarget(targetId),
        PresentationCompilerKey.JavaBuildTarget(targetId)
      )
      cache <- Seq(jcache, jCompletionCache)
      elem  <- Option(cache.remove(key))
    } elem.shutdown()

  private val cache           = jcache.asScala
  private val completionCache = jCompletionCache.asScala

  /** Has the loaded presentation compilers of `targetId` read `path` afresh, `path` being on their
    * source path. `true` when one of them can't take the change in on the fly - see
    * [[dotty.tools.pc.SourcePathReload]] - and `targetId`'s compilers are to be started over.
    * Compilers not loaded yet are left alone: they read the file when they get created.
    */
  def reloadSourcepathFile(targetId: b.BuildTargetIdentifier, path: os.Path): Future[Boolean] = {
    val key = PresentationCompilerKey.ScalaBuildTarget(targetId)
    val loaded = for {
      cache0 <- Seq(jcache, jCompletionCache)
      lazyPc <- Option(cache0.get(key)).toSeq
      pc     <- lazyPc.compilerOpt.toSeq
      pc3 <- pc match {
        case pc0: Scala3PresentationCompiler if pc0.isLoaded() => Seq(pc0)
        case _                                                 => Nil
      }
    } yield pc3
    Future
      .traverse(loaded) { pc =>
        FutureConverters.asScala(pc.reloadSourcePathFile(path.toNIO)).map { outcome =>
          scribe.info(s"Reloading $path in presentation compiler of ${targetId.getUri}: $outcome")
          outcome match {
            case SourcePathReload.Unchanged | SourcePathReload.Reloaded => false
            case SourcePathReload.NotOnSourcePath | SourcePathReload.DefinitionsRemoved |
                SourcePathReload.Missing => true
          }
        }
      }
      .map(_.contains(true))
  }
  private def buildTargetCompletionPCFromCache(id: b.BuildTargetIdentifier)
    : Option[PresentationCompiler] =
    completionCache
      .get(PresentationCompilerKey.ScalaBuildTarget(id))
      .collect {
        case lazyPc if lazyPc != null => lazyPc.await
      }
      .flatten

  def loadedPresentationCompilerCount(): Int =
    cache.values.count(_.await.exists(_.isLoaded())) +
      completionCache.values.count(_.await.exists(_.isLoaded()))

  override def close(): Unit = {
    for ((_, v) <- cache)
      v.shutdown()
    for ((_, v) <- completionCache)
      v.shutdown()
    cache.clear()
    completionCache.clear()
    outlineFilesProvider.clear()
  }

  def restartAll(): Unit = {
    val count = cache.size + completionCache.size
    close()
    scribe.info(
      s"restarted $count presentation compiler${LogMessages.plural(count)}"
    )
  }

  def load(paths: Seq[os.Path]): Future[Unit] =
    if (Testing.isEnabled) Future.successful(())
    else
      Future {
        val targets = paths
          .filter(_.isScalaFilename)
          .flatMap(path => bspData.inverseSources(path).toList)
          .distinct
        targets.foreach { target =>
          loadCompiler(target).foreach { pc =>
            pc
              .hover(
                CompilerOffsetParams(
                  Paths.get("Main.scala").toUri(),
                  "object Ma\n",
                  "object Ma".length()
                )
              )
              .thenApply(_.map(_.toLsp()))
          }
        }
      }

  def didClose(path: os.Path): Unit = {
    loadCompiler(path).foreach(_.didClose(path.toNIO.toUri()))
  }

  def completionItemResolve(item: l.CompletionItem): Future[l.CompletionItem] = {
    val maybeItemFuture = for {
      data     <- item.data
      compiler <- buildTargetCompletionPCFromCache(new b.BuildTargetIdentifier(data.target))
    } yield compiler.completionItemResolve(item, data.symbol).asScala
    maybeItemFuture.getOrElse(Future.successful(item))
  }

  def semanticTokens(
    params: l.SemanticTokensParams,
    token: CancelToken
  ): Future[l.SemanticTokens] = {
    val emptyTokens = Collections.emptyList[Integer]()

    val path = params.getTextDocument.getUri.osPathFromUri
    loadCompiler(path)
      .map { compiler =>
        val (input, _, adjust) = sourceAdjustments(
          new b.BuildTargetIdentifier(compilerTargetId(compiler)),
          params.getTextDocument.getUri
        )

        /** Find the start that is actually contained in the file and not in the added parts such as
          * imports in sbt.
          *
          * @param line
          *   line within the adjusted source
          * @param character
          *   line within the adjusted source
          * @param remaining
          *   the rest of the tokens to analyze
          * @return
          *   the first found that should be contained with the rest
          */
        @tailrec
        def findCorrectStart(
          line: Integer,
          character: Integer,
          remaining: List[Integer]
        ): List[Integer] =
          remaining match {
            case lineDelta :: charDelta :: next =>
              val newCharacter: Integer =
                // only increase character delta if the same line
                if (lineDelta == 0) character + charDelta
                else charDelta

              val adjustedTokenPos = adjust.adjustPos(
                new l.Position(line + lineDelta, newCharacter),
                adjustToZero = false
              )
              if (
                adjustedTokenPos.getLine >= 0 &&
                adjustedTokenPos.getCharacter >= 0
              )
                (adjustedTokenPos.getLine: Integer) ::
                  (adjustedTokenPos.getCharacter: Integer) :: next
              else
                findCorrectStart(
                  line + lineDelta,
                  newCharacter,
                  next.drop(3)
                )
            case _ => Nil
          }
        val vFile =
          CompilerVirtualFileParams(
            path.toNIO.toUri(),
            input.text,
            token,
            outlineFilesProvider.getOutlineFiles(compilerTargetId(compiler))
          )
        val isScala3 = ScalaVersions.isScala3Version(compiler.scalaVersion())

        compiler
          .semanticTokens(vFile)
          .asScala
          .map { nodes =>
            val plist =
              try
                SemanticTokensProvider.provide(
                  nodes.asScala.toList,
                  vFile,
                  isScala3
                )
              catch {
                case NonFatal(e) =>
                  scribe.error(
                    s"Failed to tokenize input for semantic tokens for $path",
                    e
                  )
                  Nil
              }

            val tokens =
              findCorrectStart(0, 0, plist.toList)
            new l.SemanticTokens(tokens.asJava)
          }
      }
      .getOrElse(Future.successful(new l.SemanticTokens(emptyTokens)))
  }

  def inlayHints(
    params: l.InlayHintParams,
    token: CancelToken
  ): Future[JList[l.InlayHint]] =
    withPCAndAdjustLsp(params) { (pc0, pos, adjust) =>
      def inlayHintsFallback(
        params: SyntheticDecorationsParams
      ): Future[JList[l.InlayHint]] =
        pc0.syntheticDecorations(params)
          .asScala
          .map { list =>
            list
              .asScala
              .map { d =>
                val hint = new l.InlayHint
                hint.setPosition(d.range().getStart)
                hint.setLabel(d.label())
                val kind =
                  if (d.kind() <= 2) l.InlayHintKind.Type
                  else l.InlayHintKind.Parameter
                hint.setKind(kind)
                hint.setData(
                  pc.InlayHints
                    .toData(params.uri().toString(), List(Left("")))
                )
                hint
              }
              .asJava
          }

      def adjustInlayHints(
        inlayHints: JList[l.InlayHint]
      ): JList[l.InlayHint] =
        inlayHints.asScala
          .dropWhile { hint =>
            val adjusted =
              adjust.adjustPos(hint.getPosition, adjustToZero = false)
            adjusted.getLine < 0 || adjusted.getCharacter < 0
          }
          .map { hint =>
            hint.setPosition(adjust.adjustPos(hint.getPosition))
            InlayHintCompat.maybeFixInlayHintData(
              hint,
              params.getTextDocument.getUri
            )
            hint
          }
          .asJava

      val rangeParams =
        CompilerRangeParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc0.buildTargetId())
        )
      val options = InlayHintsOptions(Map.empty)
      val pcParams = CompilerInlayHintsParams(
        rangeParams,
        inferredTypes = options.inferredType,
        typeParameters = options.typeParameters,
        implicitParameters = options.implicitArguments,
        hintsXRayMode = options.hintsXRayMode,
        byNameParameters = options.byNameParameters,
        implicitConversions = options.implicitConversions,
        namedParameters = options.namedParameters,
        hintsInPatternMatch = options.hintsInPatternMatch,
        closingLabels = options.closingLabels
      )

      pc0
        .inlayHints(pcParams)
        .asScala
        .flatMap { hints =>
          if (hints.isEmpty)
            inlayHintsFallback(pcParams.toSyntheticDecorationsParams)
              .map(adjustInlayHints)
          else
            Future.successful(adjustInlayHints(hints))
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def completions(
    params: l.CompletionParams,
    token: CancelToken
  ): Future[l.CompletionList] =
    withPCAndAdjustLsp(params, isCompletion = true) { (pc, pos, adjust) =>
      val outlineFiles =
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
      val offsetParams =
        CompilerOffsetParamsUtils.fromPos(pos, token, outlineFiles)
      pc.complete(offsetParams)
        .asScala
        .map { list =>
          adjust.adjustCompletionListInPlace(list)
          list
        }
    }.getOrElse(Future.successful(new l.CompletionList(Nil.asJava)))

  def completions(
    id: b.BuildTargetIdentifier,
    offsetParams: CompilerOffsetParams
  ): Future[l.CompletionList] =
    loadCompiler(id)
      .map { pc =>
        pc.complete(offsetParams).asScala
      }
      .getOrElse(Future.successful(new l.CompletionList(Nil.asJava)))

  def autoImports(
    params: l.TextDocumentPositionParams,
    name: String,
    findExtensionMethods: Boolean,
    token: CancelToken
  ): Future[JList[AutoImportsResult]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.autoImports(
        name,
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        ),
        findExtensionMethods
      ).asScala
        .map { list =>
          list.asScala.foreach(adjust.adjustImportResult)
          list
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def insertInferredType(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[JList[l.TextEdit]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val offset =
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        )
      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.InsertInferredType)
        )
          pc.codeAction(
            offset,
            CodeActionId.InsertInferredType,
            Optional.empty()
          )
        else
          pc.insertInferredType(offset)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def inlineEdits(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[JList[l.TextEdit]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val offsetParams = CompilerOffsetParamsUtils.fromPos(
        pos,
        token,
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
      )
      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.InlineValue)
        )
          pc.codeAction(
            offsetParams,
            CodeActionId.InlineValue,
            Optional.empty()
          )
        else
          pc.inlineValue(offsetParams)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }.getOrElse(Future.successful(Nil.asJava))

  def documentHighlight(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[JList[l.DocumentHighlight]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.documentHighlight(
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        )
      ).asScala
        .map { highlights =>
          adjust.adjustDocumentHighlight(highlights)
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def references(
    params: l.ReferenceParams,
    token: CancelToken,
    additionalAdjust: AdjustRange
  ): Future[List[ReferencesResult]] =
    withPCAndAdjustLsp(params) { case (pc0, pos, adjust) =>
      val requestParams = new pc.PcReferencesRequest(
        CompilerOffsetParamsUtils.fromPos(pos, token),
        params.getContext.isIncludeDeclaration(),
        JEither.forLeft(pos.start)
      )
      pc0.references(requestParams)
        .asScala
        .map(
          _.asScala
            .map(
              adjust.adjustReferencesResult(
                _,
                additionalAdjust,
                requestParams.file.text()
              )
            )
            .toList
        )
    }
      .getOrElse(Future.successful(Nil))

  def references(
    id: b.BuildTargetIdentifier,
    searchFiles: List[os.Path],
    includeDefinition: Boolean,
    symbols: List[String],
    additionalAdjust: AdjustRange,
    isCancelled: () => Boolean
  ): Future[List[ReferencesResult]] = {
    // we filter only Scala files, since `references` for Java are not implemented
    val filteredFiles = searchFiles.filter(_.isScala)
    if (symbols.isEmpty || filteredFiles.isEmpty) Future.successful(Nil)
    else
      withUncachedCompiler(id, debug) { compiler =>
        val results =
          for {
            searchFile <- filteredFiles
            if !isCancelled()
          } yield {
            val uri                = searchFile.toNIO.toUri
            val (input, _, adjust) = sourceAdjustments(id, uri.toASCIIString)
            val requestParams = new pc.PcReferencesRequest(
              CompilerVirtualFileParams(uri, input.text),
              includeDefinition,
              JEither.forRight(symbols.head),
              symbols.tail.asJava
            )
            compiler
              .references(requestParams)
              .asScala
              .map(
                _.asScala
                  .map(
                    adjust
                      .adjustReferencesResult(_, additionalAdjust, input.text)
                  )
                  .toList
              )
          }
        Future.sequence(results).map(_.flatten)
      }
        .getOrElse(Future.successful(Nil))
  }

  def extractMethod(
    doc: l.TextDocumentIdentifier,
    range: l.Range,
    extractionPos: l.Position,
    token: CancelToken
  ): Future[JList[l.TextEdit]] =
    withPCAndAdjustLsp(doc.getUri, range, extractionPos) {
      (pc, metaRange, metaExtractionPos, adjust) =>
        val rangeParams = CompilerRangeParamsUtils.fromPos(
          metaRange,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        )
        val extractionOffsetParams =
          CompilerOffsetParamsUtils.fromPos(metaExtractionPos, token)
        val result =
          if (
            pc.supportedCodeActions()
              .contains(CodeActionId.ImplementAbstractMembers)
          )
            pc.codeAction(
              rangeParams,
              CodeActionId.ExtractMethod,
              Optional.of(extractionOffsetParams)
            )
          else
            pc.extractMethod(
              rangeParams,
              extractionOffsetParams
            )

        result.asScala
          .map { edits =>
            adjust.adjustTextEdits(edits)
          }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def convertToNamedArguments(
    position: l.TextDocumentPositionParams,
    argIndices: JList[Integer],
    token: CancelToken
  ): Future[JList[l.TextEdit]] =
    withPCAndAdjustLsp(position) { (pc, pos, adjust) =>
      val offset =
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        )
      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.ConvertToNamedArguments)
        )
          pc.codeAction(
            offset,
            CodeActionId.ConvertToNamedArguments,
            Optional.of(argIndices)
          )
        else
          pc.convertToNamedArguments(offset, argIndices)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def implementAbstractMembers(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[JList[l.TextEdit]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val offsetParams = CompilerOffsetParamsUtils.fromPos(
        pos,
        token,
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
      )

      val result =
        if (
          pc.supportedCodeActions()
            .contains(CodeActionId.ImplementAbstractMembers)
        )
          pc.codeAction(
            offsetParams,
            CodeActionId.ImplementAbstractMembers,
            None.asJava
          )
        else
          pc.implementAbstractMembers(offsetParams)

      result.asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def codeAction(
    params: l.TextDocumentPositionParams,
    token: CancelToken,
    codeActionId: String,
    codeActionPayload: Option[Object]
  ): Future[JList[l.TextEdit]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.codeAction(
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        ),
        codeActionId,
        codeActionPayload.asJava
      ).asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def supportedCodeActions(path: os.Path): JList[String] =
    loadCompiler(path).map { pc =>
      pc.supportedCodeActions()
    }
      .getOrElse(Nil.asJava)

  def hover(
    params: HoverExtParams,
    token: CancelToken
  ): Future[Option[HoverSignature]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      val params = CompilerRangeParamsUtils.offsetOrRange(
        pos,
        token,
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
      )
      pc.hover(params).asScala
        .map(_.asScala.map(hover => adjust.adjustHoverResp(hover)))
    }
      .getOrElse(Future.successful(None))

  def compile(
    params: l.TextDocumentIdentifier,
    targetId: b.BuildTargetIdentifier,
    token: CancelToken
  ): Option[Future[CompileResult]] =
    withPCAndAdjustLsp(params, targetId) { (input, pc, _) =>
      val params0 = CompilerVirtualFileParams(
        new URI(input.path),
        input.value,
        token
      )
      /* FIXME Adjust positions in diagnostics with 'adjust' */
      pc.compile(params0).asScala
    }

  def prepareRename(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[Optional[l.Range]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.prepareRename(
        CompilerRangeParamsUtils.offsetOrRange(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        )
      ).asScala
        .map { range =>
          range.map(adjust.adjustRange(_))
        }
    }
      .getOrElse(Future.successful(None.asJava))

  def rename(
    params: l.RenameParams,
    token: CancelToken
  ): Future[JList[l.TextEdit]] =
    withPCAndAdjustLsp(params) { (pc, pos, adjust) =>
      pc.rename(
        CompilerRangeParamsUtils.offsetOrRange(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        ),
        params.getNewName
      ).asScala
        .map { edits =>
          adjust.adjustTextEdits(edits)
        }
    }
      .getOrElse(Future.successful(Nil.asJava))

  def definition(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[Seq[l.Location]] =
    definition(params = params, token = token, findTypeDef = false)

  def typeDefinition(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[Seq[l.Location]] =
    definition(params = params, token = token, findTypeDef = true)

  def info(
    path: os.Path,
    symbol: String
  ): Future[Option[PcSymbolInformation]] =
    loadCompiler(path, forceScala = true)
      .map(
        _.info(symbol).asScala
          .map(_.asScala.map(PcSymbolInformation.from))
      )
      .getOrElse(Future(None))

  def info(
    id: b.BuildTargetIdentifier,
    symbol: String
  ): Future[Option[PcSymbolInformation]] =
    loadCompiler(id)
      .map(
        _.info(symbol).asScala
          .map(_.asScala.map(PcSymbolInformation.from))
      )
      .getOrElse(Future(None))

  private def definition(
    params: l.TextDocumentPositionParams,
    token: CancelToken,
    findTypeDef: Boolean
  ): Future[Seq[l.Location]] =
    withPCAndAdjustLsp(params) { (pc, pos, _) =>
      val params0 = CompilerOffsetParamsUtils.fromPos(
        pos,
        token,
        outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
      )
      val defResult =
        if (findTypeDef)
          pc.typeDefinition(params0)
        else
          pc.definition(CompilerOffsetParamsUtils.fromPos(pos, token))
      defResult.asScala.map { c =>
        // Locations in archives (class files, for symbols missing from the index) are mapped to
        // extracted source files, or dropped if that fails
        val locations = c.locations.asScala.toSeq.flatMap { loc =>
          if (ArchiveLocations.isArchiveUri(loc.getUri))
            ArchiveLocations.toFileLocation(loc, workspace, bspData.sourcesJar).toSeq
          else
            Seq(loc)
        }
        for {
          loc  <- locations
          path <- Option(loc.getUri).filter(_.startsWith("file:")).flatMap(_.maybeOsPathFromUri)
          mappedSource <- bspData.mappedFrom(
            // FIXME This only looks at wrapped files in the same module as the input source
            new b.BuildTargetIdentifier(pc.buildTargetId()),
            path
          )
          startLine <- mappedSource.toUserLine(loc.getRange.getStart.getLine)
          endLine   <- mappedSource.toUserLine(loc.getRange.getEnd.getLine)
        } {
          // FIXME Always a bit risky to mutate that kind of thing…
          loc.setUri(mappedSource.userPath.toNIO.toUri.toASCIIString)
          loc.getRange.getStart.setLine(startLine)
          loc.getRange.getEnd.setLine(endLine)
        }
        locations
      }
    }.getOrElse(Future.successful(Nil))

  def signatureHelp(
    params: l.TextDocumentPositionParams,
    token: CancelToken
  ): Future[l.SignatureHelp] =
    withPCAndAdjustLsp(params) { (pc, pos, _) =>
      pc.signatureHelp(
        CompilerOffsetParamsUtils.fromPos(
          pos,
          token,
          outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
        )
      ).asScala
    }.getOrElse(Future.successful(new l.SignatureHelp))

  def signatureHelp(
    id: b.BuildTargetIdentifier,
    offsetParams: CompilerOffsetParams
  ): Future[l.SignatureHelp] =
    loadCompiler(id)
      .map { pc =>
        pc.signatureHelp(offsetParams).asScala
      }
      .getOrElse(Future.successful(new l.SignatureHelp))

  def selectionRange(
    params: l.SelectionRangeParams,
    token: CancelToken
  ): Future[JList[l.SelectionRange]] =
    withPCAndAdjustLsp(params) { (pc, positions) =>
      val offsetPositions: JList[OffsetParams] =
        positions
          .asScala
          .map[OffsetParams] { pos =>
            CompilerOffsetParamsUtils.fromPos(
              pos,
              token,
              outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
            )
          }
          .asJava
      pc.selectionRange(offsetPositions).asScala
    }.getOrElse(Future.successful(Nil.asJava))

  def getTasty(
    buildTargetId: b.BuildTargetIdentifier,
    path: os.Path
  ): Option[Future[String]] =
    loadCompiler(buildTargetId).map(
      _.getTasty(
        path.toNIO.toUri,
        false /* isHttpEnabled */
      ).asScala
    )

  /** Gets presentation compiler for a file.
    * @param path
    *   for which presentation compiler should be loaded, resolves build target based on this file
    * @param forceScala
    *   if should use Scala pc for `.java` files that are in a Scala build target, useful when Scala
    *   pc can handle Java files and Java pc implementation of a feature is missing
    */
  def loadCompiler(
    path: os.Path,
    forceScala: Boolean = false,
    isCompletion: Boolean = false
  ): Option[PresentationCompiler] =
    if (path.isScalaFilename || path.isJavaFilename)
      bspData.inverseSources(path).flatMap { target =>
        if (path.isScalaFilename)
          loadCompiler(target, isCompletion = isCompletion)
        else if (path.isJavaFilename && forceScala)
          loadCompiler(target, isCompletion = isCompletion)
            .orElse {
              loadJavaCompiler(target.module, javaFileManager, isCompletion)
            }
        else if (path.isJavaFilename)
          loadJavaCompiler(target.module, javaFileManager, isCompletion)
        else
          None
      }
    else
      None

  private def loadJavaCompiler(
    module: GlobalSymbolIndex.Module,
    javaFileManager: () => JavaFileManager,
    isCompletion: Boolean
  ): Option[PresentationCompiler] =
    (if (isCompletion) jCompletionCache else jcache)
      .computeIfAbsent(
        PresentationCompilerKey.JavaBuildTarget(
          new b.BuildTargetIdentifier(module.targetId)
        ),
        _ => {
          scribe.info(
            "Loading presentation compiler for Java" +
              (if (isCompletion) " (completions)" else "")
          )
          JavaLazyCompiler(
            javaFileManager,
            module,
            symbolSearch,
            completionItemPriority(),
            javaUserLoggerMaker,
            workspace,
            ec,
            sh,
            config0,
            bspData,
            languageClient
          )
        }
      )
      .await

  def loadCompiler(targetId: b.BuildTargetIdentifier): Option[PresentationCompiler] =
    loadCompiler(targetId, false)

  def loadCompiler(
    targetId: b.BuildTargetIdentifier,
    isCompletion: Boolean
  ): Option[PresentationCompiler] =
    withKeyAndDefault(targetId, isCompletion, debug) {
      case (key, getCompiler) =>
        (if (isCompletion) jCompletionCache else jcache)
          .computeIfAbsent(key, _ => getCompiler())
          .await
    }

  def unloadCompilerForTarget(
    targetId: b.BuildTargetIdentifier,
    isCompletion: Boolean = false
  ): Boolean = {
    val cache = if (isCompletion) jCompletionCache else jcache
    val previousValue =
      cache.remove(PresentationCompilerKey.ScalaBuildTarget(targetId))
    previousValue != null
  }

  private lazy val scala3Library = {
    val files = coursierapi.Fetch.create()
      .addDependencies(
        coursierapi.Dependency
          .of(
            "org.scala-lang",
            "scala-library",
            Properties.versionNumberString
          )
          .withTransitive(false)
      )
      .fetch()
      .asScala
    assert(files.length == 1)
    os.Path(files.head, os.pwd)
  }

  def loggerIdName(
    targetId: b.BuildTargetIdentifier,
    scalaVersion: String
  ): (String, String) = {
    val targetShortId = BspUtil.targetShortId(bspData, targetId)
    val id            = s"interactive-$scalaVersion-$targetShortId"
    val label         = s"Interactive $targetShortId"
    (id, label)
  }

  private val diagnosticSource = s"Scala ${Properties.versionNumberString} presentation compiler"

  /** The host running the presentation compilers of the build targets of a Scala version, if they
    * get a Scala 2 one
    *
    * Scala 2 build targets get one, run in [[scala2PcHosts]], unless we're asked not to, we have no
    * host for their Scala binary version (Scala 2.11, say), or we can't run that host.
    */
  private def scala2PcHost(scalaVersion: String): Option[RemotePcHost] =
    if (scala2Compat || !scalaVersion.startsWith("2.")) None
    else
      scala2PcHosts
        .get(RemotePcHost.scalaBinaryVersion(scalaVersion))
        .filter(_.classPathOrError.isRight)

  /** Whether the build targets of a Scala version get the Scala 3 presentation compiler
    *
    * Scala 3 build targets do, and Scala 2 ones that don't get a Scala 2 one, see [[scala2PcHost]].
    */
  def usesScala3Pc(scalaVersion: String): Boolean =
    scala2PcHost(scalaVersion).isEmpty

  private def resolve(
    targetId: b.BuildTargetIdentifier,
    scalaVersion: String
  ): (MakeCompiler, Seq[os.Path]) = {
    val (id, label) = loggerIdName(targetId, scalaVersion)
    def logger()    = loggerManager.create(id, label)
    def setupPc(pc0: PresentationCompiler, hooks: PcAccessHooks): Unit = {
      hooks.beforeAccess { (reqId, name, uri) =>
        interactiveCompilersStatuses.compute(
          pc0,
          (_, previousValueOrNull) =>
            ::((name, uri), Option(previousValueOrNull).getOrElse(Nil))
        )
        refreshStatus()
        languageClient.progress(
          PlasmonLanguageClient.ProgressDetails(
            id,
            label,
            reqId,
            name,
            done = false,
            progress = null
          )
        )
      }
      hooks.afterAccess { (reqId, name, uri) =>
        interactiveCompilersStatuses.compute(
          pc0,
          (_, previousValueOrNull) =>
            if (previousValueOrNull != null && previousValueOrNull.head == (name, uri))
              previousValueOrNull.tail match {
                case h :: t => ::(h, t)
                case Nil    => null
              }
            else
              previousValueOrNull
        )
        refreshStatus()
        languageClient.progress(
          PlasmonLanguageClient.ProgressDetails(
            id,
            label,
            reqId,
            name,
            done = true,
            progress = null
          )
        )
      }
    }
    scala2PcHost(scalaVersion) match {
      case None =>
        val makeCompiler = MakeCompiler { javaHome =>
          scribe.info("Loading Scala 3 PC")
          lazy val pc: Scala3PresentationCompiler = new Scala3PresentationCompiler(
            javaHome.toNIO,
            () => logger().consumer,
            emitDiagnostics = (uri, source, diags) => {
              val logger0 = logger()
              val path    = uri.toOsPath
              bspData.mappedTo(targetId, path) match {
                case Some(_) =>
                  logger0.log(s"Got wrongful diagnostics for wrapped source $path, ignoring them")
                case None =>
                  // Diagnostics of the code generated for wrapped sources (like scripts) are
                  // reported for the files of users, the only ones that are sources of their
                  // target, with the positions of their code. Those of the generated code around
                  // it are dropped.
                  val mappedSourceOpt = bspData.mappedFrom(targetId, path).orElse {
                    // the presentation compiler gets the generated code of wrapped sources as
                    // `<generated>.sc.scala` (see IndexerActor)
                    if (path.last.endsWith(".sc.scala"))
                      bspData.mappedFrom(
                        targetId,
                        path / os.up / (path.last.stripSuffix(".sc.scala") + ".scala")
                      )
                    else None
                  }
                  val updatePos: (Int, Int) => Option[l.Position] = mappedSourceOpt match {
                    case Some(mappedSource) =>
                      (line, char) =>
                        mappedSource
                          .toUserPosition(line, char)
                          .map((line0, char0) => new l.Position(line0, char0))
                    case None =>
                      (line, char) => Some(new l.Position(line, char))
                  }
                  val diagUri = mappedSourceOpt.fold(uri)(_.userPath.toNIO.toUri)
                  // Requests are run latest first, so that diagnostics computed for former
                  // versions of the code (by requests sent while it was being edited) can come
                  // after those of its current version: these are ignored. Told apart via the
                  // code that was type checked, as an empty list of diagnostics points to no code.
                  val currentUserCode = buffers.get(mappedSourceOpt.fold(path)(_.userPath))
                  val currentCode = mappedSourceOpt match {
                    case Some(mappedSource) =>
                      currentUserCode.map(mappedSource.update(_)._1.value)
                    case None =>
                      currentUserCode
                  }
                  val stale = currentCode.exists(_ != new String(source.content()))
                  if (stale)
                    logger0.log(s"Ignoring diagnostics of a former version of $path")
                  else {
                    def userRange(
                      diag: dotty.tools.dotc.reporting.Diagnostic
                    ): Option[l.Range] =
                      for {
                        start <- updatePos(diag.pos.startLine, diag.pos.startColumn)
                        end   <- updatePos(diag.pos.endLine, diag.pos.endColumn)
                      } yield new l.Range(start, end)
                    val diags0 = diags.flatMap {
                      // The ones without a position, such as "N warnings found" (the summary of
                      // what the run reported, positioned ones included) or "there was 1
                      // deprecation warning; re-run with -deprecation for details"
                      case diag if !diag.pos.span.exists =>
                        val level = diag.level match {
                          case dotty.tools.dotc.interfaces.Diagnostic.WARNING => "warning"
                          case dotty.tools.dotc.interfaces.Diagnostic.ERROR   => "error"
                          case _                                              => "info"
                        }
                        logger0.log(
                          s"Diagnostic without position for ${path.relativeTo(workspace)} " +
                            s"($level): ${diag.message}"
                        )
                        None
                      case diag =>
                        userRange(diag) match {
                          case None =>
                            logger0.log(s"Diagnostic outside of user code: $diag")
                            None
                          case Some(range) =>
                            scribe.info(
                              s"raw diag in ${uri.toOsPath.relativeTo(workspace)}: $diag"
                            )
                            val lspDiag = new l.Diagnostic(
                              range,
                              diag.message,
                              diag.level match {
                                case dotty.tools.dotc.interfaces.Diagnostic.WARNING =>
                                  l.DiagnosticSeverity.Warning
                                case dotty.tools.dotc.interfaces.Diagnostic.ERROR =>
                                  l.DiagnosticSeverity.Error
                                case _ =>
                                  l.DiagnosticSeverity.Information
                              },
                              diagnosticSource
                            )
                            Some(lspDiag)
                        }
                    }
                    // not stale: currentUserCode is the code that was type checked
                    emitDiagnostics(pc, targetId.module, diagUri, diags0, currentUserCode, logger0)
                  }
              }
            },
            module = targetId.module
          )
          setupPc(pc, PcAccessHooks(pc.compilerAccess))
          pc.preferSymbolSearch = PatchedSymbolIndex.millBuildPackagePattern.matches
          pc
        }.copy(adaptScala2Options = scalaVersion.startsWith("2."))
        val extraCp =
          if (scalaVersion.startsWith("2.")) Seq(scala3Library)
          else Nil
        (makeCompiler, extraCp)
      case Some(host) =>
        val makeCompiler = MakeCompiler { javaHome =>
          scribe.info(s"Using the Scala 2 presentation compiler host for Scala $scalaVersion")
          val pc0 = new RemotePresentationCompiler(
            host,
            javaHome,
            () => logger().consumer,
            targetId.module
          )
          setupPc(pc0, pc0)
          pc0
        }
        (makeCompiler, Nil)
    }
  }

  private def withKeyAndDefault[T](
    targetId: b.BuildTargetIdentifier,
    isCompletion: Boolean,
    debug: Boolean
  )(
    f: (PresentationCompilerKey, () => MtagsPresentationCompiler) => Option[T]
  ): Option[T] =
    bspData.scalaTarget(targetId).flatMap { scalaTarget =>
      val scalaVersion            = scalaTarget.scalaVersion
      val (mtags, extraClassPath) = resolve(scalaTarget.info.getId, scalaVersion)

      def default() = {
        scribe.info(
          s"Loading presentation compiler for Scala ${scalaTarget.scalaVersion}" +
            (if (isCompletion) " (completions)" else "")
        )
        ScalaLazyCompiler(
          scalaTarget,
          scalaVersion,
          mtags,
          javaHome,
          symbolSearch,
          completionItemPriority(),
          extraClassPath,
          workspace,
          ec,
          sh,
          config0,
          plugins,
          bspData,
          debug = debug,
          sourcepath = sourcepath
        )
      }
      val key =
        PresentationCompilerKey.ScalaBuildTarget(scalaTarget.info.getId)
      f(key, default)
    }

  /** Runs `f` with the cached presentation compiler of `targetId`, or with a fresh one if none is
    * cached
    *
    * A fresh compiler is shut down once the `Future` returned by `f` completes (not when `f`
    * returns, as `f` typically only starts requests on the compiler).
    */
  private def withUncachedCompiler[T](
    targetId: b.BuildTargetIdentifier,
    debug: Boolean
  )(f: PresentationCompiler => Future[T]): Option[Future[T]] =
    withKeyAndDefault(targetId, isCompletion = false, debug = debug) {
      case (key, getCompiler) =>
        val (out, shouldShutdown) = Option(jcache.get(key))
          .map((_, false))
          .getOrElse((getCompiler(), true))
        if (shouldShutdown)
          scribe.debug(s"starting uncached presentation compiler for $targetId")
        val compilerOpt = out.await
        compilerOpt.map { compiler =>
          if (shouldShutdown)
            PresentationCompilers.shutdownOnceDone(() => compiler.shutdown())(f(compiler))
          else
            f(compiler)
        }
    }

  private def withPCAndAdjustLsp[T](
    params: l.SelectionRangeParams
  )(
    fn: (PresentationCompiler, JList[Position]) => T
  ): Option[T] = {
    val path = params.getTextDocument.getUri.osPathFromUri
    loadCompiler(path).map { compiler =>
      val input = path
        .toInputFromBuffers(buffers)
        .copy(path = params.getTextDocument.getUri)

      val positions =
        params.getPositions.asScala.flatMap(_.toMeta(input)).asJava

      fn(compiler, positions)
    }
  }

  private def withPCAndAdjustLsp[T](
    params: l.TextDocumentPositionParams,
    isCompletion: Boolean = false
  )(
    fn: (PresentationCompiler, Position, AdjustLspData) => T
  ): Option[T] = {
    val path = params.getTextDocument.getUri.osPathFromUri
    loadCompiler(path, isCompletion = isCompletion).flatMap { compiler =>
      val (input, pos, adjust) = sourceAdjustments(
        new b.BuildTargetIdentifier(compilerTargetId(compiler)),
        params
      )
      pos
        .toMeta(input)
        .map(metaPos => fn(compiler, metaPos, adjust))
    }
  }

  private def withPCAndAdjustLsp[T](
    params: l.InlayHintParams
  )(
    fn: (PresentationCompiler, Position, AdjustLspData) => T
  ): Option[T] = {
    val path = params.getTextDocument.getUri.osPathFromUri
    loadCompiler(path).flatMap { compiler =>
      val (input, pos, adjust) =
        sourceAdjustments(new b.BuildTargetIdentifier(compilerTargetId(compiler)), params)
      pos
        .toMeta(input)
        .map(metaPos => fn(compiler, metaPos, adjust))
    }
  }

  private def withPCAndAdjustLsp[T](
    uri: String,
    range: l.Range,
    extractionPos: l.Position
  )(
    fn: (
      PresentationCompiler,
      Position,
      Position,
      AdjustLspData
    ) => T
  ): Option[T] = {
    val path = uri.osPathFromUri
    loadCompiler(path).flatMap { compiler =>
      val (input, adjustRequest, adjustResponse) =
        sourceAdjustments(new b.BuildTargetIdentifier(compilerTargetId(compiler)), uri)
      for {
        metaRange <- new l.Range(
          adjustRequest(range.getStart),
          adjustRequest(range.getEnd)
        ).toMeta(input)
        metaExtractionPos <- adjustRequest(extractionPos).toMeta(input)
      } yield fn(
        compiler,
        metaRange,
        metaExtractionPos,
        adjustResponse
      )
    }
  }

  private def compilerTargetId(pc: PresentationCompiler): String =
    pc match {
      case s: Scala3PresentationCompiler => s.module.targetId
      case r: RemotePresentationCompiler => r.module.targetId
      case j: JavaPresentationCompiler =>
        GlobalSymbolIndex.Module.fromString(j.buildTargetId).targetId
      case _ => "" // ???
    }

  private def withPCAndAdjustLsp[T](
    params: HoverExtParams
  )(
    fn: (
      PresentationCompiler,
      Position,
      AdjustLspData
    ) => T
  ): Option[T] = {

    val path = params.textDocument.getUri.osPathFromUri
    loadCompiler(path).flatMap { compiler =>
      val targetId = new b.BuildTargetIdentifier(compilerTargetId(compiler))
      if (params.range != null) {
        val (input, range, adjust) = sourceAdjustments(targetId, params)
        range.toMeta(input).map(fn(compiler, _, adjust))

      }
      else {
        val positionParams =
          new l.TextDocumentPositionParams(
            params.textDocument,
            params.getPosition
          )
        val (input, pos, adjust) = sourceAdjustments(targetId, positionParams)
        pos.toMeta(input).map(fn(compiler, _, adjust))
      }
    }
  }

  private def withPCAndAdjustLsp[T](
    params: l.TextDocumentIdentifier,
    targetId: b.BuildTargetIdentifier
  )(fn: (Input.VirtualFile, PresentationCompiler, AdjustLspData) => T): Option[T] =
    loadCompiler(targetId).map { compiler =>
      val (input, _, adjust) = sourceAdjustments(targetId, params.getUri)
      fn(input, compiler, adjust)
    }

  private def sourceAdjustments(
    targetId: b.BuildTargetIdentifier,
    params: l.TextDocumentPositionParams
  ): (Input.VirtualFile, l.Position, AdjustLspData) = {
    val (input, adjustRequest, adjustResponse) =
      sourceAdjustments(targetId, params.getTextDocument.getUri)
    (input, adjustRequest(params.getPosition), adjustResponse)
  }

  private def sourceAdjustments(
    targetId: b.BuildTargetIdentifier,
    params: l.InlayHintParams
  ): (Input.VirtualFile, l.Range, AdjustLspData) = {
    val (input, adjustRequest, adjustResponse) =
      sourceAdjustments(targetId, params.getTextDocument.getUri)
    val start    = params.getRange.getStart
    val end      = params.getRange.getEnd
    val newRange = new l.Range(adjustRequest(start), adjustRequest(end))
    (input, newRange, adjustResponse)
  }

  private def sourceAdjustments(
    targetId: b.BuildTargetIdentifier,
    params: HoverExtParams
  ): (Input.VirtualFile, l.Range, AdjustLspData) = {
    val (input, adjustRequest, adjustResponse) =
      sourceAdjustments(targetId, params.textDocument.getUri)
    val start    = params.range.getStart
    val end      = params.range.getEnd
    val newRange = new l.Range(adjustRequest(start), adjustRequest(end))
    (input, newRange, adjustResponse)
  }

  private def sourceAdjustments(
    target: b.BuildTargetIdentifier,
    uri: String
  ): (Input.VirtualFile, l.Position => l.Position, AdjustLspData) =
    sourceMapper.pcMapping(target, uri.osPathFromUri)

  def semanticdbTextDocument(
    source: os.Path,
    text: String,
    targetId: b.BuildTargetIdentifier
  ): s.TextDocument = {
    val pc = loadCompiler(targetId).getOrElse {
      sys.error(s"Got no compiler for target ${targetId.getUri}")
    }

    val (prependedLinesSize, modifiedText) =
      Option
        .when(source.isSbt)(
          bspData.sbtAutoImports(source)
        )
        .flatten
        .map(imports => (imports.size, SbtBuildTool.prependAutoImports(text, imports)))
        .getOrElse((0, text))

    // NOTE(olafur): it's unfortunate that we block on `semanticdbTextDocument`
    // here but to avoid it we would need to refactor the `Semanticdbs` trait,
    // which requires more effort than it's worth.
    val params = new CompilerVirtualFileParams(
      source.toNIO.toUri,
      modifiedText,
      token = EmptyCancelToken,
      outlineFiles = outlineFilesProvider.getOutlineFiles(pc.buildTargetId())
    )
    val bytes = pc
      .semanticdbTextDocument(params)
      .get(config0.timeoutDelay, config0.timeoutUnit)
    val textDocument = {
      val doc = s.TextDocument.parseFrom(bytes)
      if (doc.text.isEmpty()) doc.withText(text)
      else doc
    }
    if (prependedLinesSize > 0)
      cleanupAutoImports(textDocument, text, prependedLinesSize)
    else textDocument
  }

  private def cleanupAutoImports(
    document: s.TextDocument,
    originalText: String,
    linesSize: Int
  ): s.TextDocument = {

    def adjustRange(range: s.Range): Option[s.Range] = {
      val nextStartLine = range.startLine - linesSize
      val nextEndLine   = range.endLine - linesSize
      if (nextEndLine >= 0) {
        val nextRange = range.copy(
          startLine = nextStartLine,
          endLine = nextEndLine
        )
        Some(nextRange)
      }
      else None
    }

    val adjustedOccurences =
      document.occurrences.flatMap { occurence =>
        occurence.range
          .flatMap(adjustRange)
          .map(r => occurence.copy(range = Some(r)))
      }

    val adjustedDiagnostic =
      document.diagnostics.flatMap { diagnostic =>
        diagnostic.range
          .flatMap(adjustRange)
          .map(r => diagnostic.copy(range = Some(r)))
      }

    val adjustedSynthetic =
      document.synthetics.flatMap { synthetic =>
        synthetic.range
          .flatMap(adjustRange)
          .map(r => synthetic.copy(range = Some(r)))
      }

    s.TextDocument(
      schema = document.schema,
      uri = document.uri,
      text = originalText,
      md5 = MD5.compute(originalText),
      language = document.language,
      symbols = document.symbols,
      occurrences = adjustedOccurences,
      diagnostics = adjustedDiagnostic,
      synthetics = adjustedSynthetic
    )
  }

  def asJson: PresentationCompilers.AsJson =
    PresentationCompilers.AsJson(
      interactiveCompilersStatuses = interactiveCompilersStatuses.asScala.toMap.map {
        case (k, v) =>
          (k.toString, v)
      },
      debug = debug,
      symbolSearch = symbolSearch.asJson,
      compilerPlugins = plugins.asJson,
      outlineFilesProvider = outlineFilesProvider.asJson,
      cache = jcache.asScala.toMap.map {
        case (k, v) =>
          (k.asString, v.asJson)
      },
      completionCache = jCompletionCache.asScala.toMap.map {
        case (k, v) =>
          (k.asString, v.asJson)
      }
    )
}

object PresentationCompilers {

  /** Runs `f`, then calls `shutdown` once the `Future` it returns completes (or right away if `f`
    * throws)
    */
  private[pc] def shutdownOnceDone[T](shutdown: () => Unit)(f: => Future[T])(using
    ec: ExecutionContext
  ): Future[T] = {
    val result =
      try f
      catch {
        case NonFatal(e) =>
          Future.failed(e)
      }
    result.andThen(_ => shutdown())
  }

  sealed trait PresentationCompilerKey {
    def asString: String
  }
  object PresentationCompilerKey {
    final case class ScalaBuildTarget(id: b.BuildTargetIdentifier) extends PresentationCompilerKey {
      def asString = s"Scala(${id.getUri})"
    }
    final case class JavaBuildTarget(id: b.BuildTargetIdentifier) extends PresentationCompilerKey {
      def asString = s"Java(${id.getUri})"
    }
  }

  def noopCompiler: PresentationCompiler =
    new PresentationCompiler {
      def autoImports(
        x$1: String,
        x$2: scala.meta.pc.OffsetParams,
        x$3: java.lang.Boolean
      ): CompletableFuture[JList[scala.meta.pc.AutoImportsResult]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def compile(
        params: scala.meta.pc.VirtualFileParams
      ): CompletableFuture[CompileResult] =
        CompletableFuture.completedFuture(
          new CompileResult {
            def diagnostics: JList[String] = Nil.asJava
            def fullTree: String           = ""
          }
        )
      def complete(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[l.CompletionList] =
        CompletableFuture.completedFuture(new l.CompletionList)
      def completionItemResolve(
        x$1: l.CompletionItem,
        x$2: String
      ): CompletableFuture[l.CompletionItem] =
        CompletableFuture.completedFuture(new l.CompletionItem(""))
      def convertToNamedArguments(
        params: scala.meta.pc.OffsetParams,
        x$2: JList[Integer]
      ): CompletableFuture[JList[l.TextEdit]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def definition(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[scala.meta.pc.DefinitionResult] =
        CompletableFuture.completedFuture(
          new scala.meta.pc.DefinitionResult {
            def symbol: String               = ""
            def locations: JList[l.Location] = Nil.asJava
          }
        )
      def didChange(
        params: scala.meta.pc.VirtualFileParams
      ): CompletableFuture[JList[l.Diagnostic]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def documentHighlight(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[JList[l.DocumentHighlight]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def extractMethod(
        params: scala.meta.pc.RangeParams,
        x$2: scala.meta.pc.OffsetParams
      ): CompletableFuture[JList[l.TextEdit]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def getTasty(x$1: java.net.URI, x$2: Boolean): CompletableFuture[String] =
        CompletableFuture.completedFuture("")
      def hover(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[Optional[scala.meta.pc.HoverSignature]] =
        CompletableFuture.completedFuture(Optional.empty())
      def implementAbstractMembers(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[JList[l.TextEdit]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def insertInferredType(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[JList[l.TextEdit]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def prepareRename(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[Optional[l.Range]] =
        CompletableFuture.completedFuture(Optional.empty())
      def rename(
        params: scala.meta.pc.OffsetParams,
        x$2: String
      ): CompletableFuture[JList[l.TextEdit]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def selectionRange(
        params: JList[scala.meta.pc.OffsetParams]
      ): CompletableFuture[JList[l.SelectionRange]] =
        CompletableFuture.completedFuture(Nil.asJava)
      def semanticdbTextDocument(
        x$1: java.net.URI,
        x$2: String
      ): CompletableFuture[Array[Byte]] =
        CompletableFuture.completedFuture(Array.emptyByteArray)
      def signatureHelp(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[l.SignatureHelp] =
        CompletableFuture.completedFuture(new l.SignatureHelp)
      def typeDefinition(
        params: scala.meta.pc.OffsetParams
      ): CompletableFuture[scala.meta.pc.DefinitionResult] =
        CompletableFuture.completedFuture(
          new scala.meta.pc.DefinitionResult {
            def symbol: String               = ""
            def locations: JList[l.Location] = Nil.asJava
          }
        )

      def diagnosticsForDebuggingPurposes(): JList[String] = Nil.asJava
      def didClose(x$1: java.net.URI): Unit                = ()
      def isLoaded(): Boolean                              = true
      def shutdown(): Unit                                 = ()
      def restart(): Unit                                  = ()
      def scalaVersion(): String                           = ""

      def newInstance(
        x$1: String,
        x$2: JList[java.nio.file.Path],
        x$3: JList[String]
      ): scala.meta.pc.PresentationCompiler =
        this
      def withConfiguration(
        x$1: scala.meta.pc.PresentationCompilerConfig
      ): scala.meta.pc.PresentationCompiler =
        this
      def withExecutorService(
        x$1: java.util.concurrent.ExecutorService
      ): scala.meta.pc.PresentationCompiler =
        this
      def withScheduledExecutorService(
        x$1: java.util.concurrent.ScheduledExecutorService
      ): scala.meta.pc.PresentationCompiler =
        this
      def withSearch(
        x$1: scala.meta.pc.SymbolSearch
      ): scala.meta.pc.PresentationCompiler =
        this
      def withWorkspace(x$1: java.nio.file.Path): scala.meta.pc.PresentationCompiler =
        this
    }

  private object InlayHintCompat {
    // for compatibility with old inlay hint data
    def maybeFixInlayHintData(hint: l.InlayHint, uri: String): Unit =
      if (hint.getData.isInstanceOf[Array[?]])
        try {
          val labelParts = hint
            .getData
            .asInstanceOf[Array[Any]]
            .map {
              case data: l.Position => Right(data)
              case data: String     => Left(data)
            }
            .toList
          hint.setData(InlayHints.toData(uri, labelParts))
        }
        catch {
          case e: Exception =>
            scribe.warn(s"Failed to fix inlay hint data: $e")
        }
  }

  sealed trait MtagsPresentationCompiler {
    def compilerOpt: Option[PresentationCompiler]
    def await: Option[PresentationCompiler]
    def shutdown(): Unit

    def asJson: RawJson
  }

  trait LazyCompiler extends MtagsPresentationCompiler {

    protected def workspace: os.Path
    protected implicit def ec: ExecutionContextExecutorService
    protected def sh: ScheduledExecutorService
    protected def config0: PresentationCompilerConfig

    protected def bspData: BspData
    def buildTargetId: b.BuildTargetIdentifier
    protected def newCompiler(classpath: Seq[java.nio.file.Path]): PresentationCompiler

    protected val presentationCompilerRef = new AtomicReference[PresentationCompiler]

    protected val presentationCompilerFuture: Future[PresentationCompiler] =
      bspData
        .targetClasspath(buildTargetId)
        .getOrElse(Future.successful(Nil))
        .map { classpath =>
          // set wasResolved to avoid races on timeout below
          val classpathSeq = classpath.toAbsoluteClasspath.map(_.toNIO).toSeq
          val result       = newCompiler(classpathSeq)
          // Request finished, we can remove and shut down the fallback
          Option(presentationCompilerRef.getAndSet(result))
            .foreach(_.shutdown())
          result
        }

    def compilerOpt: Option[PresentationCompiler] =
      Option(presentationCompilerRef.get())

    def await: Option[PresentationCompiler] = {
      val pc = presentationCompilerRef.get()
      if (pc == null) {
        val result =
          try
            Some {
              Await.result(
                presentationCompilerFuture,
                Duration(config0.timeoutDelay, config0.timeoutUnit)
              )
            }
          catch {
            case _: TimeoutException =>
              scribe.warn(
                "Did not get information about classpath in time, no presentation compiler for now"
              )
              None
          }
        result
      }
      else
        Some(pc)
    }

    def shutdown(): Unit = {
      presentationCompilerFuture.onComplete {
        case Success(value) => value.shutdown()
        case _              =>
      }
      Option(presentationCompilerRef.get()).foreach(_.shutdown())
    }
  }

  case class ScalaLazyCompiler(
    scalaTarget: ScalaTarget,
    scalaVersion: String,
    makeCompiler: MakeCompiler,
    javaHome: os.Path,
    search: SymbolSearch,
    referenceCounter: CompletionItemPriority,
    additionalClasspath: Seq[os.Path] = Nil,
    workspace: os.Path,
    ec: ExecutionContextExecutorService,
    sh: ScheduledExecutorService,
    config0: PresentationCompilerConfig,
    plugins: CompilerPlugins,
    bspData: BspData,
    debug: Boolean,
    sourcepath: Option[SourcepathMode] = None
  ) extends LazyCompiler {

    def buildTargetId: b.BuildTargetIdentifier = scalaTarget.id

    protected def newCompiler(classpath: Seq[java.nio.file.Path]): PresentationCompiler = {
      // Mill (>= 1.3) passes `-Ymagic-offset-header:…` so that the compiler maps positions in
      // the sources it generates out of build files back to the build files. We map positions
      // between the two ourselves (see MillWrappedSources), so the compiler mustn't do it too.
      val options = enrichWithReleaseOption(scalaTarget, makeCompiler.adaptScala2Options)
        .filter(!_.startsWith("-Ymagic-offset-header"))
      // Best Effort option `-Ybest-effort` is useless for PC,
      // and it may unnecesarily dump semanticdb and tasty files
      val bestEffortOpt  = "-Ybest-effort"
      val withBetastyOpt = "-Ywith-best-effort-tasty"
      val nonBestEffortOptions =
        if (scalaTarget.isBestEffort)
          options
            .filter(_ != bestEffortOpt)
            .filter(_ != withBetastyOpt) :+ withBetastyOpt
        else options

      val bestEffortDirs = scalaTarget.info
        .getDependencies
        .asScala
        .flatMap { buildId =>
          if (scalaTarget.isBestEffort)
            bspData.scalaTarget(buildId).map(_.bestEffortPath)
          else None
        }
        .toSeq
      val selfBestEffortDir =
        if (scalaTarget.isBestEffort) Seq(scalaTarget.bestEffortPath)
        else Seq.empty

      val sourcepathOpt = sourcepath.map(Sourcepath(_, bspData, buildTargetId))
      val fullClasspath = sourcepathOpt match {
        case None =>
          classpath.map(os.Path(_)) ++ additionalClasspath ++ bestEffortDirs ++ selfBestEffortDir
        case Some(sp) =>
          // The workspace's own modules are read from their sources: their class directories go,
          // and so do the best-effort ones, which are built output too
          val drop = sp.classDirectories.toSet
          scribe.info(
            s"Source path for ${scalaTarget.displayName} (${sp.mode.id}): " +
              sp.sources.mkString(", ")
          )
          scribe.info(
            s"Dropping class directories from ${scalaTarget.displayName} class path: " +
              sp.classDirectories.mkString(", ")
          )
          classpath.map(os.Path(_)).filterNot(drop) ++ additionalClasspath
      }

      fromMtags(
        makeCompiler,
        nonBestEffortOptions,
        fullClasspath,
        javaHome,
        buildTargetId.module,
        search,
        referenceCounter,
        workspace,
        ec,
        sh,
        config0,
        plugins,
        debug = debug,
        sourcepath = sourcepathOpt
      )
        .withBuildTargetName(scalaTarget.displayName)
    }

    def asJson: RawJson = {
      val refValue = presentationCompilerRef.get()
      val helper = ScalaLazyCompiler.AsJson(
        additionalClasspath = additionalClasspath,
        ref = Option(refValue).map {
          case pc: Scala3PresentationCompiler => ScalaLazyCompiler.pcAsJson(pc)
          case _: RemotePresentationCompiler  => ScalaLazyCompiler.PcAsJson()
          case other                          => sys.error(s"Unsupported PC type: $other")
        },
        future = presentationCompilerFuture.value match {
          case None                                => "[on-going]"
          case Some(Failure(ex))                   => s"Failed: $ex"
          case Some(Success(pc)) if pc eq refValue => "[same as ref]"
          case Some(Success(pc))                   => s"$pc (ref: $refValue)"
        }
      )
      RawJson(writeToArrayReentrant(helper))
    }
  }

  object ScalaLazyCompiler {
    final case class AsJson(
      additionalClasspath: Seq[os.Path],
      ref: Option[PcAsJson],
      future: String
    )
    final case class PcAsJson()
    def pcAsJson(pc: Scala3PresentationCompiler): PcAsJson =
      PcAsJson()
    given JsonValueCodec[AsJson] =
      JsonCodecMaker.make
  }

  case class JavaLazyCompiler(
    javaFileManager: () => JavaFileManager,
    module: GlobalSymbolIndex.Module,
    search: SymbolSearch,
    completionItemPriority: CompletionItemPriority,
    javaUserLoggerMaker: java.util.function.Function[String, java.util.function.Consumer[String]],
    workspace: os.Path,
    ec: ExecutionContextExecutorService,
    sh: ScheduledExecutorService,
    config0: PresentationCompilerConfig,
    bspData: BspData,
    languageClient: PlasmonLanguageClient
  ) extends LazyCompiler {

    def buildTargetId: b.BuildTargetIdentifier =
      module match {
        case t: GlobalSymbolIndex.BuildTarget =>
          new b.BuildTargetIdentifier(t.targetId)
        case _: GlobalSymbolIndex.Standalone =>
          ???
      }

    protected def newCompiler(classpath: Seq[java.nio.file.Path]): PresentationCompiler = {
      val idSuffix   = BspUtil.targetShortId(bspData, buildTargetId)
      val nameSuffix = BspUtil.targetShortId(bspData, buildTargetId)
      val id         = s"interactive-java-$idSuffix"
      val label      = s"Interactive Java $nameSuffix"

      def progress(reqId: String, name: String, done: Boolean): Unit =
        languageClient.progress(
          PlasmonLanguageClient.ProgressDetails(
            id,
            label,
            reqId,
            name,
            done = done,
            progress = null
          )
        )

      val pc = JavaPresentationCompiler(
        javaUserLoggerMaker(module.targetId),
        buildTargetId = module.asString,
        ec = ec,
        javaFileManagerFactory = (_, _) => javaFileManager(),
        embedded = new PlasmonEmbeddedClient(workspace, module.asString)
      )
      val configured =
        configure(pc, search, completionItemPriority, workspace, ec, sh, config0)
          .newInstance(
            module.asString,
            classpath.asJava,
            Nil.asJava
          )
      configured match {
        case j: HasCompilerAccess =>
          j.compilerAccess.beforeAccess((reqId, name, _) => progress(reqId, name, done = false))
          j.compilerAccess.afterAccess((reqId, name, _) => progress(reqId, name, done = true))
        case _ =>
      }
      configured
    }

    def asJson: RawJson = {
      val helper = JavaLazyCompiler.AsJson(
        ref = Option(presentationCompilerRef.get()).map(_.toString),
        future = presentationCompilerFuture.value match {
          case None              => "[on-going]"
          case Some(Failure(ex)) => s"Failed: $ex"
          case Some(Success(pc)) => pc.toString
        }
      )
      RawJson(writeToArrayReentrant(helper))
    }
  }

  object JavaLazyCompiler {
    final case class AsJson(
      ref: Option[String],
      future: String
    )
    given JsonValueCodec[AsJson] =
      JsonCodecMaker.make
  }

  private def fromMtags(
    makeCompiler: MakeCompiler,
    options: Seq[String],
    classpathSeq: Seq[os.Path],
    javaHome: os.Path,
    module: GlobalSymbolIndex.Module,
    symbolSearch: SymbolSearch,
    referenceCounter: CompletionItemPriority,
    workspace: os.Path,
    ec: ExecutorService,
    sh: ScheduledExecutorService,
    config0: PresentationCompilerConfig,
    plugins: CompilerPlugins,
    debug: Boolean,
    sourcepath: Option[Sourcepath] = None
  ): PresentationCompiler = {
    val pc              = makeCompiler.createCompiler(javaHome)
    val filteredOptions = plugins.filterSupportedOptions(options)
    val sourcepathOptions = sourcepath.toList.filter(_.sources.nonEmpty).flatMap { sp =>
      List("-sourcepath", sp.sources.mkString(java.io.File.pathSeparator))
    }
    val allOptions =
      ((if (debug) log(workspace) else Nil) ++ filteredOptions ++ sourcepathOptions).asJava
    val configured = configure(pc, symbolSearch, referenceCounter, workspace, ec, sh, config0)
    sourcepath match {
      case Some(sp) if sp.mode == SourcepathMode.Logical =>
        // The supplier is what gets the package structure of those sources pre-computed and
        // handed to the compiler, alongside -Ylogical-package-loading
        configured.newInstance(
          module.asString,
          classpathSeq.map(_.toNIO).asJava,
          allOptions,
          () => sp.sources.map(_.toNIO).asJava
        )
      case _ =>
        configured.newInstance(
          module.asString,
          classpathSeq.map(_.toNIO).asJava,
          allOptions
        )
    }
  }

  private def configure(
    pc: PresentationCompiler,
    search: SymbolSearch,
    completionItemPriority: CompletionItemPriority,
    workspace: os.Path,
    ec: ExecutorService,
    sh: ScheduledExecutorService,
    config0: PresentationCompilerConfig
  ): PresentationCompiler =
    pc.withSearch(search)
      .withExecutorService(ec)
      .withCompletionItemPriority(completionItemPriority)
      .withWorkspace(workspace.toNIO)
      .withScheduledExecutorService(sh)
      .withReportsLoggerLevel("debug")
      .withReportContext(NopReportContext)
      .withConfiguration(config0)

  def logDest(workspace: os.Path): os.Path =
    workspace / Directories.state / "pc.log"

  private def log(workspace: os.Path): List[String] = {
    val logDest0 = logDest(workspace)
    os.makeDir.all(logDest0 / os.up)
    List(
      "-Ypresentation-debug",
      "-Ypresentation-verbose",
      "-Ypresentation-log",
      logDest0.toString
    )
  }

  private def enrichWithReleaseOption(scalaTarget: ScalaTarget, adaptScala2Options: Boolean) = {
    val isScala2 = adaptScala2Options && scalaTarget.scalaInfo.getScalaVersion.startsWith("2.")

    // Try to adapt Scala 2 options to Scala 3, so that the compiler
    // doesn't error out

    var options = scalaTarget.scalac.getOptions.asScala.toSeq.flatMap {
      case opt if opt.startsWith("-release:") =>
        val opt0 = opt.stripPrefix("-release:").toIntOption match {
          case Some(n) if n < 17 => "-release:17"
          case _                 => opt
        }
        Seq(opt0)
      case "-language:_" if isScala2 =>
        // -language:_ not supported any more with Scala 3
        // implicitConversions should be the only non-enabled by default in Scala 3
        // that Scala 2 users should want
        Seq("-language:implicitConversions")
      case opt if opt.startsWith("-language:") && isScala2 =>
        val features = opt.stripPrefix("-language:").split(',')
        if (features.contains("implicitConversions")) Seq("-language:implicitConversions")
        else Nil
      case "-Wunused" if isScala2 =>
        Seq("-Wunused:all")
      case opt if opt.startsWith("-Xplugin:") && isScala2 =>
        // FIXME Log that we drop those options
        // No need to pass Scala 2 plugins to Scala 3 compiler
        Nil
      case opt if opt.startsWith("-Xlint:") && isScala2 =>
        // FIXME Log that we drop those options
        Nil
      case "-Wdead-code" | "-Wextra-implicit" | "-Wnumeric-widen" | "-Xsource:3" | "-Yrangepos"
          if isScala2 =>
        // FIXME Log that we drop those options
        Nil
      case opt => Seq(opt)
    }

    val releaseIndices = options.zipWithIndex.collect {
      case ("--release" | "-release", idx) => idx
    }
    for (releaseIdx <- releaseIndices if releaseIdx >= 0 && releaseIdx + 1 < options.length)
      options(releaseIdx + 1).toIntOption match {
        case Some(n) if n < 17 =>
          options = options.take(releaseIdx + 1) ++
            Seq("17") ++
            options.drop(releaseIdx + 2)
        case _ =>
      }

    options
  }

  final case class AsJson(
    interactiveCompilersStatuses: Map[String, Seq[(String, String)]],
    debug: Boolean,
    symbolSearch: SymbolSearchImpl.AsJson,
    compilerPlugins: CompilerPlugins.AsJson,
    outlineFilesProvider: OutlineFilesProvider.AsJson,
    cache: Map[String, RawJson],
    completionCache: Map[String, RawJson]
  )

  given JsonValueCodec[AsJson] =
    JsonCodecMaker.make
}
