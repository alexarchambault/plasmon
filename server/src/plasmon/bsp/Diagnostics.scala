// Originally based on https://github.com/scalameta/metals/blob/2a6f8a437a1ce7c44140673edfe34bb74dfd33be/metals/src/main/scala/scala/meta/internal/metals/Diagnostics.scala#L352 or an earlier version of that file

package plasmon.bsp

import ch.epfl.scala.bsp4j as b
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import com.google.gson.{Gson, JsonElement, JsonObject}
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.services.LanguageClient
import plasmon.PlasmonEnrichments.*
import plasmon.ide.{Buffers, TokenEditDistance, Trees}
import plasmon.render.JsonCodecs.given

import java.util.{ArrayList, Collections, LinkedList, Queue as JQueue}
import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicReference

import scala.collection.mutable
import scala.collection.concurrent.TrieMap
import scala.jdk.CollectionConverters.*
import scala.meta.inputs.Input
import scala.meta.internal.metals.PositionSyntax.*
import scala.meta.internal.mtags.GlobalSymbolIndex
import scala.util.Try

/** (Original Metals doc) Converts diagnostics from the build server and Scalameta parser into LSP
  * diagnostics.
  *
  * BSP diagnostics have different semantics from LSP diagnostics with regards to how they are
  * published. BSP diagnostics can be accumulated when `reset=false`, meaning the client (Metals) is
  * responsible for aggregating multiple `build/publishDiagnostics` notifications into a single
  * `textDocument/publishDiagnostics` notification.
  *
  * Another challenge is to consolidate syntax errors on every keystroke with type errors on batch
  * compile because positions get stale in batch compile errors as you type new syntax errors. To
  * solve this problem we use token edit distance the same way we support goto definition in stale
  * buffers.
  */
private final class Diagnostics(
  buffers: Buffers,
  languageClient: LanguageClient,
  trees: Trees,
  private var defaultSource: String
) extends AutoCloseable {
  import Diagnostics.*

  val diagnostics         = TrieMap.empty[os.Path, JQueue[(GlobalSymbolIndex.Module, l.Diagnostic)]]
  private val syntaxError = TrieMap.empty[os.Path, Seq[(GlobalSymbolIndex.Module, l.Diagnostic)]]
  val pcDiagnostics       = TrieMap.empty[os.Path, Seq[(GlobalSymbolIndex.Module, l.Diagnostic)]]
  private val snapshots   = TrieMap.empty[os.Path, Input.VirtualFile]

  /** Code that the syntax errors and the presentation compiler diagnostics of files are about
    *
    * Files keep changing after these get computed (users keep typing), and they get published again
    * each time, like other diagnostics: those about code that changed since then shouldn't be, or
    * should point to where that code is now.
    */
  private val syntaxErrorSnapshots   = TrieMap.empty[os.Path, Input.VirtualFile]
  private val pcDiagnosticsSnapshots = TrieMap.empty[os.Path, Input.VirtualFile]
  private val lastPublished          = new AtomicReference[os.Path]
  private val diagnosticsBuffer =
    new ConcurrentLinkedQueue[(GlobalSymbolIndex.Module, os.Path)]
  private var enabledTypes: Set[Type] = Set(Type.Compilation, Type.Syntax)

  def setDefaultSource(name: String): Unit = {
    defaultSource = name
  }

  def diagnosticTypes: Set[Type] = enabledTypes
  def setTypes(types: Set[Type]): Unit = {
    val changed = enabledTypes != types
    if (changed) {
      enabledTypes = types
      for (path <- diagnostics.keySet ++ syntaxError.keySet ++ pcDiagnostics.keySet)
        publishDiagnostics(path, None)
    }
  }

  /** The code diagnostics are about: `code` if it's known, else what's in the buffer */
  private def snapshotOf(path: os.Path, code: Option[String]): Input.VirtualFile =
    code match {
      case Some(code0) => Input.VirtualFile(path.toNIO.toUri.toASCIIString, code0)
      case None        => path.toInputFromBuffers(buffers)
    }

  /** @param code
    *   the code that was parsed, if known (the buffer may have changed since then)
    */
  def onSyntaxError(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    diags: List[l.Diagnostic],
    code: Option[String] = None
  ): Unit =
    if (diags.isEmpty) {
      syntaxErrorSnapshots.remove(path)
      if (syntaxError.remove(path).exists(_.exists(_._1 == module)))
        publishDiagnostics(path, Some(Type.Syntax)) // Remove old syntax error
    }
    else {
      syntaxErrorSnapshots(path) = snapshotOf(path, code)
      syntaxError(path) = diags.map((module, _))
      publishDiagnostics(path, Some(Type.Syntax))
    }

  /** @param code
    *   the code that was type checked, if known (the buffer may have changed since then)
    */
  def onPcDiagnostics(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    diags: Seq[l.Diagnostic],
    code: Option[String] = None
  ): Unit =
    if (diags.isEmpty) {
      pcDiagnosticsSnapshots.remove(path)
      if (pcDiagnostics.remove(path).exists(_.exists(_._1 == module)))
        publishDiagnostics(path, Some(Type.PresentationCompiler))
    }
    else {
      pcDiagnosticsSnapshots(path) = snapshotOf(path, code)
      pcDiagnostics(path) = diags.map((module, _))
      publishDiagnostics(path, Some(Type.PresentationCompiler))
    }

  def onClose(module: GlobalSymbolIndex.Module, path: os.Path): Unit =
    if (
      syntaxError.remove(path).exists(
        _.exists(_._1 == module)
      ) || pcDiagnostics.remove(path).exists(_.exists(_._1 == module))
    )
      publishDiagnostics(path, None) // Remove old syntax error

  def didDelete(path: os.Path): Unit = {
    diagnostics.remove(path)
    syntaxError.remove(path)
    syntaxErrorSnapshots.remove(path)
    pcDiagnostics.remove(path)
    pcDiagnosticsSnapshots.remove(path)
    languageClient.publishDiagnostics(
      new l.PublishDiagnosticsParams(
        path.toNIO.toUri.toASCIIString,
        Collections.emptyList()
      )
    )
  }

  def diagDidChange(path: os.Path): Unit =
    publishDiagnostics(path, None)

  def onBuildPublishDiagnostics(params: b.PublishDiagnosticsParams): Unit = {
    val diagnostics0 = params.getDiagnostics.asScala
      .toSeq
      .map { diag =>
        val diag0 = diag.toLsp
        if (diag0.getSource == null)
          diag0.setSource(defaultSource)
        diag0
      }
    val published =
      Try(params.getTextDocument.getUri.osPathFromUri).toOption.filter(os.isFile) match {
        case Some(path) =>
          val module = GlobalSymbolIndex.BuildTarget(params.getBuildTarget.getUri)
          onPublishDiagnostics(
            module,
            path,
            diagnostics0,
            params.getReset
          )
          true
        case None =>
          false
      }

    if (!published) {
      scribe.warn(
        s"Invalid text document uri received from build server: ${params.getTextDocument.getUri}"
      )
      for (diag <- diagnostics0)
        scribe.info(s"BSP server: ${diag.getMessage}")
    }
  }

  private def onPublishDiagnostics(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    diagnostics0: Seq[l.Diagnostic],
    isReset: Boolean
  ): Unit = {
    val isSamePathAsLastDiagnostic = path == lastPublished.get()
    lastPublished.set(path)
    val queue = diagnostics.getOrElseUpdate(
      path,
      new ConcurrentLinkedQueue[(GlobalSymbolIndex.Module, l.Diagnostic)]
    )
    if (isReset) {
      queue.clear()
      snapshots.remove(path)
    }
    if (queue.isEmpty && !diagnostics0.isEmpty)
      snapshots(path) = path.toInput
    diagnostics0.foreach(diagnostic => queue.add((module, diagnostic)))

    // NOTE(olafur): we buffer up several diagnostics for the same path before forwarding
    // them to the editor client. Without buffering, we risk publishing an exponential number
    // notifications for a file with N number of diagnostics:
    // Notification 1: [1]
    // Notification 2: [1, 2]
    // Notification 3: [1, 2, 3]
    // Notification N: [1, ..., N]
    if (isReset || !isSamePathAsLastDiagnostic) {
      publishDiagnosticsBuffer()
      publishDiagnostics(path, queue)
    }
    else
      diagnosticsBuffer.add((module, path))
  }

  private def publishDiagnostics(path: os.Path, changedTypeOpt: Option[Type]): Unit =
    if (changedTypeOpt.forall(enabledTypes.contains))
      publishDiagnostics(
        path,
        diagnostics.getOrElse(path, new LinkedList[(GlobalSymbolIndex.Module, l.Diagnostic)])
      )

  private def publishDiagnostics(
    path: os.Path,
    queue: JQueue[(GlobalSymbolIndex.Module, l.Diagnostic)]
  ): Unit =
    if (os.isFile(path)) {
      val uri = path.toNIO.toUri.toASCIIString
      // The diagnostics are about that content, which the version we send along tells clients:
      // they can tell diagnostics about former versions apart (those of a client that sent us
      // a new version meanwhile)
      val (current, versionOpt) = buffers.getWithVersion(path) match {
        case Some((text, versionOpt0)) => (Input.VirtualFile(uri, text), versionOpt0)
        case None                      => (path.toInput, None)
      }
      val all =
        new ArrayList[l.Diagnostic]((if (enabledTypes(Type.Compilation)) queue.size() else 0) + 1)
      if (enabledTypes(Type.Compilation))
        for {
          (module0, diagnostic) <- queue.asScala
          freshDiagnostic       <- toFreshDiagnostic(module0, path, diagnostic)
        }
          all.add(freshDiagnostic)
      // Syntax errors about former code are moved to where their code is now, or dropped if
      // that code changed. The parser runs again right after changes, and reports those of the
      // current code soon, but dropping them all meanwhile would make them blink while users type.
      if (enabledTypes(Type.Syntax))
        for {
          (module0, d0) <- syntaxError.getOrElse(path, Nil)
          d <- syntaxErrorSnapshots.get(path) match {
            case Some(snapshot) if snapshot != current =>
              toFreshDiagnostic(module0, d0, snapshot, current, fallbackToNearest = false)
            case _ =>
              Some(d0)
          }
          // De-duplicate only the most common and basic syntax errors.
          isSameMessage = all.asScala.exists(diag =>
            diag.getRange == d.getRange && diag.getMessage == d.getMessage
          )
          isDuplicate =
            d.getMessage.asScala.fold(
              identity,
              _.getValue
            ).replace("`", "").startsWith("identifier expected but") &&
              all.asScala.exists { other =>
                other.getMessage
                  .asScala
                  .fold(identity, _.getValue)
                  .replace("`", "")
                  .startsWith("identifier expected") &&
                other.getRange.getStart == d.getRange.getStart
              }
          if !isDuplicate && !isSameMessage
        }
          all.add(d)
      if (enabledTypes(Type.PresentationCompiler))
        for {
          (module0, d) <- pcDiagnostics.getOrElse(path, Nil)
          d0 <- pcDiagnosticsSnapshots.get(path) match {
            case Some(snapshot) if snapshot != current =>
              // the presentation compiler is going to type check the current code too (see
              // PcDiagnostics), meanwhile we keep its diagnostics about code that didn't change
              toFreshDiagnostic(module0, d, snapshot, current, fallbackToNearest = false)
            case _ =>
              Some(d)
          }
        }
          all.add(d0)
      scribe.info(s"uri=$uri")
      scribe.info(s"all=${all.asScala.toVector}")
      val params = new l.PublishDiagnosticsParams(uri, all)
      for (version <- versionOpt)
        params.setVersion(version)
      languageClient.publishDiagnostics(params)
    }
    else
      didDelete(path)

  private def publishDiagnosticsBuffer(): Unit =
    for ((_, path) <- clearDiagnosticsBuffer())
      publishDiagnostics(path, Some(Type.Compilation))

  /** Publishes the diagnostics still held in the buffer
    *
    * `reset=false` diagnostics for the same file as the previous notification are buffered, and
    * only published when a later notification comes for another file or with `reset=true`. To be
    * called when a build task finishes, so that the diagnostics of the last file of a compilation
    * don't stay buffered forever.
    */
  def onFinishCompile(): Unit =
    publishDiagnosticsBuffer()

  // Adjust positions for type errors for changes in the open buffer.
  // Only needed when merging syntax errors with type errors.
  def toFreshDiagnostic(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    d: l.Diagnostic
  ): Option[l.Diagnostic] = {
    val current = path.toInputFromBuffers(buffers)
    toFreshDiagnostic(
      module,
      d,
      snapshots.getOrElse(path, current),
      current,
      fallbackToNearest = true
    )
  }

  /** Adjusts the position of a diagnostic about `snapshot`, to `current`, a later version of it
    *
    * @param fallbackToNearest
    *   whether to point to the nearest code when the code of the diagnostic changed, rather than
    *   dropping it
    */
  private def toFreshDiagnostic(
    module: GlobalSymbolIndex.Module,
    d: l.Diagnostic,
    snapshot: Input.VirtualFile,
    current: Input.VirtualFile,
    fallbackToNearest: Boolean
  ): Option[l.Diagnostic] =
    TokenEditDistance(module, snapshot, current, trees) match {
      case Right(edit) =>
        val result = edit
          .toRevised(
            range = d.getRange,
            adjustWithinToken = shouldAdjustWithinToken(d),
            fallbackToNearest = fallbackToNearest
          )
          .map { range =>
            val ld = new l.Diagnostic(
              range,
              d.getMessage.asScala match {
                case Left(str) => str
                case Right(md) => md.getValue
              },
              d.getSeverity,
              d.getSource
            )
            // Scala 3 sets the diagnostic code to -1 for NoExplanation Messages. Ideally
            // this will change and we won't need this check in the future, but for now
            // let's not forward them, since they are not valid for all clients.
            val isScala3NoExplanationDiag = d.getCode != null && d
              .getCode
              .isLeft() && d.getCode.getLeft == "-1"
            if (!isScala3NoExplanationDiag) ld.setCode(d.getCode)

            ld.setTags(d.getTags)
            ld.setRelatedInformation(d.getRelatedInformation)
            ld.setCodeDescription(d.getCodeDescription)
            adjustedDiagnosticData(d, edit).map(newData => ld.setData(newData))
            ld
          }
        if (result.isEmpty)
          d.getRange.toMeta(snapshot).foreach { pos =>
            val message = pos.formatMessage(
              s"stale ${d.getSource} ${d.getSeverity.toString.toLowerCase()}",
              d.getMessage.asScala.fold(identity, _.getValue)
            )
            scribe.info(message)
          }
        result

      case Left(_) =>
        // tokenization error will be shown from scalameta tokenizer
        None
    }

  private def clearDiagnosticsBuffer(): Iterable[(GlobalSymbolIndex.Module, os.Path)] = {
    val toPublish = mutable.Set.empty[(GlobalSymbolIndex.Module, os.Path)]
    var elem      = diagnosticsBuffer.poll()
    while (elem != null) {
      toPublish.add(elem)
      elem = diagnosticsBuffer.poll()
    }
    toPublish
  }

  private def adjustedDiagnosticData(
    diagnostic: l.Diagnostic,
    edit: TokenEditDistance
  ): Option[Object] =
    diagnostic match {
      case ScalaDiagnostic(Left(textEdit)) =>
        edit
          .toRevised(
            textEdit,
            shouldAdjustWithinToken(diagnostic),
            fallbackToNearest = false
          )
          .map(_.toJsonObject)
      case ScalaDiagnostic(Right(scalaDiagnostic)) =>
        edit
          .toRevised(
            scalaDiagnostic,
            shouldAdjustWithinToken(diagnostic),
            fallbackToNearest = false
          )
          .map(_.toJsonObject)
      case _ => Some(diagnostic.getData)
    }

  private def shouldAdjustWithinToken(diagnostic: l.Diagnostic): Boolean =
    diagnostic.getSource == "scala-cli"

  def clear(): Unit = {
    val paths =
      diagnostics.keySet ++ syntaxError.keySet ++ pcDiagnostics.keySet ++ snapshots.keySet ++ diagnosticsBuffer.asScala.map(
        _._2
      )
    for (path <- paths)
      languageClient.publishDiagnostics(
        new l.PublishDiagnosticsParams(
          path.toNIO.toUri.toASCIIString,
          Collections.emptyList()
        )
      )
    diagnostics.clear()
    syntaxError.clear()
    syntaxErrorSnapshots.clear()
    pcDiagnostics.clear()
    pcDiagnosticsSnapshots.clear()
    snapshots.clear()
    diagnosticsBuffer.clear()
    lastPublished.set(null)
  }

  def close(): Unit = {
    val paths = diagnostics.keysIterator ++
      syntaxError.keysIterator.filterNot(diagnostics.keySet) ++
      pcDiagnostics.keysIterator.filterNot(diagnostics.keySet).filterNot(syntaxError.keySet)
    for (path <- paths)
      didDelete(path)
  }

  def asJson: Diagnostics.AsJson =
    Diagnostics.AsJson(
      diagnostics = diagnostics.toMap.map {
        case (p, l) =>
          (
            p.toString,
            l.asScala.toSeq.map {
              case (mod, diag) =>
                (mod.asString, diag)
            }
          )
      },
      syntaxError = syntaxError.toMap.map {
        case (p, l) =>
          (
            p.toString,
            l.map {
              case (mod, diag) =>
                (mod.asString, diag)
            }
          )
      },
      pcDiagnostics = pcDiagnostics.toMap.map {
        case (p, l) =>
          (
            p.toString,
            l.map {
              case (mod, diag) =>
                (mod.asString, diag)
            }
          )
      },
      snapshots = snapshots.toMap.map {
        case (p, f) =>
          (p.toString, (f.path, f.value))
      },
      lastPublished = Option(lastPublished.get()),
      diagnosticsBuffer = diagnosticsBuffer.asScala.toSeq.map {
        case (mod, p) =>
          (mod.asString, p)
      }
    )
}

object Diagnostics {

  enum Type:
    case Syntax, Compilation, PresentationCompiler

  private object ScalaDiagnostic {
    def unapply(d: l.Diagnostic): Option[Either[l.TextEdit, b.ScalaDiagnostic]] =
      d.asScalaDiagnostic
  }

  private val gson = new Gson

  private implicit class XtensionSerializableToJson(data: Any) {
    def toJson: JsonElement =
      gson.toJsonTree(data)
    def toJsonObject: JsonObject =
      data.toJson.getAsJsonObject
  }

  final case class AsJson(
    diagnostics: Map[String, Seq[(String, l.Diagnostic)]],
    syntaxError: Map[String, Seq[(String, l.Diagnostic)]],
    pcDiagnostics: Map[String, Seq[(String, l.Diagnostic)]],
    snapshots: Map[String, (String, String)],
    lastPublished: Option[os.Path],
    diagnosticsBuffer: Seq[(String, os.Path)]
  )

  given JsonValueCodec[AsJson] =
    JsonCodecMaker.make
}
