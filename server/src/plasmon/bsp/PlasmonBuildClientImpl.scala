package plasmon.bsp

import ch.epfl.scala.bsp4j as b
import com.github.plokhotnyuk.jsoniter_scala.core.*
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import com.google.gson.Gson
import org.eclipse.lsp4j as l
import org.eclipse.lsp4j.jsonrpc.services.JsonNotification
import plasmon.Logger
import plasmon.PlasmonEnrichments.*
import plasmon.ide.{Buffers, Trees}
import plasmon.languageclient.PlasmonLanguageClient

import java.net.URI
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicInteger

import scala.jdk.CollectionConverters.*
import scala.meta.internal.mtags.GlobalSymbolIndex
import plasmon.languageclient.PlasmonLanguageClient.ProgressDetails

class PlasmonBuildClientImpl(
  languageClient: PlasmonLanguageClient,
  buffers: Buffers,
  trees: Trees,
  onBuildTargetDidChangeFunc: b.DidChangeBuildTarget => Unit,
  buildToolId: String,
  initialBuildToolName: String
) extends PlasmonBuildClient with AutoCloseable {

  import PlasmonBuildClientImpl.*

  def setBuildToolName(name: String): Unit =
    diagnostics.setDefaultSource(name)

  def diagnosticTypes: Set[Diagnostics.Type] =
    diagnostics.diagnosticTypes
  def setDiagnosticTypes(types: Set[Diagnostics.Type]): Unit =
    diagnostics.setTypes(types)

  private val diagnostics = new Diagnostics(buffers, languageClient, trees, initialBuildToolName)

  private val requestCount = new AtomicInteger
  private var loggerOpt    = Option.empty[Logger]

  private var compilationClients0 = Map.empty[String, PlasmonBuildClient.CompilationClient]
  def addClient(originId: String, client: PlasmonBuildClient.CompilationClient): Unit = {
    compilationClients0 = compilationClients0 + (originId -> client)
  }
  def removeClient(originId: String): Unit = {
    compilationClients0 = compilationClients0 - originId
  }

  private def onBuildMessage(params: l.MessageParams): Unit =
    for (logger <- loggerOpt) {
      val prefix = params.getType match {
        case l.MessageType.Error   => "[error] "
        case l.MessageType.Warning => "[warn] "
        case l.MessageType.Info    => "[info] "
        case l.MessageType.Log     => ""
        case l.MessageType.Debug   => ""
      }
      for (line <- params.getMessage.linesIterator)
        logger.log(prefix + line)
    }

  @JsonNotification("build/showMessage")
  def onBuildShowMessage(params: l.MessageParams): Unit = {
    onBuildMessage(params)
    languageClient.showMessage(params)
  }

  @JsonNotification("build/logMessage")
  def onBuildLogMessage(params: l.MessageParams): Unit = {
    onBuildMessage(params)

    if (params.getMessage.nonEmpty)
      params.getType match {
        case l.MessageType.Error =>
          scribe.error(params.getMessage)
        case l.MessageType.Warning =>
          scribe.warn(params.getMessage)
        case l.MessageType.Info =>
          scribe.info(params.getMessage)
        case l.MessageType.Log =>
          scribe.info(params.getMessage)
        case l.MessageType.Debug =>
          scribe.debug(params.getMessage)
      }
  }

  @JsonNotification("build/publishDiagnostics")
  def onBuildPublishDiagnostics(params: b.PublishDiagnosticsParams): Unit = {
    for (client <- compilationClients0.get(params.getOriginId))
      client.onBuildPublishDiagnostics(params)

    for (logger <- loggerOpt) {
      val uriStr = params.getTextDocument.getUri
      val uri    = new URI(uriStr)
      val path =
        if (uri.getScheme == "file") Right(uriStr.osPathFromUri)
        else Left(uriStr)
      val logger0 =
        logger.addPrefix(s"[${requestCount.incrementAndGet()}-build/publishDiagnostics] ")
      if (params.getReset)
        logger0.log(s"Reset ${path.map(_.toString).merge} diagnostics")
      if (params.getDiagnostics.size() > 0)
        logger0.log(
          s"Got ${params.getDiagnostics.size()} diagnostic(s) for ${path.map(_.toString).merge}"
        )
    }

    diagnostics.onBuildPublishDiagnostics(params)
  }

  @JsonNotification("buildTarget/didChange")
  def onBuildTargetDidChange(params: b.DidChangeBuildTarget): Unit =
    onBuildTargetDidChangeFunc(params)

  private var onProgress0 = Seq.empty[String => Unit]

  def onProgress(f: String => Unit): Unit =
    onProgress0 = onProgress0 :+ f

  private val tasksProgress          = new ConcurrentHashMap[String, TaskDetails]
  private val tasksProgressIdFromUri = new ConcurrentHashMap[String, String]

  // Tasks whose start was reported to the client, and not their end yet: they're reported done
  // when closing, so that clients don't show them in progress forever when the build tool goes
  // away in the middle of them
  private val openTasks = ConcurrentHashMap.newKeySet[String]()

  private def taskDone(taskId: String, message: String): Unit =
    languageClient.progress(
      ProgressDetails(
        buildToolId = buildToolId,
        buildToolName = initialBuildToolName,
        requestId = s"task-$taskId",
        request = message,
        done = true,
        progress = null
      )
    )

  def buildTaskStart(params: b.TaskStartParams): Unit = {

    for (logger <- loggerOpt) {
      val msg = s"Task ${params.getTaskId.getId} starting" +
        Option(params.getMessage).fold("")(msg => s": $msg")
      logger.log(msg)
      for (data <- Option(params.getData))
        logger.log(s"Data${Option(params.getDataKind).fold("")(kind => s" of kind $kind")}: $data")
    }

    scribe.info("build/taskStart: " + pprint.apply(params))

    if (params.getDataKind == "compile-task") {
      val data = readFromGson[CompileTaskData](params.getData)
      val uri  = data.target.uri
      val details = TaskDetails(
        params.getTaskId.getId,
        Some(uri),
        None
      )
      val success = tasksProgress.putIfAbsent(details.id, details) == null
      if (success)
        for (uri <- details.uri)
          tasksProgressIdFromUri.put(uri, details.id)
      for (f <- onProgress0; uri <- details.uri)
        f(uri)
    }

    openTasks.add(params.getTaskId.getId)
    languageClient.progress(
      ProgressDetails(
        buildToolId = buildToolId,
        buildToolName = initialBuildToolName,
        requestId = s"task-${params.getTaskId.getId}",
        request = params.getMessage,
        done = false,
        progress = null
      )
    )
  }

  def buildTaskProgress(params: b.TaskProgressParams): Unit = {

    // Too verbose
    // for (logger <- loggerOpt) {
    //   val msg = s"Task ${params.getTaskId.getId} progress" +
    //     Option(params.getProgress).fold("")(p => s" $p") +
    //     Option(params.getTotal).fold("")(t => s" / $t") +
    //     Option(params.getMessage).fold("")(msg => s" ($msg)")
    //   logger.log(msg)
    //   for (data <- Option(params.getData) if params.getDataKind != "compile-progress")
    //     logger.log(s"Data${Option(params.getDataKind).fold("")(kind => s" of kind $kind")}: $data")
    // }

    Option(tasksProgress.get(params.getTaskId.getId)) match {
      case Some(details) =>
        val updatedDetails = details.copy(progress = Some((params.getProgress, params.getTotal)))
        val replaced       = tasksProgress.replace(details.id, details, updatedDetails)
        if (replaced) {
          val incrOpt = (details.progress, updatedDetails.progress) match {
            case (Some((countBefore, totalBefore)), Some((countAfter, totalAfter))) =>
              Some(countAfter.toDouble / totalAfter - countBefore.toDouble / totalBefore)
            case _ =>
              None
          }
          for (incr <- incrOpt)
            languageClient.progress(
              ProgressDetails(
                buildToolId = buildToolId,
                buildToolName = initialBuildToolName,
                requestId = s"task-${params.getTaskId.getId}",
                request = params.getMessage,
                done = false,
                progress = incr
              )
            )
        }
        else
          scribe.warn(s"Could not keep track of progress for ${details.uri} via $params")
        for (f <- onProgress0; uri <- details.uri)
          f(uri)
      case None =>
        scribe.info("build/taskProgress: " + pprint.apply(params))
    }
  }

  def buildTaskFinish(params: b.TaskFinishParams): Unit = {

    for (logger <- loggerOpt) {
      val msg = s"Task ${params.getTaskId.getId} done" + Option(params.getMessage).fold("")(msg =>
        s": $msg"
      )
      logger.log(msg)
      for (data <- Option(params.getData))
        logger.log(s"Data${Option(params.getDataKind).fold("")(kind => s" of kind $kind")}: $data")
    }

    scribe.info("build/taskFinish: " + pprint.apply(params))

    // Diagnostics of the last file of a compilation may still be buffered
    diagnostics.onFinishCompile()

    openTasks.remove(params.getTaskId.getId)
    taskDone(params.getTaskId.getId, params.getMessage)

    for (details <- Option(tasksProgress.get(params.getTaskId.getId))) {
      val success = tasksProgress.remove(details.id) != null
      // Only remove the entry if it still points at this task: another task for the same target
      // may have started since, and taken it over
      if (success)
        for (uri <- details.uri)
          tasksProgressIdFromUri.remove(uri, details.id)
      for (f <- onProgress0; uri <- details.uri)
        f(uri)
    }
  }

  def progressFor(uri: String): Option[(Long, Long)] = {
    val idOpt      = Option(tasksProgressIdFromUri.get(uri))
    val detailsOpt = idOpt.flatMap(id => Option(tasksProgress.get(id)))
    if (idOpt.isEmpty)
      scribe.info(
        s"No progress for $uri (available for: ${tasksProgressIdFromUri.keys().asScala.toVector.sorted})"
      )
    else if (detailsOpt.isEmpty)
      scribe.info(
        s"No progress for $uri (${idOpt.get}) (available for ids: ${tasksProgress.keys().asScala.toVector.sorted})"
      )
    detailsOpt.flatMap(_.progress)
  }

  // for tests
  private[bsp] def trackedProgressUris(): Set[String] =
    tasksProgressIdFromUri.keySet().asScala.toSet

  def logger: Option[Logger] =
    loggerOpt
  def setLogger(logger: Logger): Unit = {
    loggerOpt = Some(logger)
  }

  def diagDidChange(path: os.Path): Unit =
    diagnostics.diagDidChange(path)
  def onClose(module: GlobalSymbolIndex.Module, path: os.Path): Unit =
    diagnostics.onClose(module, path)
  def didDelete(path: os.Path): Unit =
    diagnostics.didDelete(path)
  def diagnosticsFor(path: os.Path): Seq[l.Diagnostic] =
    diagnosticsWithModuleFor(path).map(_._2)
  def diagnosticsWithModuleFor(path: os.Path): Seq[(GlobalSymbolIndex.Module, l.Diagnostic)] =
    diagnostics.diagnostics.get(path).map(_.asScala.toSeq).getOrElse(Nil)
  def pcDiagnosticsFor(path: os.Path): Seq[l.Diagnostic] =
    diagnostics.pcDiagnostics.get(path).getOrElse(Nil).map(_._2)
  def toFreshDiagnostic(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    d: l.Diagnostic
  ): Option[l.Diagnostic] =
    diagnostics.toFreshDiagnostic(module, path, d)
  def onSyntaxError(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    diags: List[l.Diagnostic],
    code: Option[String] = None
  ): Unit =
    diagnostics.onSyntaxError(module, path, diags, code)
  def onPcDiagnostics(
    module: GlobalSymbolIndex.Module,
    path: os.Path,
    diags: Seq[l.Diagnostic],
    code: Option[String] = None
  ): Unit =
    diagnostics.onPcDiagnostics(module, path, diags, code)

  def close(): Unit = {
    for (taskId <- openTasks.asScala.toVector if openTasks.remove(taskId))
      taskDone(taskId, "")
    diagnostics.close()
  }

  def clearDiagnostics(): Unit = {
    diagnostics.clear()
  }

  def asJson: PlasmonBuildClientImpl.AsJson =
    PlasmonBuildClientImpl.AsJson(
      diagnostics = diagnostics.asJson,
      requestCount = requestCount.get(),
      compilationClients = compilationClients0.map {
        case (k, v) =>
          (k, v.toString)
      }
    )
}

object PlasmonBuildClientImpl {
  private final case class CompileTaskData(
    target: CompileTaskDataTarget
  )
  private final case class CompileTaskDataTarget(
    uri: String
  )
  private implicit lazy val compileTaskDataCodec: JsonValueCodec[CompileTaskData] =
    JsonCodecMaker.make

  private final case class TaskDetails(
    id: String,
    uri: Option[String],
    progress: Option[(Long, Long)]
  )

  // quite ineffective, but does the job
  private def readFromGson[T: JsonValueCodec](obj: Object, gson: Gson = new Gson): T =
    readFromString[T](gson.toJson(obj))

  final case class AsJson(
    diagnostics: Diagnostics.AsJson,
    requestCount: Int,
    compilationClients: Map[String, String]
  )
}
