// Originally based on https://github.com/scalameta/metals/blob/0ad0bc184f82dbd178d01f76913ea6bdfa98db14/metals/src/main/scala/scala/meta/internal/metals/Compilations.scala

package plasmon.ide

import ch.epfl.scala.bsp4j as b
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import plasmon.index.BspData
import plasmon.render.JsonCodecs.given

import java.time.OffsetDateTime
import java.util.concurrent.{CancellationException, CompletableFuture}

import scala.collection.mutable
import scala.collection.concurrent.TrieMap
import scala.collection.immutable.ListMap
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}
import scala.util.control.NonFatal

final class Compilations(
  bspData: BspData,
  afterSuccessfulCompilation: Seq[b.BuildTargetIdentifier] => Unit,
  onStartCompilation: () => Unit,
  bestEffortEnabled: Boolean
)(implicit ec: ExecutionContext) {
  import Compilations._

  // queues and running are only accessed with queueLock held: they're updated both from callers and
  // from the callbacks of compile requests, run by the threads of the build server connections
  private var queues = ListMap.empty[b.BuildServer, mutable.Queue[Compilation]]
  private val running =
    new mutable.HashMap[b.BuildServer, (Compilation, CompletableFuture[b.CompileResult])]
  private val queueLock = new Object

  /** Starts the queued compilations of the build servers that aren't compiling anything
    *
    * Compilations to start are picked (and marked as running) with queueLock held, but the compile
    * requests are sent without it: sending them may block, or run synchronously (when replaying
    * recorded BSP data, say).
    */
  private def checkQueue(): Unit = {
    val toStart = queueLock.synchronized {
      for ((_, queue) <- queues)
        queue.dequeueAll(_.promise.isCompleted)
      queues
        .iterator
        .filter {
          case (buildServer, _) =>
            !running.contains(buildServer)
        }
        .flatMap {
          case (buildServer, queue) =>
            queue.dequeueFirst(!_.promise.isCompleted).map { elem =>
              // Stands for the compile request until it's sent. Cancelling it (from cancelAll)
              // cancels the compile request.
              val compileFuture = new CompletableFuture[b.CompileResult]
              running.put(buildServer, (elem, compileFuture))
              (buildServer, queue, elem, compileFuture)
            }
        }
        .toVector
    }
    for ((buildServer, queue, elem, compileFuture) <- toStart)
      startCompilation(buildServer, queue, elem, compileFuture)
  }

  private def startCompilation(
    buildServer: b.BuildServer,
    queue: mutable.Queue[Compilation],
    elem: Compilation,
    compileFuture: CompletableFuture[b.CompileResult]
  ): Unit = {
    try onStartCompilation()
    catch {
      case NonFatal(e) =>
        scribe.error("Error running start compilation hook", e)
    }
    val startTime = OffsetDateTime.now()
    for (target <- elem.targets)
      updateLatestCompilations(target, startTime)
    try {
      val params = new b.CompileParams(elem.targets.asJava)
      if (bestEffortEnabled)
        params.setArguments(Seq("--best-effort").asJava)
      val f = buildServer.buildTargetCompile(params)
      f.whenComplete { (compileRes, ex) =>
        if (ex == null) compileFuture.complete(compileRes)
        else compileFuture.completeExceptionally(ex)
      }
      // Run right away if cancelAll cancelled compileFuture while the request was being sent
      compileFuture.whenComplete { (_, _) =>
        if (compileFuture.isCancelled)
          f.cancel(true)
      }
    }
    catch {
      case NonFatal(e) =>
        scribe.error(s"Error sending compile request for ${elem.targets.map(_.getUri)}", e)
        compileFuture.completeExceptionally(e)
    }
    // Run asynchronously, so that this never runs on the thread of the caller of checkQueue (when
    // compileFuture is already completed), nor recursively calls checkQueue
    compileFuture.whenCompleteAsync(
      (compileRes, ex) =>
        onCompilationDone(buildServer, queue, elem, compileFuture, startTime, compileRes, ex),
      (r: Runnable) => ec.execute(r)
    )
  }

  private def onCompilationDone(
    buildServer: b.BuildServer,
    queue: mutable.Queue[Compilation],
    elem: Compilation,
    compileFuture: CompletableFuture[b.CompileResult],
    startTime: OffsetDateTime,
    compileRes: b.CompileResult,
    ex: Throwable
  ): Unit = {
    // Anything thrown from here would be lost, and would leave the queue stuck
    val res =
      try {
        val endTime         = OffsetDateTime.now()
        val updatedValueOpt = Option(compileRes).map(PastCompilation(startTime, endTime, _))
        for (target <- elem.targets)
          updateLatestCompilationsDone(target, updatedValueOpt)
        if (ex == null)
          afterSuccessfulCompilation(elem.targets)
        if (ex == null) Success(compileRes) else Failure(ex)
      }
      catch {
        case NonFatal(e) =>
          scribe.error(s"Error after compiling ${elem.targets.map(_.getUri)}", e)
          Failure(e)
      }
    try
      queueLock.synchronized {
        try {
          elem.promise.tryComplete(res)
          for (elem0 <- queue if !elem0.promise.isCompleted && elem0.targets == elem.targets)
            elem0.promise.tryComplete(res)
        }
        finally
          // cancelAll may have removed us already, and another compilation may have
          // started since then
          if (running.get(buildServer).exists(_._2 eq compileFuture))
            running -= buildServer
      }
    finally checkQueue()
  }

  val latestCompilations = TrieMap.empty[
    b.BuildTargetIdentifier,
    (Option[PastCompilation], Option[OnGoingCompilation])
  ]

  /** Cancels the running compilations, and drops the queued ones
    *
    * @return
    *   the number of running compilations that got cancelled
    */
  def cancelAll(): Int = {
    val cancelled = new CancellationException("Compilation cancelled")
    val toCancel = queueLock.synchronized {
      for ((_, queue) <- queues; elem <- queue)
        elem.promise.tryFailure(cancelled)
      queues = ListMap.empty
      // Cancelling runs the completion callbacks of the compile requests right away, which remove
      // their entry from running: no cancelling while iterating over it
      val running0 = running.values.toVector
      running.clear()
      running0
    }
    // Cancelling the request sends a $/cancelRequest to the build server
    val count = toCancel.count {
      case (elem, f) =>
        val cancelledNow = f.cancel(true)
        elem.promise.tryFailure(cancelled)
        cancelledNow
    }
    for (target <- latestCompilations.keysIterator.toVector)
      clearOnGoingCompilations(target)
    count
  }

  def compileTarget(target: b.BuildTargetIdentifier): Future[b.CompileResult] = {

    val buildServer = bspData.buildServerOf(target).getOrElse {
      val data = bspData.allWritableData.map { data =>
        (data.buildServerOpt, data.targetToWorkspace.keysIterator.map(_.getUri).toVector.sorted)
      }
      sys.error(s"No build server found for ${target.getUri} ($data)")
    }

    val elem = Compilation(Seq(target), Promise())

    queueLock.synchronized {
      if (!queues.contains(buildServer))
        queues = queues + (buildServer -> new mutable.Queue[Compilation])
      queues(buildServer).enqueue(elem)
    }

    checkQueue()

    elem.promise.future
  }

  /** Whether the build server of a target says it can compile it
    *
    * Some build servers compile their targets on their own, and answer compile requests with no-ops
    * (like REPLs, which compile code as it gets evaluated). Asking them to compile is pointless,
    * and acting upon the outcome (restarting presentation compilers, say) is harmful.
    */
  def canCompile(targetId: b.BuildTargetIdentifier): Boolean =
    bspData.info(targetId).flatMap(t => Option(t.getCapabilities)).forall { capabilities =>
      !java.lang.Boolean.FALSE.equals(capabilities.getCanCompile)
    }

  /** Compiles the target of a file, unless its build server says it can't compile it */
  def compileFile(path: os.Path): Option[Future[b.CompileResult]] =
    bspData.inverseSources(path).filter(canCompile).map { targetId =>
      compileTarget(targetId)
    }

  /** Compiles the targets of files, except those their build server says it can't compile */
  def compileFiles(paths: Seq[os.Path]): Future[Unit] = {

    val compilations = paths
      .flatMap { path =>
        bspData.inverseSources(path).toSeq
      }
      .distinct
      .filter(canCompile)
      .flatMap { targetId =>
        val buildServerOpt = bspData.buildServerOf(targetId)
        if (buildServerOpt.isEmpty)
          scribe.warn(s"No build server found for build target ${targetId.getUri}")
        buildServerOpt.map((_, targetId)).toSeq
      }
      .groupBy(_._1)
      .map {
        case (buildServer, values) =>
          buildServer -> Compilation(values.map(_._2), Promise())
      }

    queueLock.synchronized {
      for ((buildServer, elem) <- compilations) {
        if (!queues.contains(buildServer))
          queues = queues + (buildServer -> new mutable.Queue[Compilation])
        queues(buildServer).enqueue(elem)
      }
    }

    checkQueue()

    Future.sequence(compilations.map(_._2.promise.future)).map(_ => ())
  }

  private def updateLatestCompilations(
    target: b.BuildTargetIdentifier,
    startTime: OffsetDateTime
  ): Unit = {
    def update(): Boolean =
      latestCompilations.get(target) match {
        case Some(previousValue @ (pastCompilationOpt, onGoingCompilationOpt)) =>
          onGoingCompilationOpt.isDefined ||
          latestCompilations.replace(
            target,
            previousValue,
            (pastCompilationOpt, Some(OnGoingCompilation(startTime)))
          )
        case None =>
          latestCompilations
            .putIfAbsent(target, (None, Some(OnGoingCompilation(startTime))))
            .isEmpty
      }
    while (!update()) {}
  }

  private def updateLatestCompilationsDone(
    target: b.BuildTargetIdentifier,
    updatedValueOpt: Option[PastCompilation]
  ): Unit = {
    def update(): Boolean =
      latestCompilations.get(target) match {
        case Some(previousValue @ (pastCompilationOpt, onGoingCompilationOpt)) =>
          (updatedValueOpt.isEmpty && onGoingCompilationOpt.isEmpty) ||
          latestCompilations.replace(
            target,
            previousValue,
            (updatedValueOpt.orElse(pastCompilationOpt), None)
          )
        case None =>
          latestCompilations
            .putIfAbsent(target, (updatedValueOpt, None))
            .isEmpty
      }
    while (!update()) {}
  }

  private def clearOnGoingCompilations(target: b.BuildTargetIdentifier): Unit = {
    def update(): Boolean =
      latestCompilations.get(target) match {
        case Some(previousValue @ (None, Some(_))) =>
          latestCompilations.remove(target, previousValue)
        case Some(previousValue @ (pastCompilationOpt, Some(_))) =>
          latestCompilations.replace(
            target,
            previousValue,
            (pastCompilationOpt, None)
          )
        case _ =>
          true
      }
    while (!update()) {}
  }

  def asJson: Compilations.AsJson = queueLock.synchronized {
    Compilations.AsJson(
      queues = queues.map {
        case (k, v) =>
          (k.toString, v.toSeq.map(_.asJson))
      },
      running = running.toMap.map {
        case (k, (v0, v1)) =>
          val v1Value =
            if (v1.isCancelled())
              Left("[cancelled]")
            else if (v1.isDone())
              Try(v1.get()).toEither.left.map(ex => s"Failed: $ex")
            else
              Left("[on-going]")
          (k.toString, (v0.asJson, v1Value))
      },
      latestCompilations = latestCompilations.toMap.map {
        case (k, v) =>
          (k.getUri, v)
      }
    )
  }
}

object Compilations {
  final case class OnGoingCompilation(
    startTime: OffsetDateTime,
    var pctDone: Double = 0.0
  )
  final case class PastCompilation(
    startTime: OffsetDateTime,
    endTime: OffsetDateTime,
    result: b.CompileResult
  )

  private final case class Compilation(
    targets: Seq[b.BuildTargetIdentifier],
    promise: Promise[b.CompileResult]
  ) {
    def asJson: CompilationAsJson =
      CompilationAsJson(
        targets = targets,
        promise = promise.future.value
          .map {
            case Success(value) => Right(value)
            case Failure(ex)    => Left(s"Exception: $ex")
          }
          .getOrElse(Left("[on-going]"))
      )
  }

  final case class CompilationAsJson(
    targets: Seq[b.BuildTargetIdentifier],
    promise: Either[String, b.CompileResult]
  )

  final case class AsJson(
    queues: ListMap[String, Seq[CompilationAsJson]],
    running: Map[String, (CompilationAsJson, Either[String, b.CompileResult])],
    latestCompilations: Map[String, (Option[PastCompilation], Option[OnGoingCompilation])]
  )

  given JsonValueCodec[AsJson] =
    JsonCodecMaker.make
}
