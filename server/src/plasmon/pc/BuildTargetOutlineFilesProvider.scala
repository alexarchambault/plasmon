// Originally based on https://github.com/scalameta/metals/blob/0ad0bc184f82dbd178d01f76913ea6bdfa98db14/metals/src/main/scala/scala/meta/internal/metals/OutlineFilesProvider.scala or earlier versions of that file

package plasmon.pc

import ch.epfl.scala.bsp4j as b
import plasmon.PlasmonEnrichments.*
import plasmon.ide.Buffers
import plasmon.index.BspData

import java.lang.Boolean as JBoolean
import java.util.Collections
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.AtomicBoolean

import scala.jdk.CollectionConverters.*
import scala.meta.internal.metals.CompilerVirtualFileParams
import scala.meta.pc.VirtualFileParams
import scala.util.Try

private class BuildTargetOutlineFilesProvider(
  bspData: BspData,
  buffers: Buffers,
  id: b.BuildTargetIdentifier,
  wasCompilationSuccessful: Boolean
) {
  private val changedDocuments =
    Collections.newSetFromMap(new ConcurrentHashMap[os.Path, JBoolean])

  private val wasAllOutlined: AtomicBoolean =
    new AtomicBoolean(false)

  private val wasSuccessfullyCompiled: AtomicBoolean =
    new AtomicBoolean(wasCompilationSuccessful)

  def wasSuccessfullyCompiledByBuildServer: Boolean =
    wasSuccessfullyCompiled.get()

  def successfulCompilation(): Unit = {
    wasSuccessfullyCompiled.set(true)
    changedDocuments.clear()
  }

  def didChange(path: os.Path): Boolean =
    changedDocuments.add(path)

  def outlineFiles(): Option[OutlineFiles] =
    if (!wasSuccessfullyCompiled.get() && !wasAllOutlined.getAndSet(true)) {
      // initial outline compilation that is a substitute for build server compilation
      val allFiles = BuildTargetOutlineFilesProvider.scalaSourceFiles(
        bspData.buildTargetSources(id)
      )

      if (allFiles.size > BuildTargetOutlineFilesProvider.maxOutlineFiles)
        // too many files to outline using pc
        None
      else
        Some(
          OutlineFiles(
            allFiles.flatMap(toVirtualFileParams(_)).toList.asJava,
            isFirstCompileSubstitute = true
          )
        )
    }
    else
      changedDocuments.asScala.toList.flatMap(
        toVirtualFileParams
      ) match {
        case Nil => None
        case files =>
          Some(
            OutlineFiles(
              files.asJava,
              isFirstCompileSubstitute = false
            )
          )
      }

  private def toVirtualFileParams(path: os.Path): Option[VirtualFileParams] =
    buffers.get(path)
      .orElse {
        if (os.isFile(path)) Try(os.read(path)).toOption
        else None
      }
      .map { text =>
        CompilerVirtualFileParams(path.toNIO.toUri, text)
      }
}

private object BuildTargetOutlineFilesProvider {
  private def maxOutlineFiles = 300

  /** Scala source files under the passed source items
    *
    * Source items can be directories (walked recursively) or single files. Missing ones are
    * ignored.
    */
  def scalaSourceFiles(sourceItems: Iterable[os.Path]): Seq[os.Path] =
    sourceItems.toVector.distinct.flatMap { item =>
      if (os.isDir(item))
        Try(os.walk(item, skip = p => !os.isDir(p) && !p.last.isScala).filter(os.isFile))
          .getOrElse(Nil)
      else if (os.isFile(item) && item.last.isScala) Seq(item)
      else Nil
    }.distinct
}
