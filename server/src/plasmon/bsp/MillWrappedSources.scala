package plasmon.bsp

import ch.epfl.scala.bsp4j as b
import plasmon.PlasmonEnrichments.*

import scala.build.bsp.{WrappedSourceItem, WrappedSourcesItem, WrappedSourcesResult}
import scala.jdk.CollectionConverters.*

/** Works out the wrapped sources of Mill builds from the sources Mill generates.
  *
  * Since Mill 1.3, the sources Mill generates out of `build.mill` / `package.mill` files have the
  * user code preceded by a `///SOURCE_CODE_START:<original path>` line. Up to Mill 1.4.0-M2,
  * `buildTarget/wrappedSources` still looked for the former
  * `//SOURCECODE_ORIGINAL_CODE_START_MARKER` one, and reported nothing. Since Mill 1.4.0, it
  * reports them, but cuts the user code out of the generated source by the length of the original
  * source, which goes wrong as soon as the user code Mill generated has a different length (see
  * [[wrappers]], and on Windows, where it left the closing brace out of the bottom wrapper of
  * `build.mill` files). The generated sources are around, next to the
  * `generatedScriptSources.dest/support` directory Mill reports as a generated source directory, so
  * we compute the wrappers from them, relying on lines rather than lengths.
  */
object MillWrappedSources {

  private def userCodeStartMarker = "///SOURCE_CODE_START:"

  /** Splits a generated source into the code before and after the user code.
    *
    * The user code starts right after the marker line, and spans as many lines as the original
    * source, so what follows it is the code after that many lines.
    *
    * Its length can differ from the original's: Mill splices the user code into a template it then
    * passes to `stripMargin` (as of Mill 1.3.1), so user lines starting with `<spaces>|` (in
    * multi-line `stripMargin` strings) lose their margin. That keeps lines intact, though.
    *
    * @param originalContent
    *   the content of an original source, if it can be read
    * @return
    *   the path of the original source, the top wrapper, and the bottom wrapper
    */
  def wrappers(
    generatedContent: String,
    originalContent: os.Path => Option[String]
  ): Option[(os.Path, String, String)] = {
    val markerIdx =
      if (generatedContent.startsWith(userCodeStartMarker)) 0
      else
        generatedContent.indexOf("\n" + userCodeStartMarker) match {
          case -1 => -1
          case n  => n + 1
        }
    val markerLineEnd =
      if (markerIdx < 0) -1
      else generatedContent.indexOf('\n', markerIdx)
    for {
      _ <- Some(()).filter(_ => markerLineEnd >= 0)
      original <- {
        val path = generatedContent
          .substring(markerIdx + userCodeStartMarker.length, markerLineEnd)
          .trim
        try Some(os.Path(path))
        catch {
          case _: IllegalArgumentException => None
        }
      }
      content     <- originalContent(original)
      userCodeEnd <- userCodeEnd(generatedContent, markerLineEnd + 1, content)
    } yield (
      original,
      generatedContent.take(markerLineEnd + 1),
      generatedContent.drop(userCodeEnd)
    )
  }

  /** Where the user code starting at `start` in `generatedContent` ends, given the original code.
    *
    * After as many line breaks as in the original code, and, if the original doesn't end with one,
    * after the line that follows.
    */
  private def userCodeEnd(
    generatedContent: String,
    start: Int,
    originalContent: String
  ): Option[Int] = {
    val lineBreaks = originalContent.count(_ == '\n')
    val afterLineBreaks = Iterator
      .iterate(Option(start)) { idxOpt =>
        idxOpt.flatMap { idx =>
          generatedContent.indexOf('\n', idx) match {
            case -1 => None
            case n  => Some(n + 1)
          }
        }
      }
      .drop(lineBreaks)
      .next()
    afterLineBreaks.map { idx =>
      if (originalContent.isEmpty || originalContent.endsWith("\n")) idx
      else {
        // the last line of the original, without line break
        val lineEnd = generatedContent.indexOf('\n', idx) match {
          case -1 => generatedContent.length
          case n  => n
        }
        // don't leave a '\r' of a "\r\n" line break in the user code
        if (
          lineEnd > idx && generatedContent.charAt(lineEnd - 1) == '\r' &&
          !originalContent.endsWith("\r")
        )
          lineEnd - 1
        else lineEnd
      }
    }
  }

  /** Wrapped sources of Mill targets, computed from their generated sources when possible
    *
    * The wrapped sources computed from generated sources replace those Mill reported for the same
    * generated sources. Those that can't be computed are kept as Mill reported them.
    */
  def fallback(
    wrappedSources: WrappedSourcesResult,
    sources: b.SourcesResult
  ): WrappedSourcesResult = {

    val computed = for {
      item <- sources.getItems.asScala.toList
      wrappedDirs = item.getSources.asScala.toList
        .filter(_.getGenerated)
        .flatMap(_.getUri.maybeOsPathFromUri)
        .filter(p => p.last == "support" && (p / os.up).last == "generatedScriptSources.dest")
        .map(_ / os.up / "wrapped")
        .filter(os.isDir)
      sourceItems = for {
        dir       <- wrappedDirs
        generated <- os.walk(dir).filter(_.last.endsWith(".mill")).filter(os.isFile)
        (original, top, bottom) <- wrappers(
          os.read(generated),
          p => if (os.isFile(p)) Some(os.read(p)) else None
        )
      } yield {
        val sourceItem = new WrappedSourceItem(
          original.toNIO.toUri.toASCIIString,
          generated.toNIO.toUri.toASCIIString
        )
        sourceItem.setTopWrapper(top)
        sourceItem.setBottomWrapper(bottom)
        sourceItem
      }
      if sourceItems.nonEmpty
    } yield item.getTarget -> sourceItems

    if (computed.isEmpty) wrappedSources
    else {
      val computedMap = computed.toMap
      def generatedPath(item: WrappedSourceItem) =
        Option(item.getGeneratedUri).flatMap(_.maybeOsPathFromUri)
      val fromMill = wrappedSources.getItems.asScala.toList.map { item =>
        computedMap.get(item.getTarget) match {
          case Some(computedItems) =>
            val computedGenerated = computedItems.flatMap(generatedPath).toSet
            val kept = item.getSources.asScala.toList
              .filter(s => !generatedPath(s).exists(computedGenerated))
            new WrappedSourcesItem(item.getTarget, (computedItems ++ kept).asJava)
          case None =>
            item
        }
      }
      val reportedTargets = wrappedSources.getItems.asScala.map(_.getTarget).toSet
      val notReported = computed.collect {
        case (target, items) if !reportedTargets(target) =>
          new WrappedSourcesItem(target, items.asJava)
      }
      new WrappedSourcesResult((fromMill ++ notReported).asJava)
    }
  }
}
