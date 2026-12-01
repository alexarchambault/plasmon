package plasmon.index

import com.github.plokhotnyuk.jsoniter_scala.core.*
import com.github.plokhotnyuk.jsoniter_scala.macros.{
  CodecMakerConfig,
  JsonCodecMaker
}
import net.jpountz.lz4.{LZ4FrameInputStream, LZ4FrameOutputStream}

import java.io.{FileInputStream, FileOutputStream}
import java.nio.file.AtomicMoveNotSupportedException
import java.time.{Instant, LocalDateTime, ZoneOffset}
import java.time.format.DateTimeFormatter
import java.util.UUID

import scala.util.control.NonFatal

private final class ToplevelSymbolsCache(
  root: os.Path,
  coursierCache: os.Path,
  coursierArchiveCache: os.Path,
  readOnly: Boolean = false
) {

  private val prefixes = Seq[(os.Path, String, os.SubPath => Option[String])](
    // FIXME We might need to un-escape things when computing URIs here
    (
      coursierCache,
      "v1",
      subPath => Some(subPath.segments.head + "://" + subPath.segments.tail.mkString("/"))
    ),
    (
      coursierArchiveCache,
      "arc",
      subPath => Some(subPath.segments.head + "://" + subPath.segments.tail.mkString("/"))
    ),
    (os.home, "home", _ => None),
    (os.root, "root", _ => None)
  )

  private def cacheFileOpt(file: os.Path): Option[(os.Path, Option[String])] = {

    val baseFileOpt = prefixes.collectFirst {
      case (prefix, name, getLooseUri) if file.startsWith(prefix) =>
        val subPath     = file.relativeTo(prefix).asSubPath
        val looseUriOpt = getLooseUri(subPath)
        (root / name / subPath, looseUriOpt)
    }

    baseFileOpt.map {
      case (baseFile, looseUriOpt) =>
        (baseFile / os.up / s"${baseFile.last}.symbols", looseUriOpt)
    }
  }

  private def readFromCache(cacheFile: os.Path): Option[ToplevelSymbolsCache.Format] =
    if (os.exists(cacheFile)) {
      if (!os.isFile(cacheFile))
        throw new Exception(s"$cacheFile: invalid file in cache, expected a file")
      try {
        val inStream = new LZ4FrameInputStream(new FileInputStream(cacheFile.toIO))
        val bytes =
          try inStream.readAllBytes()
          finally inStream.close()
        val format = readFromArray(bytes)(using ToplevelSymbolsCache.formatCodec)
        // force parsing of the timestamp, so that a malformed one is handled here
        format.sourceLastModifiedMillis
        Some(format)
      }
      catch {
        case NonFatal(e) =>
          // Corrupted or truncated cache file (interrupted write by an older version,
          // disk issue, format change…): ignore it, it gets overwritten if we can compute
          // its content again
          scribe.warn(s"Ignoring invalid toplevel symbols cache file $cacheFile", e)
          None
      }
    }
    else
      None

  private def readOrCompute(
    file: os.Path,
    cacheFile: os.Path,
    looseUriOpt: Option[String],
    compute: () => Map[String, Seq[os.SubPath]]
  ): Map[String, Seq[os.SubPath]] = {
    val lastModifiedOnDisk = os.mtime(file)
    val fromDiskOpt = readFromCache(cacheFile).flatMap { format =>
      if (lastModifiedOnDisk > 0 && lastModifiedOnDisk == format.sourceLastModifiedMillis)
        Some(format.symbolsAsPaths)
      else
        None
    }
    fromDiskOpt.getOrElse {
      val symbols = compute()
      val format = ToplevelSymbolsCache.Format(
        looseUriOpt,
        Instant.ofEpochMilli(lastModifiedOnDisk)
          .atOffset(ZoneOffset.UTC)
          .toLocalDateTime
          .format(ToplevelSymbolsCache.dateTimeFormatter),
        Map(),
        symbols.map { case (key, pathValues) => key -> pathValues.map(_.toString) }
      )
      val content = writeToArray(format)(using ToplevelSymbolsCache.formatCodec)
      // Write to a temporary file, then move it in place, so that readers never see
      // a partially written cache file. Concurrent writers each replace the cache
      // file with a complete one, the last one wins.
      val tmpFile = cacheFile / os.up / s".${cacheFile.last}.${UUID.randomUUID()}"
      try {
        os.makeDir.all(tmpFile / os.up)
        val outStream = new LZ4FrameOutputStream(new FileOutputStream(tmpFile.toIO))
        try outStream.write(content)
        finally outStream.close()
        try os.move(tmpFile, cacheFile, replaceExisting = true, atomicMove = true)
        catch {
          case _: AtomicMoveNotSupportedException =>
            os.move(tmpFile, cacheFile, replaceExisting = true, atomicMove = false)
        }
      }
      finally os.remove(tmpFile)
      symbols
    }
  }

  def get(
    file: os.Path,
    compute: () => Map[String, Seq[os.SubPath]]
  ): Option[Map[String, Seq[os.SubPath]]] =
    cacheFileOpt(file).map {
      case (cacheFile, looseUriOpt) =>
        val compute0 =
          if (readOnly)
            () => throw new ToplevelSymbolsCache.ReadOnlyCacheException(file)
          else
            compute
        readOrCompute(file, cacheFile, looseUriOpt, compute0)
    }

}

private object ToplevelSymbolsCache {

  private final case class Format(
    sourceLooseUri: Option[String] = None,
    sourceLastModified: String,
    sourceChecksums: Map[String, String] = Map.empty,
    symbols: Map[String, Seq[String]] = Map.empty
  ) {
    lazy val sourceLastModifiedTime: LocalDateTime =
      LocalDateTime.parse(sourceLastModified, dateTimeFormatter)
    lazy val sourceLastModifiedMillis: Long = sourceLastModifiedTime
      .toInstant(ZoneOffset.UTC)
      .toEpochMilli
    lazy val symbolsAsPaths = symbols.map {
      case (key, stringValues) =>
        key -> stringValues.map(os.SubPath(_))
    }
  }

  private def dateTimeFormatter = DateTimeFormatter.ISO_LOCAL_DATE_TIME

  private val formatCodec: JsonValueCodec[Format] =
    JsonCodecMaker.make(CodecMakerConfig.withMapMaxInsertNumber(Int.MaxValue))

  abstract class ToplevelSymbolsCacheException(message: String, cause: Throwable = null)
      extends Exception(message, cause)

  final class ReadOnlyCacheException(val missingFile: os.Path)
      extends ToplevelSymbolsCacheException(
        s"Toplevel cache is read-only, cannot compute toplevel symbols for $missingFile"
      )

}
