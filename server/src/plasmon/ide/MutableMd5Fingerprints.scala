// Based on https://github.com/scalameta/metals/blob/0ad0bc184f82dbd178d01f76913ea6bdfa98db14/metals/src/main/scala/scala/meta/internal/metals/MutableMd5Fingerprints.scala

package plasmon.ide

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import plasmon.PlasmonEnrichments.*

import java.nio.charset.{Charset, StandardCharsets}
import java.nio.file.NoSuchFileException
import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue}

import scala.meta.internal.jdk.CollectionConverters.*
import scala.meta.internal.mtags.{MD5, Md5Fingerprints}
import scala.meta.io.AbsolutePath

final class MutableMd5Fingerprints extends Md5Fingerprints {
  private val fingerprints = new ConcurrentHashMap[os.Path, ConcurrentLinkedQueue[Fingerprint]]

  def getAllFingerprints: Map[os.Path, List[Fingerprint]] =
    fingerprints.asScala.toMap.map {
      case (path, queue) =>
        path -> queue.asScala.toList
    }

  def addAll(fingerprints: Map[os.Path, List[Fingerprint]]): Unit =
    for {
      (path, fingerprints) <- fingerprints
      fingerprint          <- fingerprints
    } add(path, fingerprint)

  def add(
    path: os.Path,
    text: String,
    md5: Option[String] = None
  ): Fingerprint = {
    val fingerprint = Fingerprint(text, md5.getOrElse(MD5.compute(text)))
    add(path, fingerprint)
    fingerprint
  }

  private def add(
    path: os.Path,
    fingerprint: Fingerprint
  ): Unit = {
    val prints = fingerprints.computeIfAbsent(path, _ => new ConcurrentLinkedQueue)
    prints.add(fingerprint)
    // Only keep the most recent snapshots, so that the history of files
    // whose semanticdb is never looked up doesn't grow forever
    while (prints.size() > MutableMd5Fingerprints.maxFingerprintsPerFile)
      prints.poll()
  }

  /** Drops the snapshots of `path`, if it doesn't exist any more
    *
    * The existence check runs when the entry is about to be removed, so that files deleted then
    * re-created (atomic saves, git checkouts, …) keep their history.
    */
  def removeIfDeleted(path: os.Path): Unit =
    fingerprints.computeIfPresent(path, (p, prints) => if (os.exists(p)) prints else null)

  /** Drops the snapshots of all the files that don't exist any more */
  def removeDeleted(): Unit =
    fingerprints.keySet.asScala.toVector.foreach(removeIfDeleted)

  override def lookupText(path: AbsolutePath, md5: String): Option[String] = {
    val currentLookup = for {
      prints      <- Option(fingerprints.get(path.toOs))
      fingerprint <- prints.asScala.find(_.md5 == md5)
    } yield {
      // clear older fingerprints that no longer correspond to the semanticDB hash
      prints.clear()
      prints.add(fingerprint)
      fingerprint.text
    }

    currentLookup.orElse {
      MutableMd5Fingerprints.readIfExists(path.toOs).filter(MD5.compute(_) == md5).map {
        text =>
          add(path.toOs, text, Some(md5))
          text
      }
    }
  }

  override def loadLastValid(
    path: AbsolutePath,
    soughtMd5: String,
    charset: Charset
  ): Option[String] =
    MutableMd5Fingerprints.readIfExists(path.toOs, charset)
      .filter(MD5.compute(_) == soughtMd5)
      .orElse(lookupText(path, soughtMd5))

  override def toString: String = s"Md5FingerprintProvider($fingerprints)"

  def asJson: MutableMd5Fingerprints.AsJson =
    MutableMd5Fingerprints.AsJson(
      fingerprints = fingerprints.asScala.toMap.map {
        case (k, v) =>
          (k.toString, v.asScala.toSeq)
      }
    )
}

object MutableMd5Fingerprints {

  /** Maximum number of snapshots kept per file */
  private[ide] val maxFingerprintsPerFile = 16

  private def readIfExists(
    path: os.Path,
    charset: Charset = StandardCharsets.UTF_8
  ): Option[String] =
    try Some(os.read(path, charset))
    catch {
      case _: NoSuchFileException => None
    }

  final case class AsJson(
    fingerprints: Map[String, Seq[Fingerprint]]
  )

  given JsonValueCodec[AsJson] =
    JsonCodecMaker.make
}
