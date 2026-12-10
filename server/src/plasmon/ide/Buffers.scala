// Originally based on https://github.com/scalameta/metals/blob/2a6f8a437a1ce7c44140673edfe34bb74dfd33be/metals/src/main/scala/scala/meta/internal/metals/Buffers.scala

package plasmon.ide

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import plasmon.PlasmonEnrichments.*

import scala.collection.concurrent.TrieMap
import scala.meta.inputs.Input
import scala.meta.internal.mtags.{GlobalSymbolIndex, SourcePath}

/** Manages in-memory text contents of unsaved files in the editor.
  */
case class Buffers(
  map: TrieMap[os.Path, String] = TrieMap.empty
) {

  /** Content of buffers along with their version, for those the editor gave a version */
  private val versioned = TrieMap.empty[os.Path, (String, Int)]

  def open: Iterable[os.Path] = map.keys
  def put(key: os.Path, value: String): Unit = {
    map.put(key, value)
    versioned.remove(key)
  }
  def put(key: os.Path, value: String, version: Int): Unit = {
    map.put(key, value)
    versioned.put(key, (value, version))
  }
  def get(key: os.Path): Option[String] = map.get(key)

  /** The content of a buffer, along with its version, if the editor gave one */
  def getWithVersion(key: os.Path): Option[(String, Option[Int])] =
    versioned.get(key) match {
      case Some((value, version)) => Some((value, Some(version)))
      case None                   => map.get(key).map((_, None))
    }
  def remove(key: os.Path): Unit = {
    map.remove(key)
    versioned.remove(key)
  }
  def contains(key: os.Path): Boolean = map.contains(key)

  def tokenEditDistance(
    module: GlobalSymbolIndex.Module,
    source: os.Path,
    snapshot: String,
    trees: Trees
  ): TokenEditDistance = {
    val bufferInput = source.toInputFromBuffers(this)
    tokenEditDistance0(module, bufferInput, snapshot, trees)
  }

  def tokenEditDistance(
    module: GlobalSymbolIndex.Module,
    source: SourcePath,
    snapshot: String,
    trees: Trees
  )(implicit ctx: SourcePath.Context): TokenEditDistance = {
    val bufferInput = source.toInputFromBuffers(this)
    tokenEditDistance0(module, bufferInput, snapshot, trees)
  }

  private def tokenEditDistance0(
    module: GlobalSymbolIndex.Module,
    bufferInput: Input.VirtualFile,
    snapshot: String,
    trees: Trees
  ): TokenEditDistance = {
    val snapshotInput = Input.VirtualFile(bufferInput.path, snapshot)
    TokenEditDistance(module, snapshotInput, bufferInput, trees).getOrElse(
      TokenEditDistance.NoMatch
    )
  }

  def asJson: Buffers.AsJson =
    Buffers.AsJson(
      map = map.toMap.map {
        case (k, v) =>
          (k.toString, v)
      }
    )
}

object Buffers {
  final case class AsJson(
    map: Map[String, String]
  )

  given JsonValueCodec[AsJson] =
    JsonCodecMaker.make
}
