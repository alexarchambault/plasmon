package plasmon.ide

import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.JsonCodecMaker
import plasmon.render.JsonCodecs.given

final class EditorState(
  val buffers: Buffers,
  var focusedDocument: Option[os.Path],
  val fingerprints: MutableMd5Fingerprints,
  val trees: Trees
) {

  /** @param onDisk
    *   the file content on disk, or `None` if the file doesn't exist there yet (a file the editor
    *   just created, not saved yet)
    */
  def updateFocusedDocument(path: os.Path, onDisk: Option[String], inEditor: String): Unit = {
    focusedDocument = Some(path)
    // Update md5 fingerprint from file contents on disk
    for (text <- onDisk)
      fingerprints.add(path, text)
    // Update in-memory buffer contents from LSP client
    buffers.put(path, inEditor)
  }
  def closed(path: os.Path): Unit = {
    buffers.remove(path)
    trees.didClose(path)
  }

  def asJson: EditorState.AsJson =
    EditorState.AsJson(
      buffers = buffers.asJson,
      focusedDocument = focusedDocument,
      fingerprints = fingerprints.asJson,
      trees = trees.asJson
    )
}

object EditorState {
  final case class AsJson(
    buffers: Buffers.AsJson,
    focusedDocument: Option[os.Path],
    fingerprints: MutableMd5Fingerprints.AsJson,
    trees: Trees.AsJson
  )

  given JsonValueCodec[AsJson] =
    JsonCodecMaker.make
}
