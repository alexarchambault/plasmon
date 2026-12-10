package plasmon.pc

import com.google.gson.{JsonElement, JsonObject}

import scala.jdk.CollectionConverters.*

// Based on https://github.com/scalameta/metals/blob/0ad0bc184f82dbd178d01f76913ea6bdfa98db14/metals/src/main/scala/scala/meta/internal/metals/InlayHintsOptions.scala#L3-L22

/** Which kinds of inlay hints the presentation compilers are asked for (none by default) */
final case class InlayHintsOptions(options: Map[InlayHintsOption, Boolean]) {
  def inferredType: Boolean =
    options.getOrElse(InlayHintsOption.InferredType, false)
  def implicitConversions: Boolean =
    options.getOrElse(InlayHintsOption.ImplicitConversions, false)
  def implicitArguments: Boolean =
    options.getOrElse(InlayHintsOption.ImplicitArguments, false)
  def typeParameters: Boolean =
    options.getOrElse(InlayHintsOption.TypeParameters, false)
  def byNameParameters: Boolean =
    options.getOrElse(InlayHintsOption.ByNameParameters, false)
  def namedParameters: Boolean =
    options.getOrElse(InlayHintsOption.NamedParameters, false)
  def hintsInPatternMatch: Boolean =
    options.getOrElse(InlayHintsOption.HintsInPatternMatch, false)
  def closingLabels: Boolean =
    options.getOrElse(InlayHintsOption.ClosingLabels, false)
  def hintsXRayMode: Boolean =
    options.getOrElse(InlayHintsOption.HintsXRayMode, false)

  def enabled: Seq[InlayHintsOption] =
    InlayHintsOption.all.filter(options.getOrElse(_, false))

  /** These options, updated with those of `other` */
  def ++(other: InlayHintsOptions): InlayHintsOptions =
    InlayHintsOptions(options ++ other.options)
}

object InlayHintsOptions {

  def empty: InlayHintsOptions = InlayHintsOptions(Map.empty)

  /** From a command line value, like `inferred-types,implicit-arguments`, or `all` */
  def parse(input: String): Either[String, InlayHintsOptions] = {
    val elems = input.split(',').map(_.trim).filter(_.nonEmpty).toSeq
    val parsed = elems.flatMap {
      case "all"  => InlayHintsOption.all.map(Right(_))
      case "none" => Nil
      case other  => Seq(InlayHintsOption.parse(other).toRight(other))
    }
    val unrecognized = parsed.collect { case Left(name) => name }
    if (unrecognized.isEmpty)
      Right(InlayHintsOptions(parsed.collect { case Right(opt) => opt -> true }.toMap))
    else
      Left(
        s"Unrecognized inlay hint kind(s): ${unrecognized.mkString(", ")} " +
          s"(expected all, none, or some of ${InlayHintsOption.all.map(_.id).mkString(", ")})"
      )
  }

  /** From settings, the way Metals reads them: `{"inferredTypes": {"enable": true}, …}`
    *
    * Plain booleans are accepted too (`{"inferredTypes": true, …}`). Kinds that aren't mentioned
    * are left out, so that the result can be applied over the current options.
    */
  def fromJson(json: JsonObject): InlayHintsOptions = {
    def enabled(elem: JsonElement): Option[Boolean] =
      if (elem.isJsonPrimitive && elem.getAsJsonPrimitive.isBoolean)
        Some(elem.getAsBoolean)
      else if (elem.isJsonObject)
        Option(elem.getAsJsonObject.get("enable")).flatMap(enabled)
      else
        None
    val options = for {
      (key, value) <- json.entrySet.asScala.toSeq.map(e => (e.getKey, e.getValue))
      opt          <- InlayHintsOption.parse(key).toSeq
      value0       <- enabled(value).toSeq
    } yield opt -> value0
    InlayHintsOptions(options.toMap)
  }
}
