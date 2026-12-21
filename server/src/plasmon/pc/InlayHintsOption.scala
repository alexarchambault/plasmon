package plasmon.pc

// Based on https://github.com/scalameta/metals/blob/0ad0bc184f82dbd178d01f76913ea6bdfa98db14/metals/src/main/scala/scala/meta/internal/metals/InlayHintsOptions.scala#L38-L47

/** A kind of inlay hint, that can be turned on or off */
sealed abstract class InlayHintsOption(
  /** Name of the option in settings, the same as in Metals ones (`"inlayHints": {<name>: …}`) */
  val name: String
) extends Product with Serializable {

  /** Name of the option on the command line (`--inlay-hints <id>,…`) */
  def id: String =
    name.flatMap(c => if (c.isUpper) "-" + c.toLower else c.toString)
}

object InlayHintsOption {
  case object InferredType        extends InlayHintsOption("inferredTypes")
  case object ImplicitConversions extends InlayHintsOption("implicitConversions")
  case object ImplicitArguments   extends InlayHintsOption("implicitArguments")
  case object TypeParameters      extends InlayHintsOption("typeParameters")
  case object ByNameParameters    extends InlayHintsOption("byNameParameters")
  case object NamedParameters     extends InlayHintsOption("namedParameters")
  case object HintsInPatternMatch extends InlayHintsOption("hintsInPatternMatch")
  case object ClosingLabels       extends InlayHintsOption("closingLabels")
  case object HintsXRayMode       extends InlayHintsOption("hintsXRayMode")

  val all: Seq[InlayHintsOption] = Seq(
    InferredType,
    ImplicitConversions,
    ImplicitArguments,
    TypeParameters,
    ByNameParameters,
    NamedParameters,
    HintsInPatternMatch,
    ClosingLabels,
    HintsXRayMode
  )

  /** From its command line id or its settings name */
  def parse(input: String): Option[InlayHintsOption] =
    all.find(opt => opt.id == input || opt.name == input)
}
