package io.github.edadma.texish

/** A vertical rule. It occupies `thickness` of horizontal space. A dimension left unspecified is running: it takes
  * its ascent or depth from the enclosing [[HBox]], which replaces the rule with a concrete [[RuleBox]] at build
  * time (so a `\vrule` in a table cell spans that cell's height). A dimension given explicitly is kept and also
  * counts toward the line's own size. Until resolved it draws nothing.
  */
class VRule(
    t: Typesetter,
    val thickness: Double,
    val color: Color,
    val fixedAscent: Option[Double] = None,
    val fixedDescent: Option[Double] = None,
) extends NoGlueBox:
  def this(t: Typesetter, thickness: Double) = this(t, thickness, t.currentColor)
  require(thickness >= 0, "rule thickness is non-negative")

  val width: Double    = thickness
  val ascent: Double   = fixedAscent.getOrElse(0.0)
  val descent: Double  = fixedDescent.getOrElse(0.0)
  val xAdvance: Double = thickness

  /** This rule resolved to a concrete rule: its explicit dimensions kept, the running ones taken from the given
    * line height (ascent above the baseline, descent below). */
  def sized(a: Double, d: Double): RuleBox =
    new RuleBox(t, thickness, fixedAscent.getOrElse(a), fixedDescent.getOrElse(d), color)

  def draw(t: Typesetter, x: Double, y: Double): Unit = () // unresolved: nothing to draw
