package io.github.edadma.texish

/** A horizontal list packaged as a box. `extent`, when given, is a height and depth the box is packaged to — at
  * least its content's — as TeX packages each cell of an alignment row to the row's height and depth; a running
  * `\vrule` in the box then spans that, not just the box's own content.
  */
class HBox(rawBoxes: Seq[Box], extent: Option[(Double, Double)] = None) extends ContentBox:

  // The line's height comes from its real content; a \vrule then runs to that height. Computing ascent/descent
  // from the boxes first means a running vrule never inflates the line — it spans whatever the content sets — while
  // a vrule with an explicit height or depth contributes exactly that, as in TeX.
  // Spaces and glue are excluded: in a horizontal list they contribute width only, as in TeX. (Glue reports
  // its natural size as `descent` so that vertical stacking advances by it; that must not leak into a line's
  // depth — inter-atom math glue inflating a numerator's descent was exactly that leak.)
  private val sizing          = rawBoxes.filterNot(_.isSpace)
  // As in TeX, a box's height and depth start at zero and grow to the largest content value, so a rule with a
  // negative depth (a raised bar) leaves the box's depth at 0 rather than making it negative.
  private val naturalAscent   = if sizing.isEmpty then 0d else 0d max sizing.map(_.ascent).max
  private val naturalDescent  = if sizing.isEmpty then 0d else 0d max sizing.map(_.descent).max
  val ascent: Double          = extent.fold(naturalAscent)(naturalAscent max _._1)
  val descent: Double         = extent.fold(naturalDescent)(naturalDescent max _._2)

  /** This box packaged to (at least) the given height and depth, its running rules re-resolved to them. */
  def packagedTo(height: Double, depth: Double): HBox = new HBox(rawBoxes, Some((height, depth)))
  val boxes: Seq[Box]  = rawBoxes.map { case v: VRule => v.sized(ascent, descent); case b => b }
  val width: Double    = boxes.map(_.width).sum
  val xAdvance: Double = boxes.map(_.xAdvance).sum

  // The ink of the row is the union of its inked boxes' ink, each at its place along the row; spaces and glue mark
  // nothing. A row with no inked box keeps its whole width, as any other box does.
  private lazy val inkSpan: (Double, Double) =
    var x  = 0.0
    var lo = Double.PositiveInfinity
    var hi = Double.NegativeInfinity
    for b <- boxes do
      if !b.isSpace && (b.width > 0 || b.height > 0) then
        lo = lo min (x + b.inkLeft)
        hi = hi max (x + b.inkRight)
      x += b.width
    if lo > hi then (0.0, width) else (lo, hi)

  override def inkLeft: Double  = inkSpan._1
  override def inkRight: Double = inkSpan._2

  def draw(t: Typesetter, x: Double, y: Double): Unit =
    // The first line drawn on a page sets the body baseline a fragment renderer aligns an inline formula by:
    // `y` here is the true line baseline, even for a fraction whose own glyphs all sit off it. The outermost
    // line box draws before any nested one, and the recorder keeps the first value, so this is that line.
    t.recordBodyBaseline(y)
    box(t, x, y)
    var currentX = x
    for box <- boxes do
      box.draw(t, currentX, y)
      currentX += box.width

  override def toString: String =
    s"HBox(width=$width, height=$height, ascent=$ascent, descent=$descent, boxes=$boxes)"
