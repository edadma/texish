package io.github.edadma.texish

/** One line of a decorated code listing, as it rides the vertical list: the line's content set `inset` in from the
  * left edge, on a strip `width` wide (the measure) that carries that line's slice of the listing's decoration — a
  * background fill, the side edges of a frame, a bar down the left. Consecutive strips touch exactly (each is one
  * leading tall, the leading split as a strut is), so the slices read as one continuous block, and because every line
  * is its own box a page break may fall between any two of them: each page's piece is still a decorated block. The
  * listing's first strip is grown upward and its last downward by the padding (and the frame's thickness), and only
  * they draw the frame's top and bottom edges. Where a break splits a listing, the strips on either side of the cut grow
  * by the padding too, so no line touches the edge of the tint, but the frame is left open there — its sides run to the
  * cut with no closing edge, the conventional mark of a block that continues. A strip does not know it ends a page
  * until the page is broken, so whatever breaks a vertical list (the page builder, `\columns`, `\vsplit`) asks
  * [[ListingStrip.cutPadding]] what a cut would add and passes the two sides through [[ListingStrip.closeCut]] and
  * [[ListingStrip.openCut]].
  */
class ListingStrip(
    inner: Box,
    val width: Double,
    val inset: Double,
    lineAscent: Double,
    lineDescent: Double,
    topExtra: Double,
    bottomExtra: Double,
    background: Color | Null,
    frame: Color | Null,
    frameWidth: Double,
    bar: Color | Null,
    barWidth: Double,
    /** Whether this strip opens (closes) its listing — the strip that draws the frame's top (bottom) edge. */
    val first: Boolean,
    val last: Boolean,
    /** The space between the decoration and the text, which a cut puts on both of its sides. */
    val padding: Double,
    /** Whether a break falls directly above (below) this strip, inside its listing. */
    val cutAbove: Boolean = false,
    val cutBelow: Boolean = false,
) extends ContentBox:
  // The strut's metrics, not the content's: a font's ascender can exceed a strut's 0.7 of the leading though no
  // glyph's ink does, and a strip taller than one leading would push the next one off by \lineskip, opening a seam.
  val ascent: Double   = lineAscent + topExtra + (if cutAbove then padding else 0.0)
  val descent: Double  = lineDescent + bottomExtra + (if cutBelow then padding else 0.0)
  val xAdvance: Double = width

  private def cut(above: Boolean, below: Boolean): ListingStrip =
    new ListingStrip(
      inner, width, inset, lineAscent, lineDescent, topExtra, bottomExtra, background, frame, frameWidth, bar, barWidth,
      first, last, padding, above, below,
    )

  def draw(t: Typesetter, x: Double, y: Double): Unit =
    box(t, x, y)
    val top = y - ascent
    // Every strip with another below it paints a hair past its foot, under the next strip's own paint: two fills that only
    // abut leave an anti-aliased seam in a rasteriser, and the tinted block would show a faint rule between lines.
    val h = if last || cutBelow then height else height + ListingStrip.Overlap
    if background != null then
      t.setColor(background)
      t.fillRect(x, top, width, h)
    if frame != null && frameWidth > 0 then
      t.setColor(frame)
      t.fillRect(x, top, frameWidth, h)                      // left edge
      t.fillRect(x + width - frameWidth, top, frameWidth, h) // right edge
      if first then t.fillRect(x, top, width, frameWidth)
      if last then t.fillRect(x, y + descent - frameWidth, width, frameWidth)
    if bar != null && barWidth > 0 then
      t.setColor(bar)
      t.fillRect(x, top, barWidth, h)
    inner.draw(t, x + inset, y)

  override def toString: String = s"ListingStrip(width=$width, inset=$inset, ascent=$ascent, descent=$descent, inner=$inner)"

object ListingStrip:
  /** How far a strip's paint reaches under the next one (points) — enough to close a rasteriser's seam, far less
    * than any strip's depth, so it never reaches the next line's glyphs. */
  val Overlap = 0.5

  /** The strip a break at item `i` of `v` would leave at the foot of the piece above, when that break falls inside a
    * listing: the last material before `i`, if it is a strip with more of its listing to come. */
  private def cutAt(v: collection.IndexedSeq[Box], i: Int): Option[(Int, ListingStrip)] =
    var j = i - 1
    while j >= 0 && (v(j).isSpace || Breakpoint.bookkeeping(v(j))) do j -= 1
    if j < 0 then None
    else
      v(j) match
        case s: ListingStrip if !s.last && !s.cutBelow => Some((j, s))
        case _                                         => None

  /** The height a break at item `i` of `v` adds to the piece above it: the padding, if the break cuts a listing. */
  def cutPadding(v: collection.IndexedSeq[Box], i: Int): Double = cutAt(v, i).fold(0.0)(_._2.padding)

  /** The piece above a break, padded at its foot if the break cut a listing. */
  def closeCut(piece: Vector[Box]): Vector[Box] =
    cutAt(piece, piece.length).fold(piece)((j, s) => piece.updated(j, s.cut(s.cutAbove, true)))

  /** The piece below a break, its leading discardables already dropped, padded at its head if the break cut a listing. */
  def openCut(piece: Vector[Box]): Vector[Box] =
    piece.headOption match
      case Some(s: ListingStrip) if !s.first && !s.cutAbove => piece.updated(0, s.cut(true, s.cutBelow))
      case _                                                => piece
