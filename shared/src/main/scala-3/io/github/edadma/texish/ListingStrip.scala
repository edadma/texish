package io.github.edadma.texish

/** One line of a decorated code listing, as it rides the vertical list: the line's content set `inset` in from the
  * left edge, on a strip `width` wide (the measure) that carries that line's slice of the listing's decoration — a
  * background fill, the side edges of a frame, a bar down the left. Consecutive strips touch exactly (each is one
  * leading tall, the leading split as a strut is), so the slices read as one continuous block, and because every line
  * is its own box a page break may fall between any two of them: each page's piece is still a decorated block. The
  * listing's first strip is grown upward and its last downward by the padding (and the frame's thickness), and only
  * they draw the frame's top and bottom edges; where a page break splits a listing, the pieces are left open at the
  * break — sides and fill run to the cut with no closing edge, the conventional mark of a block that continues.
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
) extends ContentBox:
  // The strut's metrics, not the content's: a font's ascender can exceed a strut's 0.7 of the leading though no
  // glyph's ink does, and a strip taller than one leading would push the next one off by \lineskip, opening a seam.
  val ascent: Double   = lineAscent + topExtra
  val descent: Double  = lineDescent + bottomExtra
  val xAdvance: Double = width

  def draw(t: Typesetter, x: Double, y: Double): Unit =
    box(t, x, y)
    val top = y - ascent
    // Every strip but the last paints a hair past its foot, under the next strip's own paint: two fills that only
    // abut leave an anti-aliased seam in a rasteriser, and the tinted block would show a faint rule between lines.
    val h = if last then height else height + ListingStrip.Overlap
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
