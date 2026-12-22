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
    /** Whether the line is empty, or nothing but spaces: a break beside it drops it (see [[ListingStrip.closeCut]]). */
    val blank: Boolean,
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
      first, last, blank, padding, above, below,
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

  /** The nearest line of code to the strip at `j`, itself included, going by `step` through the same listing, or `j` when
    * the listing has none that way: its own first or last strip is never passed, so a listing keeps its edges. */
  private def codeFrom(v: collection.IndexedSeq[Box], j: Int, step: Int): Int =
    @scala.annotation.tailrec
    def loop(k: Int): Int =
      if k < 0 || k >= v.length then j
      else
        v(k) match
          case s: ListingStrip if !s.blank                                => k
          case s: ListingStrip if (if step < 0 then s.first else s.last) => j
          case b if b.isInstanceOf[ListingStrip] || b.isSpace || Breakpoint.bookkeeping(b) => loop(k + step)
          case _                                                          => j
    loop(j)

  /** What a break drops with the empty lines beside it: those lines and the space between, but nothing that only keeps
    * the books (a mark, an anchor), which has its effect wherever it lands. */
  private def droppable(b: Box): Boolean = b.isInstanceOf[ListingStrip] || b.isSpace

  /** The height a break at item `i` of `v` adds to the piece above it when it cuts a listing: the padding, less the
    * empty lines at the foot of the piece, which are dropped. */
  def cutPadding(v: collection.IndexedSeq[Box], i: Int): Double =
    cutAt(v, i).fold(0.0) { (j, s) =>
      s.padding - (codeFrom(v, j, -1) + 1 to j).iterator.map(v).filter(droppable).map(_.height).sum
    }

  /** The piece above a break. If the break cut a listing, the empty lines at its foot are dropped, as the space at a
    * break is, and the last line of code is padded. */
  def closeCut(piece: Vector[Box]): Vector[Box] =
    cutAt(piece, piece.length).fold(piece) { (j, _) =>
      val k = codeFrom(piece, j, -1)
      val s = piece(k).asInstanceOf[ListingStrip]
      (piece.take(k) :+ s.cut(s.cutAbove, true)) ++ piece.slice(k + 1, j + 1).filterNot(droppable) ++ piece.drop(j + 1)
    }

  /** The piece below a break, its leading discardables already dropped. If the break cut a listing, the empty lines at
    * its head are dropped too, and the first line of code is padded. */
  def openCut(piece: Vector[Box]): Vector[Box] =
    piece.headOption match
      case Some(s: ListingStrip) if !s.first && !s.cutAbove =>
        val k    = codeFrom(piece, 0, 1)
        val head = piece(k).asInstanceOf[ListingStrip]
        piece.take(k).filterNot(droppable) ++ (head.cut(true, head.cutBelow) +: piece.drop(k + 1))
      case _ => piece
