package io.github.edadma.texish

import io.github.edadma.texish.opentype.{GlyphPlacement, Gpos, HebrewShaping, JoiningForm, PairKerning}

/** A run of text set in one font and colour. Latin text takes the plain path: the backend measures and
  * draws the string directly. Several scripts need the engine to place glyphs itself, and all end at the
  * same positioned-glyph drawing.
  *
  * Hebrew niqqud are combining marks: the letters carry their own advances, and each mark is positioned by
  * a font anchor relative to its base (see the GPOS shaper).
  *
  * Arabic letters take a contextual shape — initial, medial, final or isolated — chosen from their
  * neighbours. When this box carries the resolved `JoiningForm` of each character (decided in memory
  * order by the paragraph reorderer) and the font shapes Arabic, the box runs the characters through the
  * GSUB shaper: composition substitutions may split a dotted letter into a dotless skeleton plus a separate
  * dot, then the skeleton takes its connecting form.
  *
  * Indic scripts (Devanagari, Bengali, …) are left to right, so they carry no pre-resolved forms; the box
  * detects the script from the text and, when the font shapes it, runs the Indic shaper — clustering, conjunct
  * and half-form substitution, the pre-base vowel-sign reordering, and vowel-sign variant selection.
  *
  * Small caps set in a font that has no dedicated small-caps cut go the same way: when the run's font is an
  * ordinary roman standing in for small caps and carries the OpenType `smcp` feature, the box runs its letters
  * through that feature, so the lowercase letters become small capitals and the capitals are left as they are.
  *
  * In every case the resulting glyphs are laid out by their own advances, and any marks (Hebrew points,
  * Arabic dots, Indic below-base signs) are placed by the shared GPOS mark shaper.
  *
  * Left-to-right text in one font is pair-kerned, as TeX kerns from a font's metrics: each adjacent pair of
  * glyphs takes the font's kern for it (see [[io.github.edadma.texish.opentype.PairKerning]]), in the measured
  * width and in the drawing alike. The kern applies between glyphs as set, so a ligature kerns with its
  * neighbours as one glyph; nothing kerns across a change of font, size or colour, which ends the box, nor
  * across a space, which is glue between boxes. Scripts the engine shapes itself (Arabic, Indic, pointed
  * Hebrew) are left as their shapers place them; synthesized small capitals are kerned after substitution.
  *
  * `trailingKern` is the kern between this box's last glyph and the first glyph of the box that follows it,
  * for a word the line breaker has split at a hyphenation point: unbroken, the pieces set exactly as the
  * whole word would. Broken, the line's last piece is re-set with its hyphen, which kerns against the hyphen. */
class CharBox(
    t: Typesetter,
    val text: String,
    val font: Font,
    val color: Color,
    val forms: Array[JoiningForm],
    val trailingKern: Double = 0.0,
) extends ContentBox:
  def this(t: Typesetter, text: String, font: Font, color: Color) = this(t, text, font, color, null)
  def this(t: Typesetter, text: String) = this(t, text, t.currentFont, t.currentColor, null)

  /** Whether this run is set in a monospace face, and so is never hyphenated (see [[Typesetter.isMonospace]]). */
  def monospace: Boolean = t.isMonospace(font)

  private val rf = font.renderFont.asInstanceOf[t.RenderFont]

  // All-small-caps in a real small-caps cut: the cut's lowercase slots hold the small capitals, so the capitals are
  // set from them by lowercasing. The run's `text` stays as the source wrote it (an index key, a search, a copy).
  private val lowersToSmallcaps: Boolean = font.allSmallcaps && !font.syntheticSmallcaps

  private def setForm(s: String): String =
    if !lowersToSmallcaps then s
    else
      val sb = new java.lang.StringBuilder(s.length)
      var i  = 0
      while i < s.length do
        val cp = s.codePointAt(i)
        sb.appendCodePoint(Character.toLowerCase(cp))
        i += Character.charCount(cp)
      sb.toString

  /** The characters as drawn: `text`, with capitals lowercased into the small-caps cut when the run is all small
    * capitals in such a cut. */
  val setText: String = setForm(text)

  // The shaped glyph run — the glyphs to draw after the script's substitutions — when the box needs the
  // engine to place glyphs: an Arabic run whose joining forms the paragraph reorderer resolved, or a
  // Devanagari run detected from the text. Otherwise null, and the box draws as ordinary text.
  private val shapedGlyphs: Array[Int] =
    if text.isEmpty then null
    else if forms != null then
      t.gsubShaper(rf) match
        case Some(gs) =>
          val nominal = Array.tabulate(text.length)(i => t.glyphIndex(rf, text.charAt(i).toInt))
          gs.shape(nominal, forms)
        case None => null
    else
      t.indicShaper(rf) match
        case Some(sh) if sh.handles(text) =>
          val cps = Array.tabulate(text.length)(i => text.charAt(i).toInt)
          sh.shape(cps, cp => t.glyphIndex(rf, cp))
        case _ =>
          // Synthesized small caps: an ordinary roman standing in for an unloaded small-caps cut turns its
          // lowercase letters into small capitals through the font's `smcp` feature. Capitals, figures and
          // punctuation the feature does not cover pass through unchanged; a font without the feature falls to
          // the plain path and sets the ordinary letters.
          if font.syntheticSmallcaps then
            t.smcpShaper(rf) match
              case Some(gs) =>
                def nominal(s: String) = Array.tabulate(s.length)(i => t.glyphIndex(rf, s.charAt(i).toInt))
                if !font.allSmallcaps then gs.applyFeatureByTag(nominal(text), "smcp")
                else if t.hasCapsToSmallcaps(gs) then
                  // Each capital goes to its small capital through `c2sc`, then the run goes through `smcp` for the
                  // lowercase. `c2sc` is applied to capitals alone: faces map figures and punctuation through it
                  // too, and those must set exactly as they do under \smallcaps.
                  var run = nominal(text)
                  var i   = 0
                  while i < text.length do
                    if Character.isUpperCase(text.charAt(i)) then run = gs.applyFeatureByTagAt(run, "c2sc", i)
                    i += 1
                  gs.applyFeatureByTag(run, "smcp")
                else
                  t.reportNoCapsToSmallcaps(font)
                  gs.applyFeatureByTag(nominal(text.toLowerCase(java.util.Locale.ROOT)), "smcp")
              case None =>
                t.reportNoSmallcaps(font)
                null
          else if HebrewShaping.hasHebrew(text) then
            // A font cut for pointed Hebrew draws a letter and the point inside it as one glyph and gives no
            // anchor for placing that point on its own, so its composition feature has to run or the dagesh
            // sets beside its letter. A face that positions every point by anchor carries no such feature and
            // has no shaper here, leaving the plain mark-placing path exactly as it was.
            t.hebrewShaper(rf) match
              case Some(gs) =>
                val cps = Array.tabulate(text.length)(i => text.charAt(i).toInt)
                HebrewShaping.shape(cps, cp => t.glyphIndex(rf, cp), gs.applyFeatureByTag(_, "ccmp"))
              case None => null
          else null

  /** The glyphs drawn for a run the engine shaped (synthesized small capitals, Arabic, Indic), or null for a run
    * set as a plain string. */
  private[texish] def shapedGlyphIds: Array[Int] = shapedGlyphs

  // Placement of each shaped glyph: where the marks attach to their bases (GPOS), or a run of bare advances
  // when the font has no mark positioning. Computed once for both metrics and drawing.
  private val shapedPlaces: Array[GlyphPlacement] =
    if shapedGlyphs == null then null
    else
      t.markShaper(rf) match
        case Some(sh) => sh.position(shapedGlyphs)
        case None     => Array.fill(shapedGlyphs.length)(GlyphPlacement(false, -1, 0.0, 0.0))

  // The run split for glyph fallback: the primary font over the codepoints it has, the fallback font over the rest.
  // Only the plain path is segmented — a script-shaped run (Arabic/Indic) or one carrying combining marks (Hebrew
  // niqqud) keeps its single font. A run the primary font covers whole comes back as one segment, unchanged, so
  // ordinary Latin text pays only a coverage scan and behaves exactly as before.
  private val marked: Boolean = text.nonEmpty && Bidi.hasMarks(text)
  private val segments: Array[(String, Font)] =
    if text.isEmpty || shapedGlyphs != null || marked then Array((text, font))
    else t.coverageSegments(setText, font)
  private val segMetrics: Array[TextExtents] =
    segments.map((s, f) => t.getTextExtents(s, f.renderFont.asInstanceOf[t.RenderFont]))

  /** Whether the run is set as a plain string — not script-shaped and carrying no combining marks — so that it
    * can be re-set with more text appended (a hyphen at a line break) and still kern as one run. */
  def isPlain: Boolean = shapedGlyphs == null && !marked

  // The kern after each codepoint of each plain segment, in points, or null for a segment with no kerned pair
  // (and for every segment of a shaped or marked run, which takes its own path).
  private val segKerns: Array[Array[Double]] =
    if shapedGlyphs != null || marked then Array.fill(segments.length)(null)
    else segments.map((s, f) => CharBox.kerns(t, s, f))

  // The kern after each shaped glyph, in points, or null: only synthesized small capitals are kerned here — the
  // glyphs are Latin, so the font's kerns apply to them after substitution exactly as to plain text.
  private val shapedKerns: Array[Double] =
    if shapedGlyphs == null || !font.syntheticSmallcaps || text.isEmpty then null
    else
      t.pairKerning(rf) match
        case Some(pk) =>
          val adj = pk.adjustments(shapedGlyphs)
          if adj == null then null else adj.map(_ * font.size / pk.unitsPerEm)
        case None => null

  // The box width is the pen advance, not the ink bounding box. The advance carries the glyphs' side
  // bearings, so one box sets flush after the next exactly as the font intends — and manual \kern between
  // pieces of text (as in the \TeX logo) lands on the same metrics it would in TeX. Using the ink width
  // instead silently dropped the leading and trailing side bearings of every run; justification mostly hid
  // it, but exact character spacing did not survive. The ink box still gives the vertical extents below.
  // A plain run measures by the sum of its segments' advances; a shaped run by its base glyphs' advances.
  override val width: Double =
    if shapedGlyphs == null then
      var w = 0.0
      var i = 0
      while i < segMetrics.length do
        w += segMetrics(i).xAdvance
        if segKerns(i) != null then w += segKerns(i).sum
        i += 1
      w + trailingKern
    else
      // A glyph carries its own advance unless it is a mark that attaches to another glyph, which is drawn
      // relative to that one and so adds nothing of its own. Attachment, not mark class, is the test: a
      // font's attached marks have a zero advance anyway, but Indic scripts also carry *spacing* subjoined
      // forms that the font classes as marks while giving them a real width — the Telugu subscript in క్క
      // advances 421 units — and dropping that width would let the next syllable overlap this one.
      var w = 0.0
      var i = 0
      while i < shapedGlyphs.length do
        if shapedPlaces(i).attach < 0 then w += t.glyphExtents(rf, shapedGlyphs(i)).xAdvance
        if shapedKerns != null then w += shapedKerns(i)
        i += 1
      w + trailingKern
  override val xAdvance: Double = width
  val ascent: Double            = segMetrics.map(m => -m.yBearing).max        // tallest segment ascent
  val descent: Double           = segMetrics.map(m => m.height + m.yBearing).max // deepest segment descent
  override val height: Double   = ascent + descent

  // The ink trims the first glyph's left side bearing and the last glyph's right one, from the backend's ink
  // extents of the first and last segments. A shaped run, or one with no ink at all (a space), keeps its advance.
  private def inked: Boolean =
    shapedGlyphs == null && segMetrics.nonEmpty && segMetrics.head.width > 0 && segMetrics.last.width > 0
  override def inkLeft: Double = if inked then segMetrics.head.xBearing else 0.0
  override def inkRight: Double =
    if !inked then width
    else
      val last = segMetrics.last
      width - trailingKern - (last.xAdvance - last.xBearing - last.width)

  def draw(t: Typesetter, x: Double, y: Double): Unit =
    box(t, x, y, "purple")

    if text.nonEmpty then
      t.setColor(color)
      // A synthetic-bold font is drawn emboldened; the setting is cleared again once the run is drawn.
      t.embolden = font.emboldenWidth
      if shapedGlyphs != null then
        t.setFont(font)
        drawPositioned(shapedGlyphs, shapedPlaces, x, y)
      else if marked then
        val mrf = font.renderFont.asInstanceOf[t.RenderFont]
        t.setFont(font)
        t.markShaper(mrf) match
          case Some(shaper) => drawMarked(t, mrf, shaper, x, y)
          case None         => t.drawString(setText, x, y)
      else
        // Plain path: draw each font-run at the running pen, so fallback glyphs come from their own font.
        var cx = x
        var i  = 0
        while i < segments.length do
          t.setFont(segments(i)._2)
          t.embolden = segments(i)._2.emboldenWidth
          if segKerns(i) == null then
            t.drawString(segments(i)._1, cx, y)
            cx += segMetrics(i).xAdvance
          else cx = drawKerned(segments(i)._1, segments(i)._2, segKerns(i), cx, y)
          i += 1
      t.embolden = 0.0

  /** Draw a positioned glyph run: a base advances the pen and is drawn at the cursor; a mark advances
    * nothing and is drawn relative to the origin of the glyph it attaches to, so a vowel point or a
    * decomposed letter-dot sits under, over or inside its base. The glyphs are already in visual order, so
    * a left-to-right pass is correct. */
  private def drawPositioned(glyphs: Array[Int], places: Array[GlyphPlacement], x: Double, y: Double): Unit =
    val originX = new Array[Double](glyphs.length)
    val originY = new Array[Double](glyphs.length)
    var cursor  = x
    var i       = 0
    while i < glyphs.length do
      val p = places(i)
      val (ox, oy) =
        if p.attach >= 0 then (originX(p.attach) + p.dxEm * font.size, originY(p.attach) - p.dyEm * font.size)
        else (cursor, y)
      t.drawGlyph(rf, glyphs(i), ox, oy)
      originX(i) = ox
      originY(i) = oy
      // The pen moves by the glyph's own advance unless the glyph attached to another, in which case it was
      // drawn relative to that one and the pen stays where it was. See the note on width above: a mark class
      // alone does not mean weightless, and a spacing subjoined form must move the pen.
      if p.attach < 0 then cursor += t.glyphExtents(rf, glyphs(i)).xAdvance
      if shapedKerns != null then cursor += shapedKerns(i)
      i += 1

  /** Draw a kerned plain segment: the string is drawn in pieces split after each kerned codepoint, each piece
    * at the pen as moved by the pieces before it and the kerns between them. Returns the pen after it. */
  private def drawKerned(s: String, f: Font, kerns: Array[Double], x: Double, y: Double): Double =
    val frf   = f.renderFont.asInstanceOf[t.RenderFont]
    var cx    = x
    var start = 0
    var ci    = 0
    var k     = 0
    while ci < s.length do
      ci += Character.charCount(s.codePointAt(ci))
      if kerns(k) != 0.0 || ci == s.length then
        val piece = s.substring(start, ci)
        t.drawString(piece, cx, y)
        cx += t.getTextExtents(piece, frf).xAdvance + kerns(k)
        start = ci
      k += 1
    cx

  /** Draw a run of Hebrew text with combining marks: map the characters to glyphs, position the marks by
    * the GPOS shaper, and hand off to the positioned-glyph drawing. */
  private def drawMarked(t: Typesetter, rf: t.RenderFont, shaper: Gpos, x: Double, y: Double): Unit =
    val cpBuf = scala.collection.mutable.ArrayBuffer.empty[Int]
    var ci    = 0
    while ci < text.length do
      val cp = text.codePointAt(ci)
      cpBuf += cp
      ci += Character.charCount(cp)
    val glyphs = cpBuf.toArray.map(cp => t.glyphIndex(rf, cp))
    drawPositioned(glyphs, shaper.position(glyphs), x, y)

  def newCharBox(s: String): CharBox = new CharBox(t, s, font, color)

  /** A sibling box of this run's font and colour that is followed, unbroken, by `next` — the pieces of a word
    * split at its hyphenation points. Its width carries the kern between its last glyph and `next`'s first. */
  def newCharBoxBefore(s: String, next: String): CharBox = new CharBox(t, s, font, color, null, pairKern(s, next))

  /** The kern between this box's last glyph and `next`'s first, as if the two were one run: zero unless both are
    * plain runs of the same font and colour. Used where something that sets nothing when unbroken — a
    * discretionary — stands between two pieces of one word. */
  def kernBefore(next: CharBox): Double =
    if !next.isPlain || next.font != font || next.color != color then 0.0 else pairKern(text, next.text)

  // The kern between the last character of `s` and the first of `next`, set in this box's font.
  private def pairKern(s: String, next: String): Double =
    if !isPlain || s.isEmpty || next.isEmpty then 0.0
    else
      val last  = s.codePointBefore(s.length)
      val first = next.codePointAt(0)
      val pair  = setForm(new String(Character.toChars(last)) + new String(Character.toChars(first)))
      // The pair is kerned only where both characters come from this box's own font and plain path.
      val segs = t.coverageSegments(pair, font)
      if segs.length != 1 || segs(0)._2 != font || Bidi.hasMarks(pair) then 0.0
      else
        val ks = CharBox.kerns(t, pair, font)
        if ks == null then 0.0 else ks(0)

  /** A sibling box of this run's font and colour carrying per-character joining forms — used by the paragraph
    * reorderer to hand a visual-order Arabic run the forms it resolved in memory order. */
  def newCharBox(s: String, forms: Array[JoiningForm]): CharBox = new CharBox(t, s, font, color, forms)

  override def toString: String =
    s"CharBox(ascent=$ascent, descent=$descent, width=$width, typeface=${font.typeface}, \"$text\")"

object CharBox:

  /** The kern after each codepoint of `s` set in `f`, in points, or null when no pair of it kerns — the font
    * kerns nothing, the text holds a right-to-left character (its string is in visual order, and a right-to-left
    * face kerns in logical order), or it simply has no kerned pair. */
  def kerns(t: Typesetter, s: String, f: Font): Array[Double] =
    if s.length < 2 || Bidi.hasRtl(s) then null
    else
      val frf = f.renderFont.asInstanceOf[t.RenderFont]
      t.pairKerning(frf) match
        case None => null
        case Some(pk) =>
          val n      = s.codePointCount(0, s.length)
          val glyphs = new Array[Int](n)
          var ci     = 0
          var k      = 0
          while ci < s.length do
            val cp = s.codePointAt(ci)
            glyphs(k) = t.glyphIndex(frf, cp)
            ci += Character.charCount(cp)
            k += 1
          val adj = pk.adjustments(glyphs)
          if adj == null then null else adj.map(_ * f.size / pk.unitsPerEm)
