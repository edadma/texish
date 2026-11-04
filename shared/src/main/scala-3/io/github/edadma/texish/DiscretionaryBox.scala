package io.github.edadma.texish

/** A discretionary break — the author's hook into the line breaker, modelled on TeX's `\discretionary`.
  *
  * It carries three pieces of horizontal material. When the breaker takes a break here, `pre` is appended to
  * the end of the line and `post` opens the next line (the usual case has `pre` a hyphen and `post` empty —
  * that is what `\-` produces). When no break is taken, `noBreak` shows instead, in line with the surrounding
  * text. All three are commonly empty or a single glyph: a zero-width break after a slash for URLs is
  * `\discretionary{}{}{}`, a soft hyphen is `\discretionary{-}{}{}`, and a compound that respells across the
  * break (German `ck` → `k-k`) uses all three.
  *
  * The box itself measures as its `noBreak` form, so a discretionary that survives into a context with no line
  * breaking (a bare `\hbox`) simply renders the unbroken material. Inside a paragraph the breaker resolves it
  * into real boxes — see [[KnuthPlass]] — and this box is never drawn. */
class DiscretionaryBox(val pre: Seq[Box], val post: Seq[Box], val noBreak: Seq[Box]) extends Box:
  val width: Double    = noBreak.map(_.width).sum
  val xAdvance: Double = noBreak.map(_.xAdvance).sum
  val ascent: Double   = if noBreak.isEmpty then 0 else noBreak.map(_.ascent).max
  val descent: Double  = if noBreak.isEmpty then 0 else noBreak.map(_.descent).max
  def isSpace: Boolean = false

  def draw(t: Typesetter, x: Double, y: Double): Unit =
    var currentX = x
    for b <- noBreak do
      b.draw(t, currentX, y)
      currentX += b.width

  /** This discretionary as it stands between the text runs `left` and `right`, with the kerns across it put
    * into its no-break material: unbroken, the letters on either side set exactly as they would with no
    * discretionary between them. An empty no-break form takes the kern between `left` and `right`; a single
    * run of no-break text kerns with each neighbour. Anything else is returned unchanged. */
  def kernedBetween(left: CharBox, right: CharBox): DiscretionaryBox =
    noBreak match
      case Seq() =>
        val k = left.kernBefore(right)
        if k == 0.0 then this else new DiscretionaryBox(pre, post, Seq(HSpaceBox(k)))
      case Seq(n: CharBox) if n.isPlain =>
        val k1   = left.kernBefore(n)
        val k2   = n.kernBefore(right)
        if k1 == 0.0 && k2 == 0.0 then this
        else
          val body = if k2 == 0.0 then n else n.newCharBoxBefore(n.text, right.text)
          new DiscretionaryBox(pre, post, if k1 == 0.0 then Seq(body) else Seq(HSpaceBox(k1), body))
      case _ => this

  override def toString: String = s"DiscretionaryBox(pre=$pre, post=$post, noBreak=$noBreak)"
