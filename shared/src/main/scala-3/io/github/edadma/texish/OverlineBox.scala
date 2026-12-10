package io.github.edadma.texish

/** \overline{…} in text: the content with a rule across its full width, `gap` above its ink, the bar of an
  * active-low signal name. Unlike the underline, the bar sits outside the content's own height, so the box grows by
  * the gap and the rule — the line it is set on makes room for the bar instead of letting it touch the line above.
  */
class OverlineBox(t: Typesetter, val inner: Box, val thickness: Double, val gap: Double, color: Color = null)
    extends SameBox(inner):
  val overlineColor: Color = Option(color) getOrElse t.currentColor

  override def ascent: Double = inner.ascent + gap + thickness

  def draw(comp: Typesetter, x: Double, y: Double): Unit =
    inner.draw(comp, x, y)
    // bracket the pen change so the bar's width and colour don't leak into later strokes
    t.gsave()
    t.setLineWidth(thickness)
    t.setColor(overlineColor)
    val barY = y - inner.ascent - gap - thickness / 2
    t.drawLine(x, barY, x + width, barY)
    t.grestore()

  override def toString: String = s"OverlineBox(thickness=$thickness, gap=$gap, inner=$inner)"
