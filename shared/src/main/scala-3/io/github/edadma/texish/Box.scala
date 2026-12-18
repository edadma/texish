package io.github.edadma.texish

trait Box:
  def ascent: Double

  def descent: Double

  def height: Double = ascent + descent

  def width: Double

  def isSpace: Boolean

  def xAdvance: Double

  def draw(t: Typesetter, x: Double, y: Double): Unit

  /** Where this box's ink starts and ends horizontally, measured from its left edge. A box's width is its advance,
    * which for text carries the side bearings of its first and last glyphs; these trim them off, so a picture
    * sized to its ink ends at the letter, not at the white space the font leaves beside it. Everything that is not
    * text inks its whole width. (Vertically a box's ascent and descent are already its ink.) */
  def inkLeft: Double  = 0.0
  def inkRight: Double = width

  def box(t: Typesetter, x: Double, y: Double, color: String = "red"): Unit =
    if t.debug then
      t.setColor(Color("blue"))
      t.drawLine(x, y, x + width - 1, y)
      t.setColor(Color(color))
      t.drawRect(x, y - ascent, width - 1, height - 1)
end Box
