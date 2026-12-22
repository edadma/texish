package io.github.edadma.texish

/** A box set on the vertical list moved right by `shift` — how a box standing between paragraphs takes the alignment
  * of the `center` or `flushright` around it (see [[VerticalMode.align]]). Its extents are the box's own, with the
  * shift added to its width, so the list measures it as it now sits.
  */
class AlignedBox(val box: Box, val shift: Double) extends ContentBox:
  val ascent: Double   = box.ascent
  val descent: Double  = box.descent
  val width: Double    = box.width + shift
  val xAdvance: Double = box.xAdvance + shift

  def draw(t: Typesetter, x: Double, y: Double): Unit = box.draw(t, x + shift, y)

  override def toString: String = s"AlignedBox(shift=$shift, box=$box)"

/** An [[AlignedBox]] around a picture or an image, which stays one to the interline glue: such a box is walked past
  * when the glue before the next box is computed, aligned or not.
  */
class AlignedNoGlueBox(box: Box, shift: Double) extends AlignedBox(box, shift) with NoGlueBox
