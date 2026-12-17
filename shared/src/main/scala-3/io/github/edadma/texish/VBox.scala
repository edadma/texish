package io.github.edadma.texish

/** A vertical box: a column of boxes stacked top to bottom. The two concrete kinds differ only in where the
  * reference point — the baseline by which the box aligns with its neighbours — falls. Total height and the drawing
  * are identical; only the height/depth split differs. See [[VBox]] and [[VTop]].
  */
abstract class VerticalBox(rawBoxes: Seq[Box]) extends ContentBox:

  // As in TeX, a rule with no width of its own runs to the width of the box it sits in: the widest of the other
  // items. With nothing else to set the width it keeps its fallback.
  private val fixedWidth: Option[Double] =
    rawBoxes.filter { case r: RuleBox => !r.running; case _ => true }.map(_.width).filter(_ > 0).maxOption
  val boxes: Seq[Box] = rawBoxes.map {
    case r: RuleBox if r.running && fixedWidth.isDefined => r.withWidth(fixedWidth.get)
    case b                                               => b
  }

  val width: Double          = if boxes.isEmpty then 0 else boxes.map(_.width).max
  override val height: Double = boxes.map(_.height).sum
  val xAdvance: Double       = width

  def draw(t: Typesetter, x: Double, y: Double): Unit =
    box(t, x, y)

    var currentY = if boxes.isEmpty then y else y - ascent + boxes.head.ascent
    var list     = boxes
    // the top of the last box drawn that has height, where an anchor after it puts its destination
    var lastTop = y - ascent

    while list.nonEmpty do
      val box = list.head

      box match
        case a: AnchorBox => a.drawAnchor(t, x, lastTop)
        case _ =>
          box.draw(t, x, currentY)
          if !box.isSpace && box.height > 0 then lastTop = currentY - box.ascent
      currentY += box.descent

      val tail = list.tail

      if tail.nonEmpty then currentY += tail.head.ascent

      list = tail

/** A \vbox: the reference point sits on the last line's baseline, so the box's depth is that last line's depth. This
  * is the usual vertical box, the one the page builder ships.
  */
class VBox(rawBoxes: Seq[Box]) extends VerticalBox(rawBoxes):

  // TeX's rule for a vbox's depth: it is the depth of the last box, but zero when the list ends in glue or a
  // kern — the reference point is then the very bottom of the box. So a vbox ending in \vss (the lifted "A" of
  // the LaTeX logo, say) rides entirely above the baseline instead of hanging below it.
  val descent: Double = if boxes.nonEmpty && !boxes.last.isSpace then boxes.last.descent else 0.0
  val ascent: Double  = height - descent

  override def toString: String = s"VBox(width=$width, height=$height, boxes=$boxes)"

/** A \vtop: the reference point sits on the first line's baseline, so the box's height is just that first line's
  * height and everything below it counts as depth — useful for top-aligning material against surrounding text.
  */
class VTop(rawBoxes: Seq[Box]) extends VerticalBox(rawBoxes):

  val ascent: Double  = if boxes.isEmpty then 0 else boxes.head.ascent
  val descent: Double = height - ascent

  override def toString: String = s"VTop(width=$width, height=$height, boxes=$boxes)"
