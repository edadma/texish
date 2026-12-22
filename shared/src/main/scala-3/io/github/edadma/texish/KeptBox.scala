package io.github.edadma.texish

/** The body of a `\keeptogether`: a vertical box that no page break can enter, but that is otherwise spaced as if its
  * items stood on the list around it. A plain [[VBox]] is not: its height above the baseline is that of everything
  * down to its last line, so the interline glue before it falls back to `\lineskip` and the first line sits too close
  * to the text above, and at the head of a page it takes no topskip. Here the glue before the box is computed from its
  * first line and the glue after it from its last, however deep the glue that ends it (see [[VerticalMode.add]]).
  */
class KeptBox(rawBoxes: Seq[Box]) extends VBox(rawBoxes):

  /** The first item that takes part in spacing — a line, a rule, a picture — or None when the body holds none. */
  def firstLine: Option[Box] =
    boxes.iterator
      .filter(b => !b.isSpace && !b.isInstanceOf[ControlBox])
      .flatMap(b => KeptBox.of(b).fold(Some(b): Option[Box])(_.firstLine))
      .nextOption()

  override def toString: String = s"KeptBox(width=$width, height=$height, boxes=$boxes)"

object KeptBox:

  /** The kept group `box` is, whether or not it was moved to an alignment. */
  def of(box: Box): Option[KeptBox] = box match
    case k: KeptBox    => Some(k)
    case a: AlignedBox => of(a.box)
    case _             => None

  /** The box whose ascent the space above `box` is computed from: the first line of a kept group, else `box`. */
  def leading(box: Box): Box = of(box).flatMap(_.firstLine).getOrElse(box)

  /** Whether an item of the body belongs to the page and not to the group: a footnote, a float or a mark is found by
    * the page builder only on the page's own list, so it goes there, straight after the group.
    */
  def migrates(box: Box): Boolean = box match
    case _: InsertBox | _: FloatBox | _: MarkBox => true
    case _                                       => false
