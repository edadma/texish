package io.github.edadma.texish

/** A breakpoint marker, as in TeX. A penalty occupies no space and draws nothing; it only tells the page builder how
  * desirable a break is at this position. A value at or above [[Penalty.Inhibit]] forbids a break here; a value at or
  * below [[Penalty.Force]] forces one. Like glue, a penalty is discardable — it is dropped at the top of a new page.
  */
class Penalty(val penalty: Int) extends ControlBox:
  val isSpace: Boolean = true

  override def toString: String = s"Penalty($penalty)"

object Penalty:
  /** Penalties at or above this value forbid a break. */
  val Inhibit = 10000

  /** Penalties at or below this value force a break. */
  val Force = -10000

/** The one rule every vertical breaker (the page builder, `\columns`, `\vsplit`) uses to decide whether a space is a
  * legal breakpoint: it is when the material before it is not itself discardable, as in TeX.
  *
  * Unlike TeX, the look back passes over bookkeeping points — marks and anchors (`\label`, `\index`, contents
  * entries, bookmarks, `\hypertarget`). They are invisible points that set nothing, so they must not change where a
  * page can end. In TeX a `\write` or `\mark` is non-discardable and makes the glue after it a legal break, which is
  * how a `\label` or `\index` written after a heading could strand the heading at the foot of a page: the heading's
  * `\nobreak` forbade the space below it, but the paragraph's own space after the label was legal again. Looking
  * through them, that space follows the heading's (discardable) space and is not a breakpoint; a space after a
  * label that follows a line of text still is, since the line is what it follows.
  */
object Breakpoint:

  /** Whether `b` is a bookkeeping point: zero-size, draws nothing visible, carries no material. */
  def bookkeeping(b: Box): Boolean = b match
    case _: MarkBox | _: AnchorBox => true
    case _                         => false

  /** Whether the item at `i` in `v` follows non-discardable material, looking back through bookkeeping points. */
  def followsMaterial(v: collection.IndexedSeq[Box], i: Int): Boolean =
    var j = i - 1
    while j >= 0 && bookkeeping(v(j)) do j -= 1
    j >= 0 && !v(j).isSpace
