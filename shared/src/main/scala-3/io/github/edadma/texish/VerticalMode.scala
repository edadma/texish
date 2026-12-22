package io.github.edadma.texish

import scala.collection.mutable.ArrayBuffer

//import pprint.pprintln

abstract class VerticalMode extends ListBoxBuilder:

  protected val measure: Box => Double = _.height
  protected val skip: Double => Box    = VSpaceBox(_)

  /** When set, `add` appends boxes without synthesising interline glue before them, because the caller is feeding
    * a run that already carries its glue (e.g. a page's overflow re-contributed after a break). Off for ordinary
    * contribution, where each box's interline glue is computed from the box before it.
    */
  protected var preglued = false

  /** Cutouts active on this galley — figures that running text flows around. They persist as paragraphs are added
    * (a tall figure wraps the paragraphs that follow it) and are cleared when the galley is shipped out.
    */
  val cutouts = ArrayBuffer[Cutout]()

  /** The galley's current natural height: the top of whatever is contributed next, in galley coordinates. Interline
    * glue is already materialised as a box in the list (see `add`), so the plain sum of item heights is exact, and
    * it is the vertical position a paragraph or a freshly registered cutout starts from.
    */
  def naturalHeight: Double = boxes.iterator.map(_.height).sum

  /** The galley height at which `anchor` sits — the summed heights of the boxes before it — or None once the anchor
    * is gone from the list, which happens when the figure it marks has shipped with its page. Resolving the cutout
    * top this way, from the live list, is what keeps a wrap aligned with its figure across a page break.
    */
  private def positionOf(anchor: Box): Option[Double] =
    var acc = 0.0
    val it  = boxes.iterator
    while it.hasNext do
      val b = it.next()
      if b eq anchor then return Some(acc)
      acc += b.height
    None

  /** The `[top, bottom]` band a cutout currently occupies, or None if its anchor has shipped away. Resolving the top
    * from the live list — rather than a coordinate frozen when the cutout was registered — is what keeps a wrap
    * aligned with its figure: a fixed top drifts the moment a page break pads a fresh topskip above the figure.
    */
  def cutoutBand(c: Cutout): Option[(Double, Double)] =
    positionOf(c.anchor).map(top => (top, top + c.height))

  /** Set by an [[IgnoreDepth]] (`\nointerlineskip`) and cleared by the next box: TeX's `\prevdepth = -1000pt`, under
    * which no interline glue goes before that box.
    */
  private var ignoreDepth = false

  /** The box the interline glue before a new box is computed from, or null when there is none — the list is empty,
    * or TeX's `\prevdepth` is -1000pt. An `\hrule` sets it so (tex.web §1056: a rule appended in vertical mode sets
    * `prev_depth := ignore_depth`), and glue, kerns and control items leave it as they found it, so the search stops at a rule but walks
    * past glue. Images and pictures are not boxes to TeX's \prevdepth here and are walked past as well. A kept group
    * ([[KeptBox]]) is looked into: its last line is what the next one is spaced from.
    */
  protected def previousBox: Box | Null =
    if ignoreDepth then null
    else
      def last(items: collection.Seq[Box]): Option[Box] =
        items.reverseIterator.flatMap { b =>
          KeptBox.of(b) match
            case Some(kept)                                        => last(kept.boxes)
            case _ if b.isInstanceOf[ControlBox] || b.isSpace      => None
            case _ if b.isInstanceOf[RuleBox]                      => Some(b)
            case _ if b.isInstanceOf[NoGlueBox]                    => None
            case _                                                 => Some(b)
        }.nextOption()

      last(boxes) match
        case Some(_: RuleBox) | None => null
        case Some(b)                 => b

  override infix def add(box: Box): Unit =
    box match
      case _: IgnoreDepth =>
        ignoreDepth = true
        return
      case _ =>

    // Control items (penalties, marks) are invisible to interline-glue insertion (TeX's \prevdepth tracks boxes,
    // not penalties), so the previous item for baseline purposes is the last non-control one. The glue still goes
    // after a penalty, giving the order box-penalty-glue-box: a break at the glue is then illegal (discardable
    // predecessor) and the penalty alone decides breakability between the two boxes.
    // TeX's \prevdepth tracks the depth of the last BOX on the list, not the last item: glue, kerns and penalties
    // pass through it. So the interline glue before a new box is computed from that last box even when an explicit
    // \vskip sits between them — the \vskip then ADDS to the leading rather than replacing it. (The earlier code
    // read the last item, so a \vskip suppressed the interline and jammed the next line up against the previous.)
    val prevBox = previousBox
    val leading = KeptBox.leading(box)

    if !box.isInstanceOf[ControlBox] && !box.isSpace then ignoreDepth = false

    if !preglued && !box.isInstanceOf[ControlBox] && !leading.isInstanceOf[NoGlueBox] && !box.isSpace && (prevBox ne null) then
      val baselineskip = t.getGlue("baselineskip") - prevBox.descent - leading.ascent
      val skip =
        // TeX (§679): \lineskip only when the gap is LESS than \lineskiplimit. Lines that exactly touch — strutted
        // table rows, whose struts are one baselineskip tall — get a zero baselineskip glue, so a \vrule in one
        // row meets the rule in the next.
        if baselineskip.naturalSize < t.getNumber("lineskiplimit") then t.getGlue("lineskip")
        else baselineskip

      super.add(skip)
    end if

    super.add(if preglued then box else align(box))

  /** A box contributed between paragraphs, moved to where `\leftskip` and `\rightskip` would put a line of its width —
    * so a picture, a `\railroad` diagram or an `\hbox` in `center` is centred, and in `flushright` set to the right,
    * as a line of text there is. Only when `\leftskip` stretches infinitely, which is what those environments set:
    * everywhere else a box between paragraphs sits at the left edge as it always has. The room left over is shared
    * between the two skips as a line's would be, in proportion to their stretch of the higher order. A box as wide as
    * the measure — every line of a paragraph — is left alone, as is a rule, which spans the measure by design.
    *
    * Only the page's own galley aligns ([[alignsBoxes]]): the list inside a `\vbox` is the box's business, and
    * aligning its rows against `\hsize` would widen the box and then misplace it as a whole.
    */
  protected def alignsBoxes: Boolean = false

  protected def align(box: Box): Box =
    box match
      case _ if !alignsBoxes                          => box
      case _: ControlBox | _: RuleBox | _: AlignedBox => box // a control item includes a float or an insert
      case _ if box.isSpace || box.width <= 0         => box
      case _ =>
        val ls = t.getGlue("leftskip")
        if ls.stretchOrder < 1 then box
        else
          val rs    = t.getGlue("rightskip")
          val extra = t.getNumber("hsize") - ls.naturalSize - rs.naturalSize - box.width
          if extra <= 0.001 then box
          else
            val order = math.max(ls.stretchOrder, rs.stretchOrder)
            val left  = if ls.stretchOrder == order then ls.stretch else 0.0
            val right = if rs.stretchOrder == order then rs.stretch else 0.0
            val shift = ls.naturalSize + (if left + right > 0 then extra * left / (left + right) else 0.0)
            if shift <= 0.001 then box
            else
              box match
                case _: NoGlueBox => AlignedNoGlueBox(box, shift)
                case _            => AlignedBox(box, shift)
