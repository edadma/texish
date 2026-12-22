package io.github.edadma.texish

import io.github.edadma.texish.parser.Value

import scala.collection.mutable.ListBuffer

/** Builds the main vertical list and breaks it into pages.
  *
  * Pages break only at legal breakpoints, following TeX's rules: at a glue whose predecessor is non-discardable, or
  * at a penalty below [[Penalty.Inhibit]] — except that marks and anchors are looked through when finding a glue's
  * predecessor (see [[Breakpoint]]). A penalty at or below [[Penalty.Force]] ships the current page
  * immediately. When a page overflows, the latest legal breakpoint that still fits is chosen (first-fit); the break
  * item and any discardables after it are dropped, so a new page never starts with stray space.
  *
  * Footnotes arrive as zero-size [[InsertBox]] items whose content nonetheless occupies page height: every fitting
  * decision counts an insert's content (plus the separator above the footnote block, once) against the page, and
  * shipout moves the content to the foot of the page below the separator rule.
  */
class PageMode(t: Typesetter) extends VBoxBuilder(t):

  // a box between paragraphs on the page takes the alignment of a `center` or `flushright` around it
  override protected def alignsBoxes: Boolean = true

  private val FootnoteRuleHeight = 0.4
  private val FootnoteRuleWidth  = 2 * t.in
  private val FootnoteRuleGap    = 2.6 // breathing room between the rule and the first footnote, as in TeX

  private var topskipDone = false

  /** Height of the separator the shipout places above the footnote block: the footnotesep space, the rule, and
    * the gap below the rule.
    */
  private def separatorSize: Double =
    t.getGlue("footnotesep").naturalSize + FootnoteRuleHeight + FootnoteRuleGap

  /** Height a stack of float blocks adds to a page once shipped: the floats' own heights, the floatsep glue between
    * each adjacent pair, and the textfloatsep glue separating the whole block from the body. Zero when empty.
    */
  private def floatStackSize(heights: collection.Seq[Double]): Double =
    if heights.isEmpty then 0
    else heights.sum + (heights.length - 1) * t.getGlue("floatsep").naturalSize + t.getGlue("textfloatsep").naturalSize

  /** Height the floats among `items` add to a page once shipped: the top-float stack plus the bottom-float stack,
    * each with its own separators.
    */
  private def floatAreaSize(items: collection.Seq[Box]): Double =
    floatStackSize(items.collect { case f: FloatBox if f.edgeTop => f.content.height }) +
      floatStackSize(items.collect { case f: FloatBox if !f.edgeTop => f.content.height })

  /** The height above its first baseline of a note's content — the ascent its opening line contributes across the
    * boundary from the note before it. A footnote is a \vbox, whose own ascent measures to its LAST baseline, so
    * the first line's ascent has to be read from the head box directly.
    */
  private def firstBaselineAscent(box: Box): Double = box match
    case v: VerticalBox => v.boxes.headOption.map(_.ascent).getOrElse(v.ascent)
    case _              => box.ascent

  /** Interline glue laid between one footnote and the next, so their baselines are a footnote-baselineskip apart —
    * the same rule VerticalMode applies between two lines of one note, computed here with the note's stored leading
    * because the baselineskip in force at shipout is the body's, not the footnote's.
    */
  // Interline glue between one footnote and the next: exactly enough that their baselines are one footnote-leading
  // apart, uniformly. This does NOT apply TeX's \lineskip fallback, on purpose — a note that opens with a tall
  // glyph (an accented capital, say `És`) has an ascent larger than the leading, which would drive the fallback
  // and pad that one gap wider than the rest, so a stack of cross-references spaces unevenly. Letting the glue go
  // negative tucks the tall glyph into the descender space of the line above (harmless in a footnote) and keeps
  // every baseline the same distance apart, which is what makes the apparatus read as one even block.
  private def interNoteGlue(prev: InsertBox, cur: InsertBox): Double =
    cur.leading - prev.content.descent - firstBaselineAscent(cur.content)

  /** Height a footnote block built from these inserts occupies, apart from the separator: each note's content, plus
    * the interline glue leading each note off the one before it.
    */
  private def notesHeight(inserts: collection.Seq[InsertBox]): Double =
    if inserts.isEmpty then 0.0
    else
      var total = inserts.head.content.height
      var prev  = inserts.head

      for cur <- inserts.tail do
        total += interNoteGlue(prev, cur) + cur.content.height
        prev = cur

      total

  /** Page height the given items will occupy once shipped: their own heights, the footnote block carried by any
    * inserts among them (plus the footnote separator, once), and the top-float area (floats plus their spacing).
    */
  private def shippedSize(items: collection.Seq[Box]): Double =
    val inserts = items.collect { case ins: InsertBox => ins }

    items.map(measure).sum + (if inserts.isEmpty then 0 else notesHeight(inserts) + separatorSize) + floatAreaSize(items)

  override def clear(): Unit =
    super.clear()
    topskipDone = false

  /** How far below its first baseline a box contributed next may reach and still end on this page, given the
    * ascent of its first line. The space above that baseline is what `add` will spend on it: the topskip on an empty
    * page (or the box's own ascent, if taller), otherwise the interline glue that puts the baseline one
    * baselineskip below the previous box's — or lineskip plus the ascent where that glue would fall under
    * lineskiplimit, and the bare ascent after a rule. Everything already on the page, footnotes and floats
    * included, is counted by the same rule the overflow check uses. Material that is split by hand to fill the rest
    * of the page — the columns of a multi-column block — is sized against this. `alongside` is material that will join
    * the page alongside that box (the footnotes the columns carry), counted as the page would count it.
    */
  def roomBelowNextBaseline(ascent: Double, alongside: Seq[Box] = Nil): Double =
    settle()
    val above =
      if !topskipDone then math.max(t.getGlue("topskip").naturalSize, ascent)
      else
        previousBox match
          case null => ascent
          case prev: Box =>
            val gap = t.getGlue("baselineskip").naturalSize - prev.descent - ascent

            if gap < t.getNumber("lineskiplimit") then t.getGlue("lineskip").naturalSize + ascent
            else t.getGlue("baselineskip").naturalSize - prev.descent

    t.getNumber("vsize") - shippedSize(boxes ++ alongside) - above

  /** How tall a box contributed next may be and still end on this page (TeX's `\pagegoal` less `\pagetotal`), for a
    * box at least a baselineskip tall: everything already on the page, footnotes and floats included, is counted as
    * the overflow check counts it, less the lineskip interline glue such a box gets below the previous one. On an
    * empty page it is the whole `vsize` (a box taller than topskip takes no pad). Material split by hand to fill the
    * rest of the page — a framed box cut with `\vsplit` — is sized against this.
    */
  def roomForBox: Double =
    val lineskip = t.getGlue("lineskip").naturalSize

    // A space that overflowed is waiting for material (see `add`), and the break it implies has not been taken. This
    // is a query — `\pageroom` is read while a value is being computed, where a page must not ship — so the page is
    // measured as it will stand once that break is taken: what the break carries starts the next page.
    pendingBreak match
      case None =>
        val above = if !topskipDone || previousBox == null then 0.0 else lineskip
        t.getNumber("vsize") - shippedSize(boxes) - above
      case Some(i) =>
        val carried = ListingStrip.openCut(boxes.drop(i).dropWhile(_.isSpace).toVector)
        val first   = carried.find(b => !b.isSpace && !b.isInstanceOf[ControlBox])
        val pad     = first.fold(0.0)(b => (t.getGlue("topskip").naturalSize - KeptBox.leading(b).ascent) max 0)
        val above   = if first.isEmpty then 0.0 else lineskip
        t.getNumber("vsize") - shippedSize(carried) - pad - above

  /** Where the page would break now if it overflows — None when it does not, or has no legal break. */
  private def pendingBreak: Option[Int] =
    if shippedSize(boxes) > t.getNumber("vsize") then chooseBreak() else None

  /** Whether anything that takes room is on the page yet — a box, as opposed to glue, penalties and marks. */
  def hasContent: Boolean = boxes.exists(b => !b.isSpace && !b.isInstanceOf[ControlBox])

  override infix def add(box: Box): Unit =
    box match
      case p: Penalty if p.penalty <= Penalty.Force =>
        settle()
        if nonEmpty then newpage()
        flushFloats()

      // a float that prefers "here" placement stays inline at this point when the current page can still hold its
      // block; otherwise it falls back to its next listed edge (and then floats like any top/bottom insert). With
      // no further preference it floats to the top, so a here-only float that does not fit is never lost — the
      // plain-TeX \midinsert rule, "leave it here if it fits, else turn it into a \topinsert".
      // A float kept here is held off the text around it by \intextsep above and below, as LaTeX sets one; at the
      // head of a page there is no text above, so no space either.
      // (A here float is never set ahead of an earlier float still waiting for a page: that would put them out of order,
      // so while any wait it goes to its edge with them.)
      case f: FloatBox if f.placement.headOption.contains('h') =>
        val sep = t.getGlue("intextsep")
        def gap = Glue(sep.naturalSize, sep.stretch, sep.shrink, sep.stretchOrder, sep.shrinkOrder)
        settle()
        if deferred.isEmpty && shippedSize(boxes) + f.content.height + 2 * sep.naturalSize <= t.getNumber("vsize") then
          if hasContent then add(gap)
          add(f.content)
          add(gap)
        else
          val rest = f.placement.tail
          add(new FloatBox(f.content, if rest.isEmpty then List('t') else rest))

      // An edge float that the current page cannot hold waits for the next page, and the text after it goes on
      // filling this one — as LaTeX defers a float to its next top. Before 0.34.9 the float stayed on the vertical
      // list, so the page broke above it and every line after it went over with it, leaving the foot of the page
      // blank. A float that arrives while others wait queues behind them, so floats keep their order. On a page
      // holding nothing yet, a float is taken whatever its size, so one taller than a page is never put off for ever.
      case f: FloatBox =>
        settle()
        val empty = !hasContent && !boxes.exists(_.isInstanceOf[FloatBox])
        if !empty && (deferred.nonEmpty || shippedSize(boxes :+ f) > t.getNumber("vsize")) then deferred += f
        else super.add(f)

      case _ =>
        super.add(box)

        // topskip: when the page's first box arrives, pad above it so the first baseline sits at the same
        // place on every page, however tall that line happens to be; a line taller than topskip gets no pad.
        // Inserted at contribution time so the overflow check below sees the true page size.
        //
        // A topskip with stretch is TeX's: the pad is glue that stretches with the page (and never a breakpoint), and
        // its stretch counts in the page's badness. That is what plain TeX's \raggedbottom sets (`10pt plus 60pt`):
        // under raggedbottom the fil at the foot soaks up the slack, so the stretch is never seen, but it lets a page
        // end a few lines short at little cost, and so lets a penalty — a listing's blank-line bonus, say — choose
        // a better break nearby. A rigid topskip (the default) pads as a rigid space, as it always did.
        if !topskipDone && !box.isSpace && !box.isInstanceOf[ControlBox] then
          val topskip = t.getGlue("topskip")
          val pad     = topskip.naturalSize - KeptBox.leading(box).ascent

          if topskip.stretch > 0 then insert(length - 1, Glue(pad max 0, topskip.stretch, 0, topskip.stretchOrder).noBreak)
          else if pad > 0 then insert(length - 1, VSpaceBox(pad))
          topskipDone = true

        // Only material fires a break, as in TeX, whose page builder acts when a box arrives rather than on glue or a
        // penalty. A space that overflows the page waits on the list: the break it implies is still found when the
        // next box makes the page overflow (or the page is ended — see settle), but until then an \addpenalty can
        // still put a no-break above it, which is how an item set below something is kept with it. An empty line inside
        // a decorated listing waits too: a break beside it drops it and pads the next line of code, so that line must be
        // on the list when the break is taken.
        val waits = box match
          case s: ListingStrip => s.blank && !s.last
          case _               => box.isSpace
        if !waits && shippedSize(boxes) > t.getNumber("vsize") then breakPage()

  /** Break the page now if what is on it overflows: a space that overflowed has been left waiting for material (see
    * `add`), and whatever ends the page, or places material by the room left on it, must see the page as that
    * material would. Called only where a page may ship — never from a query such as `roomForBox`, which `\pageroom`
    * runs while a value is being computed.
    */
  def settle(): Unit =
    if shippedSize(boxes) > t.getNumber("vsize") then breakPage()

  /** The page is overfull: ship everything before the latest legal breakpoint whose page content still fits, and
    * carry the rest onto the next page. If no legal breakpoint fits, the latest legal one is used anyway (the page
    * ships overfull and is reported by glue setting); with no legal breakpoint at all the material simply
    * accumulates until one arrives.
    */
  private def breakPage(): Unit =
    chooseBreak() match
      case None =>
      case Some(i) =>
        val carried = ListingStrip.openCut(boxes.drop(i).dropWhile(_.isSpace).toVector)
        val kept    = boxes.take(i).toVector

        // a listing cut by the break is padded on both sides of it
        dropRightInPlace(boxes.length)
        boxes ++= ListingStrip.closeCut(kept)
        newpage()
        // the break item and any discardables after it vanish at the page top; re-adding through add lets
        // material spanning several pages cascade into further breaks. The carried boxes already hold the
        // interline glue computed when they were first contributed, so re-adding must not synthesize it again
        // (that doubled the leading of the first carried line pair); preglued suppresses the second insertion.
        val saved = preglued
        preglued = true
        try carried.foreach(this.add)
        finally preglued = saved

  /** Contribute the raw list of a vertical builder — its boxes with the interline glue between them already in place,
    * glue still flexible — as if each item had been contributed here: the interline glue before its first box is
    * computed against what the page holds, and the list's own glue is kept after that, not synthesised again.
    * `\keeptogether` sets a body too tall for one page this way, so it breaks across pages as it would have loose.
    */
  def contributeList(items: Seq[Box]): Unit =
    val saved = preglued
    var first = true
    try
      for b <- items do
        preglued = saved || !first
        add(b)
        if first && !b.isSpace && !b.isInstanceOf[ControlBox] then first = false
    finally preglued = saved

  /** Contribute the body of a `\keeptogether`: whole on this page if it fits, on the next if it does not, or loose —
    * from `raw`, its list with the glue still flexible — when no page could hold it. `migrating` are the footnotes,
    * floats and marks taken out of it, which go on the page's own list after it; the footnotes are counted with it,
    * since they must stand on the same page.
    */
  def addKept(kept: KeptBox, migrating: Seq[Box], raw: Seq[Box]): Unit =
    val vsize = t.getNumber("vsize")
    val notes = migrating.filter(_.isInstanceOf[InsertBox])
    val first = KeptBox.leading(kept)
    val pad   = (t.getGlue("topskip").naturalSize - first.ascent) max 0

    if pad + shippedSize(kept +: notes) > vsize then contributeList(raw)
    else
      settle()
      // the glue before a rule or a picture is none; before a line it is what puts its baseline in place
      val room =
        if first.isInstanceOf[NoGlueBox] then vsize - shippedSize(boxes ++ notes)
        else roomBelowNextBaseline(first.ascent, notes) + first.ascent
      if hasContent && room < kept.height then t.newpage()
      t.add(kept)
      migrating.foreach(t.add)

  /** Whether the page could break at item `i`: a penalty below [[Penalty.Inhibit]], or a glue that follows material. */
  private def legal(i: Int): Boolean =
    boxes(i) match
      case p: Penalty => p.penalty < Penalty.Inhibit
      case g: Glue    => !g.nobreak && Breakpoint.followsMaterial(boxes, i)
      case _          => false

  /** The item an overfull page breaks at, by cost (see below), or None when it has no legal break. */
  private def chooseBreak(): Option[Int] =
    val vsize = t.getNumber("vsize")

    // sizes(i) is the shipped height of boxes(0 until i), i.e. the page if we break at item i — including the
    // footnote content of any inserts and the top floats in the prefix, by the same rule the overflow check in
    // add uses, and the padding the break would add at the foot of a listing it cuts
    val heights = boxes.scanLeft(0.0)(_ + measure(_))

    // notes(i) is the footnote-block height of boxes(0 until i): each note's content plus the interline glue that
    // leads it off the note before it — accumulated with the running previous insert, since that glue is pairwise
    val notes                = new Array[Double](boxes.length + 1)
    var noteAcc              = 0.0
    var prevNote: InsertBox  = null
    for i <- boxes.indices do
      boxes(i) match
        case ins: InsertBox =>
          noteAcc += (if prevNote == null then ins.content.height else interNoteGlue(prevNote, ins) + ins.content.height)
          prevNote = ins
        case _ =>
      notes(i + 1) = noteAcc

    def sizes(i: Int): Double =
      heights(i) + (if notes(i) > 0 then notes(i) + separatorSize else 0) + floatAreaSize(boxes.take(i)) +
        ListingStrip.cutPadding(boxes, i)

    // The break is chosen by cost, as in TeX, rather than by taking the latest legal break that happens to fit.
    // The cost of breaking at item i is the page's badness there plus the penalty at the break: badness measures
    // how hard the page glue must work to reach vsize — stretching when the content is short, shrinking when it
    // overruns — and a positive penalty makes a discouraged break less attractive even when it fits. A page that
    // cannot reach vsize because it would overrun beyond the available shrink is infeasible. The least-cost
    // feasible break wins; ties go to the later break, so a page still carries as much as it can. On a rigid text
    // page (interline glue has no stretch) every fitting break is equally bad, so ties alone pick the latest one
    // that fits — exactly the old first-fit — and the cost model only changes the outcome where glue can flex or a
    // penalty intervenes.
    val glueStretch = boxes.scanLeft(0.0)((a, b) => a + (b match { case g: Glue if g.stretchOrder == 0 => g.stretch; case _ => 0.0 }))
    val glueShrink  = boxes.scanLeft(0.0)((a, b) => a + (b match { case g: Glue if g.shrinkOrder == 0 => g.shrink; case _ => 0.0 }))
    val canFill     = boxes.scanLeft(false)((a, b) => a || (b match { case g: Glue => g.stretchOrder >= 1; case _ => false }))
    val canShrinkInf = boxes.scanLeft(false)((a, b) => a || (b match { case g: Glue => g.shrinkOrder >= 1; case _ => false }))

    val Infeasible = Double.PositiveInfinity

    def cost(i: Int): Double =
      val natural = sizes(i)
      val badness =
        if natural <= vsize then
          val short = vsize - natural
          if canFill(i) || short <= 1e-6 then 0.0
          else if glueStretch(i) <= 1e-6 then 10000.0
          else math.min(10000.0, 100.0 * math.pow(short / glueStretch(i), 3))
        else
          val over = natural - vsize
          if canShrinkInf(i) then 0.0 // a \vss in the prefix absorbs any overrun
          else if over <= glueShrink(i) + 1e-6 && glueShrink(i) > 1e-6 then
            math.min(10000.0, 100.0 * math.pow(over / glueShrink(i), 3))
          else Infeasible
      val penalty = boxes(i) match { case p: Penalty => p.penalty.toDouble; case _ => 0.0 }
      if badness == Infeasible then Infeasible else badness + penalty

    // descending, so the first occurrence of the minimum cost is the latest break among ties
    val legalDescending = ((boxes.length - 1) to 1 by -1).filter(legal)

    legalDescending.filter(cost(_) < Infeasible).minByOption(cost).orElse(legalDescending.headOption)

  /** The document is ending: ship whatever remains, but only if something does — a document that just ejected
    * its last page must not get a trailing blank one. Shipping goes through newpage (and so getDocument) like
    * every other page, never through whatever mode happens to sit under this one on the stack.
    */
  override def done(): Unit =
    pop
    settle()

    if nonEmpty then
      // end of document, as plain TeX's \bye does with \vfill\eject: the final page is under-full, so cap it
      // with an infinite fil to soak up the slack and keep its content at the top — otherwise a flush-bottom
      // page (raggedbottom == 0) would justify, stretching the small interparagraph glue down the whole page.
      // When raggedbottom is set, result already appends this fil to every page, so don't add a second one.
      if t.getNumber("raggedbottom") == 0 then super.add(FilGlue)
      newpage()

    flushFloats()

  def newpage(): Unit =
    // a cutout whose figure ships with this page is finished; one whose figure is carried to the next page is not
    // among these boxes and survives, its band re-derived from the figure's position there. No coordinate rebasing
    // is needed: cutout tops are resolved from the live galley, not stored absolutely (see Cutout).
    cutouts.filterInPlace(c => !boxes.exists(_ eq c.anchor))

    // record this page's marks before shipping, so shipout-time material (running headers) reads them: topmark
    // is the previous page's botmark, and a markless page inherits it for firstmark and botmark too, as in TeX.
    // The two mark streams (\mark and \submark) are recorded the same way into their own three variables, so a
    // two-sided head can read the division from one and the subdivision from the other — see MarkBox.
    //
    // A fourth variable, head<stream>mark, names the mark in force at the TOP of the page: the first mark set before
    // the page's first legal breakpoint, or topmark when there is none. The material before that breakpoint cannot be
    // parted from the page's top, so a mark in it belongs to a heading the page opens with (a heading is its line, a
    // \nobreak and the marks after it, and the first break comes only after a line of the text it heads). A heading
    // further down sits below a breakpoint, so its mark does not change what the page's top belongs to, as firstmark
    // would.
    val firstBreak = boxes.indices.find(legal).getOrElse(boxes.length)

    def record(prefix: String, marks: Seq[String], opening: Seq[String]): Unit =
      val top = t.get(s"bot${prefix}mark") match
        case Some(Value.Text(s)) => s
        case _                   => ""

      // Global, as TeX's marks are and as pageno is: a page can ship while a group is open (a float's or a box's,
      // whose \par flushes the paragraph before it), and a local assignment would be undone when that group closed —
      // the next page would then read the mark of a page or more before as its topmark, and a markless page under a
      // new section would carry the old section's name in its head.
      t.setGlobal(s"top${prefix}mark", top)
      t.setGlobal(s"first${prefix}mark", marks.headOption.getOrElse(top))
      t.setGlobal(s"bot${prefix}mark", marks.lastOption.getOrElse(top))
      t.setGlobal(s"head${prefix}mark", opening.headOption.getOrElse(top))

    def stream(sub: Boolean, items: collection.Seq[Box]): Seq[String] =
      items.collect { case m: MarkBox if m.sub == sub => m.text }.toSeq

    val top = boxes.take(firstBreak)

    record("", stream(false, boxes), stream(false, top))
    record("sub", stream(true, boxes), stream(true, top))

    // cross-references resolve here too: a label or a contents entry learns its folio from the page it ships on.
    // pageno is still the shipping page's number at this point (DocumentMode advances it after the add). The walk
    // descends through the page's boxes: a label or \addcontentsline inside a float or footnote (e.g. the
    // \caption/\label of a figure, which ride a \centerline hbox inside the float's vbox rather than migrating to
    // the page's vertical list) ships on this page too and must learn the same folio. The same holds for a wrapped
    // figure's caption, which rides inside the OverlayBox the wrap anchors at this point.
    //
    // Each records the page twice: as a number (pageno) and as printed — \thepage expanded now, while the page ships,
    // as LaTeX's \label and \addcontentsline write \thepage to the .aux file at shipout. A front matter that redefines
    // \thepage as roman records "iv", a sectioned manual "6-2". It is expanded only when something on the page needs
    // it, so a page with no label or contents entry runs no user macro.
    val pageno       = t.getNumber("pageno").toInt
    lazy val printed = t.folio

    // A contents line, or an outline-only bookmark, also learns here the destination name its links and outline item
    // jump to and its place in shipping order: both are known only now, as the page ships.
    def resolve(box: Box): Unit = box match
      case l: LabelBox    => t.references.setPage(l.name, pageno, printed)
      case e: TocMarkBox =>
        val i = t.references.recordList(e.list, e.level, e.number, e.title, pageno, printed)
        e.anchorName = t.references.entryDest(e.list, i)
        e.seq = t.outlineSeq
        t.outlineSeq += 1
      case b: BookmarkBox =>
        b.anchorName = s"bookmark:${t.outlineSeq}"
        b.seq = t.outlineSeq
        t.outlineSeq += 1
      case f: FloatBox    => resolve(f.content)
      case ins: InsertBox => resolve(ins.content)
      case o: OverlayBox  => resolve(o.content)
      case v: VerticalBox => v.boxes.foreach(resolve)
      case h: HBox        => h.boxes.foreach(resolve)
      case _              =>

    boxes.foreach(resolve)

    t.getDocument add result
    clear()

    // the floats that waited for a page head the new one, in order, ahead of the text carried onto it; any the new
    // page cannot hold wait again
    if deferred.nonEmpty then
      val waiting = deferred.toList
      deferred.clear()
      waiting.foreach(add)

  /** Edge floats the page they arrived on could not hold, waiting in order for the next page (see `add`). */
  private val deferred = ListBuffer[FloatBox]()

  /** Ship every waiting float before a forced page break completes, on pages of their own, as LaTeX's `\clearpage`
    * does — a float never crosses into the next division (a chapter opens with `\eject`), and before 0.34.9, when a
    * float rode the vertical list, no float could cross a forced break either. */
  private def flushFloats(): Unit =
    while deferred.nonEmpty || (!hasContent && boxes.exists(_.isInstanceOf[FloatBox])) do
      if t.getNumber("raggedbottom") == 0 then super.add(FilGlue)
      newpage()

  override def result: Box =
    // the floats and inserts come out of the body and reappear around it. The page is assembled top to bottom as
    // top floats, body, footnotes, bottom floats — the order TeX/LaTeX use: top floats head the page above a
    // textfloatsep space, footnotes sit at the foot of the text below the separator rule, and bottom floats sink
    // below them. The body is built short by exactly the height all three areas take, so the page stays vsize tall.
    val topFloats   = boxes.collect { case f: FloatBox if f.edgeTop => f.content }.toList
    val botFloats   = boxes.collect { case f: FloatBox if !f.edgeTop => f.content }.toList
    val noteInserts = boxes.collect { case ins: InsertBox => ins }.toList

    boxes.filterInPlace(b => !b.isInstanceOf[FloatBox] && !b.isInstanceOf[InsertBox])

    // ragged bottoms trade vertical justification for never stretching the page's own glue: the fil soaks up
    // all the slack, so content stays at its natural spacing and short pages end quietly
    if t.getNumber("raggedbottom") != 0 then super.add(FilGlue)

    // a float stack with its blocks separated by floatsep and the textfloatsep that holds it off the body — placed
    // before the body for a top stack, after it for a bottom stack
    def floatStack(floats: List[Box], top: Boolean): List[Box] =
      if floats.isEmpty then Nil
      else
        val sep     = VSpaceBox(t.getGlue("floatsep").naturalSize)
        val stacked = floats.head :: floats.tail.flatMap(f => List(sep, f))

        if top then stacked :+ VSpaceBox(t.getGlue("textfloatsep").naturalSize)
        else VSpaceBox(t.getGlue("textfloatsep").naturalSize) :: stacked

    val top    = floatStack(topFloats, top = true)
    val bottom = floatStack(botFloats, top = false)
    val around = top.map(_.height).sum + bottom.map(_.height).sum

    if noteInserts.isEmpty then wrap(top ++ buildTo(t.getNumber("vsize") - around) ++ bottom)
    else
      val body = buildTo(t.getNumber("vsize") - around - notesHeight(noteInserts) - separatorSize)

      // the notes joined into one column, each led off the one before it by interNoteGlue: the block then reads
      // with a single uniform leading — within a note and across a note boundary alike — as one TeX \footins list
      val column = ListBuffer[Box](noteInserts.head.content)
      var prev   = noteInserts.head
      for ins <- noteInserts.tail do
        column += VSpaceBox(interNoteGlue(prev, ins))
        column += ins.content
        prev = ins

      val foot = VSpaceBox(t.getGlue("footnotesep").naturalSize)
        :: RuleBox(t, FootnoteRuleWidth, FootnoteRuleHeight, 0)
        :: VSpaceBox(FootnoteRuleGap) :: column.toList

      wrap(top ++ body ++ foot ++ bottom)
