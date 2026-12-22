package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** A listing broken across pages, end to end: whatever height of material comes before it, a page break inside an
  * eleven-line listing never leaves fewer than `codeminlines` non-blank lines on either page, and a listing of at
  * most `codekeeplines` lines is never broken — on the page, and inside a box that breaks across pages. The settings
  * are the course book's (`codeminlines 4`, `codekeeplines 10`, a tinted background, line and blank-line penalties,
  * ragged bottom with a stretchable topskip), and the listing is shaped like its `dayName`: a header, a blank line, a
  * comment, a head and seven arms.
  */
class ListingPageSplitTests extends AnyFreeSpec with Matchers:

  private class Sheets extends HeadlessTypesetter:
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    override def drawString(text: String, x: Double, y: Double): Unit = sheets.last += text
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]

  private val settings =
    "\\set codesize {9}\n\\set codeleading {11.5}\n\\set codebackground {#f2f2f2}\n\\set codeabove {4pt}\n" +
      "\\set codebelow {4pt}\n\\set codeminlines {4}\n\\set raggedbottom {1}\n\\topskip 10pt plus 60pt\n" +
      "\\set codelinepenalty 100\n\\set codeblankpenalty -100\n\\set codekeeplines {10}\n"

  /** The listing's lines: every non-blank one carries a marker `qNN` so a page can be searched for it. */
  private def listing(n: Int): String =
    (1 to n).map(i => if i == 2 then "" else f"q$i%02d line").mkString("\\code{", "\n", "}")

  /** The markers of the listing found on each page, in page order, for a document whose listing comes after
    * `filler` points of material. */
  private def pages(filler: Int, lines: Int, wrap: String => String = identity, use: String = ""): Seq[Seq[String]] =
    val t       = new Sheets
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      Console.withErr(new java.io.ByteArrayOutputStream) {
        proc.process(
          s"\\use{document}\n$use$settings\\noindent Start.\\par\n\\vskip ${filler}pt\n\\noindent Before.\\par\n" +
            wrap(listing(lines)) + "\n\n\\noindent After.\\par\n",
        )
        t.end()
      }
    }
    val marker = "q[0-9][0-9]".r
    t.sheets.toSeq.map(s => marker.findAllIn(s.mkString(" ")).toSeq).filter(_.nonEmpty)

  private def sweep(lines: Int, wrap: String => String = identity, use: String = "")(check: Seq[Seq[String]] => Unit): Int =
    var broken = 0
    for filler <- 300 to 700 by 5 do
      val ps = pages(filler, lines, wrap, use)
      withClue(s"after ${filler}pt of filler, pages hold $ps: ") {
        ps.flatten.distinct.size shouldBe ps.flatten.size // no line set twice
        check(ps)
      }
      if ps.size > 1 then broken += 1
    broken

  "an eleven-line listing broken by the page keeps at least four lines of code on each side" in {
    val broken = sweep(11) { ps =>
      ps.size should be <= 2
      if ps.size == 2 then
        ps.head.size should be >= 4
        ps.last.size should be >= 4
    }
    broken should be > 0 // the sweep did reach positions where the listing breaks
  }

  "a ten-line listing is never broken, wherever it falls" in {
    sweep(10)(ps => ps.size shouldBe 1)
  }

  "inside a framed box that breaks across pages, the listing keeps its minimum too" in {
    sweep(11, body => s"\\begin{framed}\n$body\n\\end{framed}", "\\use{box}\n") { ps =>
      if ps.size == 2 then
        ps.head.size should be >= 4
        ps.last.size should be >= 4
    }
  }

  "inside a framed box, a ten-line listing is never broken" in {
    sweep(10, body => s"\\begin{framed}\n$body\n\\end{framed}", "\\use{box}\n")(ps => ps.size shouldBe 1)
  }

  /** One page's painted rectangles and text baselines. */
  private case class Page(fills: ArrayBuffer[(Double, Double)], texts: ArrayBuffer[(String, Double)])

  /** Set a tinted 11.5pt-leaded listing of `lines` lines after `filler` points, with 6pt of padding, and return what
    * each page paints: the tint's vertical extent and the listing's baselines. */
  private def painted(filler: Int, lines: Int, wrap: String => String, use: String): Seq[(Double, Double, Seq[Double])] =
    val drawn = ArrayBuffer(Page(ArrayBuffer(), ArrayBuffer()))
    val t = new HeadlessTypesetter:
      private var colour: Color                        = Color("black")
      override def setColor(color: Color): Unit        = { colour = color; super.setColor(color) }
      override def fillRect(x: Double, y: Double, width: Double, height: Double): Unit =
        if colour == Color("#f2f2f2") then drawn.last.fills += ((y, y + height))
      override def drawString(text: String, x: Double, y: Double): Unit = drawn.last.texts += ((text, y))
      override def ejectPageTarget(): Unit = drawn += Page(ArrayBuffer(), ArrayBuffer())
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      Console.withErr(new java.io.ByteArrayOutputStream) {
        proc.process(
          s"\\use{document}\n$use\\set codesize 9\n\\set codeleading {11.5}\n\\set codebackground {#f2f2f2}\n\\set codepadding 6\n" +
            s"\\set raggedbottom 1\n\\noindent Start.\\par\n\\vskip ${filler}pt\n\\noindent Before.\\par\n" +
            wrap((1 to lines).map(i => f"q$i%02d").mkString("\\code{", "\n", "}")) + "\n\n\\noindent After.\\par\n",
        )
        t.end()
      }
    }
    drawn.toSeq.map { p =>
      val lines = p.texts.collect { case (s, y) if s.matches("q[0-9][0-9]") => y }.toSeq
      (p.fills.map(_._1).minOption.getOrElse(0.0), p.fills.map(_._2).maxOption.getOrElse(0.0), lines)
    }.filter(_._3.nonEmpty)

  /** Every piece of a broken listing is padded alike: its tint reaches as far above its first baseline and below its
    * last as an unbroken listing's does. Returns how many positions broke the listing. */
  private def paddedAlike(lines: Int, wrap: String => String = identity, use: String = ""): Int =
    val Seq((top, foot, ys)) = painted(0, 3, identity, ""): @unchecked
    val (above, below)       = (ys.head - top, foot - ys.last)
    var broken               = 0
    for filler <- 400 to 640 by 6 do
      val ps = painted(filler, lines, wrap, use)
      withClue(s"after ${filler}pt of filler, pages paint $ps: ") {
        ps.map(_._3.size).sum shouldBe lines
        for (t, f, ys) <- ps do
          ys.head - t shouldBe above +- 1e-6
          f - ys.last shouldBe below +- 1e-6
      }
      if ps.size > 1 then broken += 1
    broken

  "a tinted listing cut by a page break is padded on both sides of the cut" in {
    paddedAlike(12) should be > 0
  }

  "a listing cut by two page breaks is padded on every page" in {
    painted(300, 99, identity, "").size should be >= 3
    paddedAlike(99) should be > 0
  }

  "inside a framed box, the listing is padded on both sides of the cut too" in {
    paddedAlike(12, body => s"\\begin{framed}\n$body\n\\end{framed}", "\\use{box}\n") should be > 0
  }

  "the padding at the foot of a cut counts against the page" in {
    // every page's tint stays within the text block, whatever the position of the listing
    for filler <- 400 to 640 by 3 do
      for ((_, foot, _), i) <- painted(filler, 12, identity, "").zipWithIndex do
        withClue(s"filler $filler, piece $i: ") { foot should be <= textFoot + 1e-6 }
  }

  /** The lowest a page's text reaches: the foot of the tint of a listing far longer than a page, on a page it fills,
    * can be no lower than the text block's own foot. */
  private lazy val textFoot: Double =
    val t = new HeadlessTypesetter
    val proc = { val h = new TypesetterHandler(t); val p = new Processor(h); registerTypesettingPrimitives(p, h); p }
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process("\\use{document}\nx"))
    t.getNumber("voffset") + t.getNumber("vsize")

  "a cut leaves the frame open: only the listing's own ends are closed" in {
    val strips = splitVList(frameStrips, frameStrips.map(_.height).sum - 1)
    val (top, rest) = (strips._1.collect { case s: ListingStrip => s }, strips._2.collect { case s: ListingStrip => s })
    (top.last.cutBelow, top.last.last) shouldBe (true, false)
    (rest.head.cutAbove, rest.head.first) shouldBe (true, false)
    // the padding, and not the frame's width, which belongs to an edge that is drawn
    top.last.height - top(1).height shouldBe 6.0 +- 1e-9
    rest.head.ascent - top(1).ascent shouldBe 6.0 +- 1e-9
  }

  "columns pad both sides of a listing they cut" in {
    val Some((cols, rest)) = ColumnSplit.fill(frameStrips.toVector, 2, 40, force = false): @unchecked
    val heads              = cols.map(_.head.asInstanceOf[ListingStrip])
    val feet               = cols.map(_.last.asInstanceOf[ListingStrip])
    heads.map(_.cutAbove) shouldBe Vector(false, true)
    feet.map(_.cutBelow) shouldBe Vector(true, true)
    rest.head.asInstanceOf[ListingStrip].cutAbove shouldBe true
    for c <- cols do c.map(_.height).sum - c.head.ascent should be <= 40.0 + 1e-6
  }

  /** The vertical list of a ten-line framed listing with 6pt of padding. */
  private def frameStrips: Seq[Box] =
    val added = ArrayBuffer[Box]()
    val t = new HeadlessTypesetter:
      override infix def add(box: Box): Typesetter = { added += box; super.add(box) }
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\set codeframe black\n\\set codepadding 6\n" + (1 to 10).map(i => s"q$i").mkString("\\code{", "\n", "}"))
    added.toSeq.collect { case s: ListingStrip => s }.flatMap(s => Seq(s, Glue(0))).dropRight(1)

  // ---- empty lines beside a cut ----

  /** The vertical list of a tinted listing with 6pt of padding, its lines as given, a zero glue between each two. */
  private def tinted(lines: String*): Vector[Box] =
    val added = ArrayBuffer[Box]()
    val t = new HeadlessTypesetter:
      override infix def add(box: Box): Typesetter = { added += box; super.add(box) }
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\set codebackground {#f2f2f2}\n\\set codepadding 6\n" + lines.mkString("\\code{", "\n", "}"))
    added.toVector.collect { case s: ListingStrip => s }.flatMap(s => Seq(s, Glue(0))).dropRight(1)

  private def strips(v: Seq[Box]): Seq[ListingStrip] = v.collect { case s: ListingStrip => s }

  /** Cut `v` after its first `n` strips, at the glue there. */
  private def cutAfter(v: Vector[Box], n: Int): (Seq[ListingStrip], Seq[ListingStrip], Double) =
    val i = 2 * n - 1
    val top = ListingStrip.closeCut(v.take(i))
    // what the break was reckoned to cost is what the piece above came to
    top.map(_.height).sum shouldBe v.take(i).map(_.height).sum + ListingStrip.cutPadding(v, i) +- 1e-9
    (strips(top), strips(ListingStrip.openCut(v.drop(i).dropWhile(_.isSpace))), ListingStrip.cutPadding(v, i))

  "empty lines beside a cut are dropped, wherever among them it falls" in {
    val v = tinted("a", "b", "", "  ", "c", "d")
    v.count(_.isInstanceOf[ListingStrip]) shouldBe 6
    for n <- 2 to 4 do
      withClue(s"cut after line $n: ") {
        val (top, rest, _) = cutAfter(v, n)
        top.map(_.blank) shouldBe Seq(false, false)
        rest.map(_.blank) shouldBe Seq(false, false)
        (top.last.cutBelow, rest.head.cutAbove) shouldBe (true, true)
      }
  }

  "an empty line away from the cut is kept" in {
    val (top, rest, padding) = cutAfter(tinted("a", "", "b", "c", "", "d"), 3)
    top.map(_.blank) shouldBe Seq(false, true, false)
    rest.map(_.blank) shouldBe Seq(false, true, false)
    padding shouldBe 6.0
  }

  "a listing's own first and last lines are kept though they are empty" in {
    // the edges of its frame are drawn by them
    val v = strips(tinted("a", "b", "c")).toVector
    def as(s: ListingStrip, first: Boolean, last: Boolean): ListingStrip =
      new ListingStrip(new HBox(Nil), s.width, s.inset, 7, 3, 0, 0, null, Color("black"), 0.4, null, 0, first, last, true, 6)
    val led = Vector[Box](as(v(0), true, false), Glue(0), v(1), Glue(0), v(2))
    strips(ListingStrip.closeCut(led.take(1))).map(_.first) shouldBe Seq(true)
    val trailed = Vector[Box](as(v(0), false, false), Glue(0), as(v(2), false, true))
    strips(ListingStrip.openCut(trailed)).map(_.last) shouldBe Seq(false, true)
  }

  "columns and split boxes drop the empty lines at a cut too" in {
    val v       = tinted("a", "b", "", "c", "d")
    val (t, r)  = splitVList(v, v.take(5).map(_.height).sum + 6.5)
    strips(t).map(_.blank) shouldBe Seq(false, false)
    strips(r).map(_.blank) shouldBe Seq(false, false)
    val Some((cols, _)) = ColumnSplit.fill(v, 2, v.take(3).map(_.height).sum + 6.5, force = false): @unchecked
    cols.map(c => strips(c).map(_.blank)) shouldBe Vector(Seq(false, false), Seq(false, false))
  }

  "on the page, a tinted listing with an empty line at the break ends and begins with code" in {
    // every page's tint is as deep as its code asks: no strip of tint without a line on it at either end
    val Seq((top0, foot0, ys0)) = painted(0, 3, identity, ""): @unchecked
    val (above, below)          = (ys0.head - top0, foot0 - ys0.last)
    var broken                  = 0
    for filler <- 400 to 640 by 6 do
      val ps = painted(filler, 12, _.replace("\n", "\n\n"), "")
      withClue(s"after ${filler}pt of filler, pages paint $ps: ") {
        ps.map(_._3.size).sum shouldBe 12
        for (t, f, ys) <- ps do
          ys.head - t shouldBe above +- 1e-6
          f - ys.last shouldBe below +- 1e-6
      }
      if ps.size > 1 then broken += 1
    broken should be > 0
  }

  "on the page, so does one with several empty lines at the break" in {
    val Seq((top0, foot0, ys0)) = painted(0, 3, identity, ""): @unchecked
    val (above, below)          = (ys0.head - top0, foot0 - ys0.last)
    var broken                  = 0
    for filler <- 400 to 640 by 6 do
      val ps = painted(filler, 12, _.replace("\n", "\n\n  \n\n"), "")
      withClue(s"after ${filler}pt of filler, pages paint $ps: ") {
        ps.map(_._3.size).sum shouldBe 12
        for (t, f, ys) <- ps do
          ys.head - t shouldBe above +- 1e-6
          f - ys.last shouldBe below +- 1e-6
      }
      if ps.size > 1 then broken += 1
    broken should be > 0
  }
