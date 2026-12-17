package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{
  AxisCenteredBox, Box, CharBox, Glue, HBox, HSpaceBox, Mode, RuleBox, HeadlessTypesetter, TexishException, Typesetter, VerticalBox,
  VTop,
}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** \tabular is the LaTeX-style ergonomic wrapper over \halign: a column spec ({lcr}, with | for vertical rules)
  * instead of a hand-rolled template, \\ between rows, and \hline for a horizontal rule. It lowers to \halign, so
  * these tests assert the same layout facts HAlignTests does — column count, equal per-column widths, padding to
  * the widest cell, vertical/horizontal rules — but driven from the friendlier surface. The HeadlessTypesetter makes
  * every character 6 wide.
  */
class TabularTests extends AnyFreeSpec with Matchers:

  private class CaptureMode(val t: Typesetter) extends Mode:
    val rows                      = ArrayBuffer[Box]()
    def init(): Unit              = ()
    infix def add(box: Box): Unit = rows += box
    def result: Box | Null        = null

  /** The rows and \noalign material of the one table `src` sets: \tabular sets a single box (centred on the axis
    * by default), whose vertical list is the rows. */
  private def run(src: String): Seq[Box] =
    tableBox(src) match
      case a: AxisCenteredBox => a.inner.asInstanceOf[VerticalBox].boxes
      case v: VerticalBox     => v.boxes
      case other              => fail(s"not a table box: $other")

  private def tableBox(src: String): Box =
    val boxes = added(src)
    boxes should have size 1
    boxes.head

  private def added(src: String): Seq[Box] =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val cap = new CaptureMode(t)
    t.push(cap)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(src)) // swallow any underfull warnings
    cap.rows.toSeq

  private def hrows(rows: Seq[Box]): Seq[HBox]  = rows.collect { case h: HBox => h }
  private def cells(row: Box): Seq[HBox]        = row.asInstanceOf[HBox].boxes.map(_.asInstanceOf[HBox])
  private def colWidths(row: Box): Seq[Double]  = row.asInstanceOf[HBox].boxes.map(_.width)
  // the entry's own material, inside the tabcolsep padding on either side
  private def entry(cell: HBox): Seq[Box] = cell.boxes.filterNot {
    case s: HSpaceBox => s.width == 6.0
    case _            => false
  }
  private def text(box: Box): String = box match
    case c: CharBox => c.text
    case h: HBox    => h.boxes.map(text).mkString
    case _          => ""

  "\\tabular{lcr} lays out one row with three columns" in {
    val rows = hrows(run("\\tabular{lcr}{a&b&c}"))
    rows should have size 1
    colWidths(rows(0)) should have size 3
  }

  "a column spec aligns left, centre, and right with the right glue layout" in {
    // l = #\hfil  → content then fill: the first box of the cell is the content
    // r = \hfil#  → fill then content: the first box is glue, the content is last
    // c = \hfil#\hfil → glue on both sides: three boxes
    val row = cells(hrows(run("\\tabular{lcr}{a&b&c}")).head).map(entry)
    row(0).head shouldBe a[CharBox]                  // left: content first
    row(1) should have size 3                        // centre: glue both sides
    row(2).head.isInstanceOf[CharBox] shouldBe false // right: leading glue
    row(2).last shouldBe a[CharBox]                  // right: content last
  }

  "every row's columns line up (equal per-column widths across rows)" in {
    val rows = hrows(run("\\tabular{ll}{a&bb\\\\ccc&d}"))
    rows should have size 2
    colWidths(rows(0)) shouldBe colWidths(rows(1))
    rows(0).width shouldBe rows(1).width
  }

  "a column is as wide as its widest cell (shorter cells pad up)" in {
    val rows = hrows(run("\\tabular{l}{aaaa\\\\b}"))
    rows should have size 2
    colWidths(rows(0)).head shouldBe colWidths(rows(1)).head
    colWidths(rows(0)).head shouldBe 24.0 + 12.0 // the 4 chars of aaaa and tabcolsep on either side
  }

  "\\\\ terminates a row" in {
    hrows(run("\\tabular{l}{a\\\\b}")) should have size 2
  }

  "a trailing \\\\ does not add a blank row" in {
    hrows(run("\\tabular{l}{a\\\\b\\\\}")) should have size 2
  }

  "| between columns puts a vertical rule, running the row's full height, in the cell" in {
    val row  = hrows(run("\\tabular{|l}{a}")).head
    val rule = cells(row).head.boxes.collectFirst { case r: RuleBox => r }.get
    rule.ascent shouldBe row.ascent
    rule.descent shouldBe row.descent
  }

  "\\hline draws a rule spanning the table width" in {
    val rows    = run("\\tabular{ll}{a&bb\\\\\\hline ccc&d}")
    val rule    = rows.collectFirst { case r: RuleBox => r }.get
    val rowWide = hrows(rows).head.width
    rule.width shouldBe rowWide // matches the table width, not the full hsize
  }

  "a leading \\hline draws a rule above the first row" in {
    val rows = run("\\tabular{l}{\\hline a}")
    rows.collectFirst { case r: RuleBox => r } should be(defined)
    hrows(rows) should have size 1
  }

  "an unknown column specifier is an error" in {
    a[TexishException] should be thrownBy run("\\tabular{lxr}{a&b&c}")
  }

  "an empty column spec is an error" in {
    a[TexishException] should be thrownBy run("\\tabular{}{a}")
  }

  "columns are padded by tabcolsep on both sides, a rule standing outside the padding" in {
    val cell = cells(hrows(run("\\tabular{|l|}{a}")).head).head
    cell.boxes.head shouldBe a[RuleBox]
    cell.boxes(1) shouldBe a[HSpaceBox]
    cell.boxes(1).width shouldBe 6.0
    cell.boxes.last shouldBe a[RuleBox]
    cell.width shouldBe (6.0 + 6.0 + 6.0 + 2 * cell.boxes.head.width) +- 1e-9
  }

  "\\set tabcolsep changes the padding" in {
    val row = hrows(run("\\set tabcolsep {2}\\tabular{l}{a}")).head
    row.width shouldBe 6.0 + 4.0
  }

  "every row stands at least a strut tall, and rows abut with no interline glue" in {
    val rows = run("\\tabular{l}{a\\\\b}")
    rows.collect { case g: Glue => g.naturalSize }.forall(_ == 0) shouldBe true
    val h = hrows(rows)
    val t = new HeadlessTypesetter
    h.foreach(r => (r.ascent + r.descent) shouldBe t.getGlue("baselineskip").naturalSize +- 1e-9)
  }

  "the table is one box, centred on the axis by default; pos:t hangs it from its first row" in {
    tableBox("\\tabular{l}{a\\\\b}") shouldBe an[AxisCenteredBox]
    tableBox("\\tabular pos:t {l}{a\\\\b}") shouldBe a[VTop]
  }

  "\\toprule, \\midrule and \\bottomrule are booktabs rules: heavy, light, heavy, spaced from the rows" in {
    val rows  = run("\\tabular{l}{\\toprule a\\\\ \\midrule b\\\\ \\bottomrule}")
    val rules = rows.collect { case r: RuleBox => r.height }
    rules shouldBe Seq(0.8, 0.5, 0.8)
    rows.head shouldBe a[RuleBox] // nothing above the top rule
    rows.last shouldBe a[RuleBox] // nor below the bottom one
    rows.count(b => b.isSpace && b.height > 0) shouldBe 4 // below the top rule, around the mid, above the bottom
  }
