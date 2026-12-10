package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, DocumentMode, HBox, HSpaceBox, HeadlessTypesetter, VerticalBox, VTop}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.OptionValues

import scala.collection.mutable.ArrayBuffer

/** \columns sets its body as several balanced side-by-side columns: the body is typeset once at the column
  * width, divided into equal-height pieces by \vsplit's breaking, and the pieces stood next to each other with a
  * gutter between. These tests check the resulting horizontal box has the right number of column vboxes and
  * gutters, that the columns come out roughly level, and that the gutter width is configurable.
  */
class ColumnsTests extends AnyFreeSpec with Matchers with OptionValues:

  private class CapturingDocument(t: HeadlessTypesetter) extends DocumentMode(t):
    val shipped = new ArrayBuffer[Box]
    override infix def add(box: Box): Unit =
      shipped += box
      super.add(box)

  private def render(src: String): Seq[Box] =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val doc = new CapturingDocument(t)
    t.document = doc
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process("\\set raggedbottom {1}\n" + src + "\n"))
    t.end()
    doc.shipped.toSeq

  // the column block is the one horizontal box whose children are themselves vertical boxes (each a \vtop, so
  // the columns top-align rather than aligning on their unequal last baselines)
  private def columnsHBox(boxes: Seq[Box]): Option[HBox] =
    def find(b: Box): Option[HBox] = b match
      case h: HBox if h.boxes.exists(_.isInstanceOf[VTop]) => Some(h)
      case h: HBox                                         => h.boxes.iterator.flatMap(find).nextOption()
      case v: VerticalBox                                  => v.boxes.iterator.flatMap(find).nextOption()
      case _                                               => None
    boxes.iterator.flatMap(find).nextOption()

  private val body =
    "{\\noindent The quick brown fox jumps over the lazy dog, and then, gathering its breath, it turns and " +
      "jumps back again, because a single leap is never quite enough to settle an old argument between a fox " +
      "and a dog, who had after all only been keeping watch over the sheep in the meadow by the river.}"

  "\\columns{3} produces three column vboxes with two gutters between them" in {
    val hb = columnsHBox(render("\\set hsize {320}\\columns{3}" + body)).value
    hb.boxes.count(_.isInstanceOf[VTop]) shouldBe 3
    hb.boxes.count(_.isInstanceOf[HSpaceBox]) shouldBe 2
  }

  "the columns come out roughly level" in {
    val hb      = columnsHBox(render("\\set hsize {320}\\columns{3}" + body)).value
    val heights = hb.boxes.collect { case v: VTop => v.height }
    heights.foreach(_ should be > 0.0)            // every column carries content
    (heights.max - heights.min) should be < 18.0  // a surplus line goes to the earlier columns, so the last
    //                                                runs at most a line short — far tighter than naive first-fit
    // The last column is never the tallest: an uneven division puts the extra line(s) in the earlier columns
    // (the newspaper convention), so the final column is the shortest. Balancing by height instead dumped the
    // remainder into the last column and left it the tallest.
    heights.last should be <= (heights.head + 0.01)
  }

  "\\columns{1} is a single column with no gutter" in {
    val hb = columnsHBox(render("\\set hsize {320}\\columns{1}" + body)).value
    hb.boxes.count(_.isInstanceOf[VTop]) shouldBe 1
    hb.boxes.count(_.isInstanceOf[HSpaceBox]) shouldBe 0
  }

  "the gutter width is set by the gap option" in {
    val hb = columnsHBox(render("\\set hsize {320}\\columns gap:40 {2}" + body)).value
    hb.boxes.collect { case s: HSpaceBox => s.width } shouldBe List(40.0)
  }

  // ---- Flowing across pages -------------------------------------------------------

  // every column block on a page, in reading order
  private def blocks(page: Box): List[HBox] = page match
    case h: HBox if h.boxes.exists(_.isInstanceOf[VTop]) => List(h)
    case h: HBox                                         => h.boxes.toList.flatMap(blocks)
    case v: VerticalBox                                  => v.boxes.toList.flatMap(blocks)
    case _                                               => Nil

  private def chars(b: Box): String = b match
    case c: io.github.edadma.texish.CharBox => c.text
    case h: HBox                            => h.boxes.map(chars).mkString
    case v: VerticalBox                     => v.boxes.map(chars).mkString
    case _                                  => ""

  // the text lines of one column, top to bottom
  private def lines(col: VTop): List[String] = col.boxes.toList.collect { case h: HBox => chars(h) }.filter(_.nonEmpty)

  private def columnsOf(block: HBox): List[VTop] = block.boxes.toList.collect { case v: VTop => v }

  // n one-line items w1 … wn
  private def items(n: Int): String = (1 to n).map(i => s"\\noindent w$i\\par").mkString("{", "", "}")

  private def readingOrder(pages: Seq[Box]): List[String] =
    pages.toList.flatMap(blocks).flatMap(columnsOf).flatMap(lines)

  private val short = "\\set vsize {120}\\set hsize {200}"

  "a block taller than the page flows onto further pages, in reading order, nothing lost or repeated" in {
    val pages = render(short + "\\columns{2}" + items(60))
    pages.length should be > 1
    readingOrder(pages) shouldBe (1 to 60).map(i => s"w$i").toList
    pages.foreach(p => blocks(p).length shouldBe 1)
  }

  "every full page's columns stay within the page" in {
    val pages = render(short + "\\columns{2}" + items(60))
    for p <- pages; b <- blocks(p); c <- columnsOf(b) do c.height should be <= 120.0
  }

  "the last page of a flowing block is balanced, its columns level" in {
    // 55 lines leave a part-filled last page whatever the lines per page
    val pages = render(short + "\\columns{2}" + items(55))
    pages.length should be > 1
    val last  = columnsOf(blocks(pages.last).head).map(lines(_).length)
    (last.max - last.min) should be <= 1
    // the full pages before it are filled, not balanced: their first column is as long as a page allows
    val first = columnsOf(blocks(pages.head).head).map(lines(_).length)
    first.head should be > last.head
  }

  "an uneven last page puts the extra line in the earlier column" in {
    // one page of material, odd line count: the first column takes the surplus
    val counts = columnsOf(blocks(render(short + "\\columns{2}" + items(7)).head).head).map(lines(_).length)
    counts shouldBe List(4, 3)
  }

  "a single column's worth of material sets the first column and leaves the others empty" in {
    val cols = columnsOf(blocks(render(short + "\\columns{3}" + items(1)).head).head)
    cols.map(lines(_).length) shouldBe List(1, 0, 0)
  }

  "one column flows like ordinary text, page after page" in {
    val pages = render(short + "\\columns{1}" + items(40))
    pages.length should be > 1
    readingOrder(pages) shouldBe (1 to 40).map(i => s"w$i").toList
  }

  "an empty body sets nothing" in {
    render(short + "Before.\\columns{2}{}\\par After.").flatMap(blocks) shouldBe empty
  }

  "a block begun below text on a page fills the rest of that page first" in {
    val pages = render(short + "\\noindent Opening line.\\par\\columns{2}" + items(60))
    val first = blocks(pages.head)
    first.length shouldBe 1
    chars(pages.head) should startWith("Openingline.")
    // the room under the opening line is one line short of a fresh page's
    val freshFirst = columnsOf(blocks(render(short + "\\columns{2}" + items(60)).head).head).map(lines(_).length).head
    lines(columnsOf(first.head).head).length shouldBe (freshFirst - 1)
  }

  "a block written mid-paragraph ends the paragraph and stands below it" in {
    val pages = render(short + "Some running text \\columns{2}" + items(4))
    chars(pages.head) should startWith("Somerunningtext")
    blocks(pages.head).length shouldBe 1
  }

  "a paragraph broken across a column break continues at the head of the next column" in {
    val para = "{The quick brown fox jumps over the lazy dog again and again, because a single leap is never " +
      "quite enough to settle an old argument between a fox and a dog in the meadow by the river.}"
    val pages = render("\\set vsize {48}\\set hsize {200}\\columns{2}" + para)
    val cols  = pages.toList.flatMap(blocks).flatMap(columnsOf).filter(lines(_).nonEmpty)
    cols.length should be > 2
    readingOrder(pages).mkString.filter(_.isLetter) shouldBe para.filter(_.isLetter)
  }

  "a \\nobreak keeps a heading with the line below it at a column foot" in {
    // balanced plainly, three lines a column would end the first column on H
    val src = "{\\noindent a1\\par\\noindent a2\\par\\noindent H\\par\\nobreak\\noindent b1\\par\\noindent b2\\par" +
      "\\noindent b3\\par}"
    val cols = columnsOf(blocks(render(short + "\\columns{2}" + src).head).head)
    cols.foreach(c => lines(c).lastOption should not be Some("H"))
    cols.flatMap(lines) shouldBe List("a1", "a2", "H", "b1", "b2", "b3")
  }

  "a footnote written in a column is set at the foot of the page, not lost inside the column" in {
    val pages = render(short + "\\columns{2}{Alpha beta.\\footnote{NOTETEXT} Gamma delta.}")
    chars(pages.head) should include("NOTETEXT")
    // and it is no longer inside the block
    blocks(pages.head).map(chars).mkString should not include "NOTETEXT"
  }

  "a footnote in a flowing block lands on the page its column is set on, and its room comes out of the columns" in {
    // 80 lines run to four pages, so the note's page (the third) is a full page rather than the balanced last one
    val body  = (1 to 80).map(i => if i == 45 then s"\\noindent w$i\\footnote{NOTE}\\par" else s"\\noindent w$i\\par").mkString("{", "", "}")
    val pages = render(short + "\\columns{2}" + body)
    val withNote = pages.filter(p => chars(p).contains("NOTE"))
    withNote.length shouldBe 1
    blocks(withNote.head).flatMap(columnsOf).flatMap(lines) should contain("w45")
    readingOrder(pages) shouldBe (1 to 80).map(i => s"w$i").toList
    // the page carrying the note gives its columns fewer lines than a page without one
    val perPage = pages.map(p => blocks(p).flatMap(columnsOf).map(lines(_).length).headOption.getOrElse(0))
    pages.indexOf(withNote.head) should be < (pages.length - 1)
    perPage(pages.indexOf(withNote.head)) should be < perPage.head
  }

  "inside a box there is no page to flow onto, so the whole block is balanced in one piece" in {
    val pages = render(short + "\\vbox{\\columns{2}" + items(60) + "}")
    pages.flatMap(blocks).length shouldBe 1
    val counts = columnsOf(pages.flatMap(blocks).head).map(lines(_).length)
    counts shouldBe List(30, 30)
  }

  "narrower columns than the page measure" in {
    // three columns of a 320pt measure are each well under a third of it once the gutters are taken out
    val hb       = columnsHBox(render("\\set hsize {320}\\columns{3}" + body)).value
    val colWidth = hb.boxes.collectFirst { case v: VTop => v.width }.value
    colWidth should be < 110.0
  }
