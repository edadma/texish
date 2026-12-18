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
