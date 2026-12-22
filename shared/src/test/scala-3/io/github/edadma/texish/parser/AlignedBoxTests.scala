package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** A box standing between paragraphs — an `\hbox`, a `\picture`, a `\railroad` diagram — takes the alignment of the
  * `center` or `flushright` around it, as a line of text there does; outside those environments it sits at the left
  * edge as before.
  */
class AlignedBoxTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn = ArrayBuffer[(String, Double, Double)]()
    val moves = ArrayBuffer[(Double, Double)]() // a picture draws from a translate to its own corner
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += ((text, x, y))
    override def translate(x: Double, y: Double): Unit =
      moves += ((x, y))
      super.translate(x, y)

  private def run(src: String): Recording =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process("\\use{document}\n" + src + "\n")
      t.end()
    }
    t

  private def at(t: Recording, text: String): (Double, Double) =
    t.drawn.collectFirst { case (`text`, x, y) => (x, y) }.getOrElse(fail(s"'$text' was not drawn: ${t.drawn}"))

  private def x(src: String, text: String): Double = at(run(src), text)._1

  "in center, a box between paragraphs is centred as \\centerline centres it" in {
    x("Before.\n\n\\begin{center}\n\\hbox{ABC}\n\\end{center}", "ABC") shouldBe
      (x("Before.\n\n\\centerline{ABC}", "ABC") +- 0.01)
  }

  "in flushright, it is set against the right margin" in {
    x("Before.\n\n\\begin{flushright}\n\\hbox{ABC}\n\\end{flushright}", "ABC") shouldBe
      (x("Before.\n\n\\hbox to:\\hsize{\\hfil ABC}", "ABC") +- 0.01)
  }

  "in flushleft, and outside any environment, it stays at the left edge" in {
    val left = x("Before.\n\n\\hbox{ABC}", "ABC")
    x("Before.\n\n\\begin{flushleft}\n\\hbox{ABC}\n\\end{flushleft}", "ABC") shouldBe (left +- 0.01)
    left should be < x("Before.\n\n\\centerline{ABC}", "ABC")
  }

  "a picture in center is centred too, and the lines around it keep their places" in {
    val pic = "\\picture width:40 height:20 {\\at {20 10}{P}}"
    val centred = run(s"Before.\n\n\\begin{center}\n$pic\n\\end{center}\nAfter.")
    val flush   = run(s"Before.\n\n\\begin{flushleft}\n$pic\n\\end{flushleft}\nAfter.")
    val line    = run(s"Before.\n\n\\centerline{$pic}\nAfter.")
    centred.moves.head._1 should be > flush.moves.head._1 + 50
    centred.moves.head._1 shouldBe (line.moves.head._1 +- 0.01)
    centred.moves.head._2 shouldBe (flush.moves.head._2 +- 0.01)
    at(centred, "After.")._2 shouldBe (at(flush, "After.")._2 +- 0.01)
  }

  "a bare \\railroad in center is centred as it is in \\centerline" in {
    val rr      = "\\railroad{ sign ::= \"+\" | \"-\" }"
    val centred = run(s"\\use{railroad}\nBefore.\n\n\\begin{center}\n$rr\n\\end{center}")
    val line    = run(s"\\use{railroad}\nBefore.\n\n\\centerline{$rr}")
    val flush   = run(s"\\use{railroad}\nBefore.\n\n$rr")
    centred.moves.head._1 shouldBe (line.moves.head._1 +- 0.01)
    centred.moves.head._1 should be > flush.moves.head._1 + 10
  }

  "a box as wide as the measure, and the lines of a centred paragraph, do not move" in {
    x("\\begin{center}\n\\hbox to:\\hsize{ABC\\hfil}\n\\end{center}", "ABC") shouldBe
      (x("\\hbox to:\\hsize{ABC\\hfil}", "ABC") +- 0.01)
    x("\\begin{center}\nWord\n\\end{center}", "Word") shouldBe (x("\\centerline{Word}", "Word") +- 0.01)
  }

  "the rows of a \\vbox in center keep their places in it, and the vbox is centred whole" in {
    val src = "\\begin{center}\n\\vbox{\\hbox{AB}\\hbox{CDEF}}\n\\end{center}"
    val t   = run(src)
    at(t, "AB")._1 shouldBe (at(t, "CDEF")._1 +- 0.01)
    at(t, "CDEF")._1 shouldBe (x("\\centerline{CDEF}", "CDEF") +- 0.01)
  }

  "a parenthetical \\hbox inside a paragraph is part of its line, not moved on its own" in {
    x("\\begin{center}\nsee \\hbox{AB} here\n\\end{center}", "here") shouldBe
      (x("\\centerline{see \\hbox{AB} here}", "here") +- 0.01)
  }
