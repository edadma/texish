package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, Builder, CharBox, HBox, HeadlessTypesetter, VerticalBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream

// A forced break (\penalty -10000) ends the line at the penalty, and everything before the penalty stays in
// the line, as in TeX: glue is discarded AFTER a break, never before it. So an \hfil before the break takes
// all of the line's stretch and the line comes out ragged — plain TeX's `\hfil\break` — while a line ended by
// a forced break with no infinite glue before it is justified like any other. The HeadlessTypesetter sets
// every character 6 wide, so each word's placed x is exact.
class ForcedBreakTests extends AnyFreeSpec with Matchers:

  private val hsize = 200.0

  // The vertical list after processing `src` (stdout captured), at hsize 200 on one tall page.
  private def run(src: String, vars: (String, Double)*): (List[Box], String) =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9)
    t.set("hsize", hsize)
    vars.foreach((k, v) => t.set(k, v))
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val out = new ByteArrayOutputStream
    t.warningSink = msg => out.write((msg + "\n").getBytes)
    Console.withOut(out) {
      proc.process(src)
      t.paragraph()
    }
    (t.mode.asInstanceOf[Builder].list.toList, out.toString)

  private def lines(src: String, vars: (String, Double)*): List[HBox] =
    run(src, vars*)._1.collect { case h: HBox => h }

  // Each word on a line with the x it is placed at: a line's boxes sit side by side from its left edge.
  private def words(line: HBox): List[(String, Double)] =
    line.boxes
      .foldLeft((0.0, List.empty[(String, Double)])) { case ((x, acc), b) =>
        val next = b match
          case c: CharBox => (c.text, x) :: acc
          case _          => acc
        (x + b.width, next)
      }
      ._2
      .reverse

  private def text(line: HBox): String = words(line).map(_._1).mkString(" ")

  // The x of each word on a line set at its natural spacing: the last line of a plain paragraph.
  private def natural(ws: String): List[Double] =
    val ls = lines(s"\\noindent $ws\\par")
    ls should have length 1
    words(ls.head).map(_._2)

  private val rest = "four five six seven eight nine ten eleven twelve thirteen"

  // where the last word on a line ends
  private def rightEdge(line: HBox): Double =
    val (w, x) = words(line).last
    x + w.length * 6.0

  "an \\hfil before a forced break leaves the line ragged, its spaces at natural width" in {
    val ls = lines(s"\\noindent one two three\\hfil\\penalty -10000 $rest\\par")
    text(ls.head) shouldBe "one two three"
    words(ls.head).map(_._2) shouldBe natural("one two three")
    ls.head.width shouldBe hsize +- 0.01
  }

  "an \\hfill before a forced break leaves the line ragged" in {
    val ls = lines(s"\\noindent one two three\\hfill\\penalty -10000 $rest\\par")
    words(ls.head).map(_._2) shouldBe natural("one two three")
  }

  "an \\hss before a forced break leaves the line ragged" in {
    val ls = lines(s"\\noindent one two three\\hss\\penalty -10000 $rest\\par")
    words(ls.head).map(_._2) shouldBe natural("one two three")
  }

  "a forced break with no infinite glue before it justifies the line" in {
    val ls = lines(s"\\noindent one two three\\penalty -10000 $rest\\par")
    text(ls.head) shouldBe "one two three"
    rightEdge(ls.head) shouldBe hsize +- 0.01
  }

  "a forced break on a line with no glue to stretch is reported underfull" in {
    val (list, out) = run(s"\\noindent one\\penalty -10000 $rest\\par")
    val ls          = list.collect { case h: HBox => h }
    text(ls.head) shouldBe "one"
    out should include("underfull")
  }

  "an interword space before a forced break stays in the line and takes its share of the stretch" in {
    val ls = lines(s"\\noindent one two three \\penalty -10000 $rest\\par")
    text(ls.head) shouldBe "one two three"
    val gaps = words(ls.head).sliding(2).collect { case List((w, x), (_, nx)) => nx - (x + w.length * 6.0) }.toList
    // the trailing space stretched like the two between the words, so the last word ends short of the margin
    // by exactly one stretched space
    rightEdge(ls.head) shouldBe (hsize - gaps.head) +- 0.01
  }

  "glue after a forced break is discarded at the start of the next line" in {
    val ls = lines(s"\\noindent one two three\\hfil\\penalty -10000\\hskip 20pt $rest\\par")
    words(ls(1)).head shouldBe ("four", 0.0)
  }

  "two consecutive forced breaks set an empty line between them" in {
    val ls = lines(s"\\noindent one two three\\hfil\\penalty -10000\\penalty -10000 $rest\\par")
    text(ls.head) shouldBe "one two three"
    text(ls(1)) shouldBe ""
    words(ls(2)).head._1 shouldBe "four"
  }

  "a forced break as the first item of a paragraph sets an empty first line" in {
    val ls = lines(s"\\noindent\\penalty -10000 $rest\\par")
    text(ls.head) shouldBe ""
    words(ls(1)).head shouldBe ("four", 0.0)
  }

  "the paragraph's real last line is still filled by \\parfillskip" in {
    val ls = lines(s"\\noindent one two three\\hfil\\penalty -10000 four five\\par")
    ls should have length 2
    words(ls(1)).map(_._2) shouldBe natural("four five")
  }

  "a ragged paragraph (\\rightskip 0 plus 1fil) stays ragged across a forced break" in {
    val ls = lines(s"\\set rightskip {0pt plus 1fil}\\noindent one two three\\penalty -10000 $rest\\par")
    words(ls.head).map(_._2) shouldBe natural("one two three")
    ls.tail.foreach(l => words(l).map(_._2) shouldBe natural(text(l)))
  }

  "an \\hfil before a forced break in a \\vbox paragraph leaves that line ragged" in {
    val (list, _) = run(s"\\vbox{\\noindent one two three\\hfil\\penalty -10000 $rest\\par}")
    val inner     = list.collect { case v: VerticalBox => v }.flatMap(_.boxes.collect { case h: HBox => h })
    text(inner.head) shouldBe "one two three"
    words(inner.head).map(_._2) shouldBe natural("one two three")
  }

  "an \\hfil before a forced break in a \\parbox paragraph leaves that line ragged" in {
    // [b] keeps the box unwrapped; the default [c] lifts it in a RaiseBox
    val (list, _) = run(s"\\noindent\\parbox[b]{200pt}{\\noindent one two three\\hfil\\penalty -10000 $rest}\\par")
    def find(b: Box): List[HBox] = b match
      case h: HBox if text(h) == "one two three" => List(h)
      case h: HBox                               => h.boxes.toList.flatMap(find)
      case v: VerticalBox                        => v.boxes.toList.flatMap(find)
      case _                                     => Nil
    val hit = list.flatMap(find)
    hit should not be empty
    words(hit.head).map(_._2) shouldBe natural("one two three")
  }

  // A negative \tolerance admits no line, so the optimal breaker finds no solution and the greedy fallback
  // sets the paragraph.
  private val greedy = ("tolerance", -1.0)

  "the greedy fallback breaks at a forced break and leaves an \\hfil line ragged" in {
    val ls = lines(s"\\noindent one two three\\hfil\\penalty -10000 $rest\\par", greedy)
    text(ls.head) shouldBe "one two three"
    words(ls.head).map(_._2) shouldBe natural("one two three")
    words(ls(1)).head shouldBe ("four", 0.0)
  }

  "the greedy fallback justifies a line ended by a forced break with no fil before it" in {
    val ls = lines(s"\\noindent one two three\\penalty -10000 $rest\\par", greedy)
    text(ls.head) shouldBe "one two three"
    rightEdge(ls.head) shouldBe hsize +- 0.01
  }

  "the greedy fallback keeps an interword space before a forced break in the line" in {
    val ls   = lines(s"\\noindent one two three \\penalty -10000 $rest\\par", greedy)
    val gaps = words(ls.head).sliding(2).collect { case List((w, x), (_, nx)) => nx - (x + w.length * 6.0) }.toList
    rightEdge(ls.head) shouldBe (hsize - gaps.head) +- 0.01
  }

  "the greedy fallback sets an empty line between two consecutive forced breaks" in {
    val ls = lines(s"\\noindent one two three\\hfil\\penalty -10000\\penalty -10000 $rest\\par", greedy)
    text(ls.head) shouldBe "one two three"
    text(ls(1)) shouldBe ""
    words(ls(2)).head._1 shouldBe "four"
  }

  "a space before a mark that migrated out of the line stays in the line, as in TeX" in {
    val ls   = lines("\\noindent one two three \\label{a}\\penalty -10000 four five\\par")
    val gaps = words(ls.head).sliding(2).collect { case List((w, x), (_, nx)) => nx - (x + w.length * 6.0) }.toList
    text(ls.head) shouldBe "one two three"
    rightEdge(ls.head) shouldBe (hsize - gaps.head) +- 0.01
  }

  "a space before a mark does not change a line with no space before the mark" in {
    val ls = lines("\\noindent one two three\\label{a}\\penalty -10000 four five\\par")
    rightEdge(ls.head) shouldBe hsize +- 0.01
  }
