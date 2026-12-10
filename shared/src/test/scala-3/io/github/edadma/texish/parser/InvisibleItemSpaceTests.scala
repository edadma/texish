package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, Builder, CharBox, HBox, HSpaceBox, HeadlessTypesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream

/** Spaces around items that set nothing — a `\label`, `\mark`, `\penalty`, contents entry — and the control space
  * `\ `.
  *
  * In TeX a space in vertical mode is dropped and `\noindent` starts the paragraph, so `\noindent\label{a}` and a
  * line break start the text flush; LaTeX wraps `\label` in `\@bsphack`/`\@esphack` so a label between two words
  * leaves one space. `\ ` (TeXbook ch. 12, ch. 25) is interword glue as though the space factor were 1000: always set,
  * kept at a paragraph's start, and never widened to a sentence space.
  */
class InvisibleItemSpaceTests extends AnyFreeSpec with Matchers:

  private def lines(src: String): List[HBox] =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new ByteArrayOutputStream) {
      proc.process(src)
      t.paragraph()
    }
    t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h }.toList

  /** The width of everything before the first character on a line: the zero-width leftskip glue, plus any indent or
    * leading space. */
  private def leadingWidth(line: HBox): Double =
    line.boxes.takeWhile(!_.isInstanceOf[CharBox]).map(_.width).sum

  private def gapsIn(boxes: Seq[Box]): List[Double] =
    val out  = List.newBuilder[Double]
    var seen = false
    var gap  = 0.0
    boxes.foreach {
      case _: CharBox =>
        if seen then out += gap
        seen = true
        gap = 0.0
      case b => if seen then gap += b.width
    }
    out.result()

  private def gaps(src: String): List[Double] =
    val ls = lines(src)
    ls.length shouldBe 1
    gapsIn(ls.head.boxes)

  private def same(actual: List[Double], expected: List[Double]): Unit =
    actual.length shouldBe expected.length
    actual.zip(expected).foreach((a, e) => a shouldBe e +- 0.01)

  private val oneGap = gaps("\\noindent aa bb")

  // ---- a set-nothing item at the start of a paragraph -------------------------------

  "the labelspace repro: a \\label or \\mark after \\noindent leaves the next line flush, like plain text" in {
    val ls = lines(
      "\\set parindent {0}\n\\noindent\nPlain: no label.\n\n\\noindent\\label{a}\nLabel: a label.\n\n" +
        "\\noindent\\mark{m}\nMark: a mark.\n",
    )
    ls.length shouldBe 3
    ls.foreach(l => leadingWidth(l) shouldBe 0.0 +- 0.01)
  }

  "every item that sets nothing is seen through at the start of a paragraph" - {
    val items = List(
      "\\label{a}",
      "\\mark{m}",
      "\\submark{m}",
      "\\penalty 100",
      "\\addcontentsline{toc}{1}{1}{T}",
      "\\tocentry{1}{1}{T}",
      "\\color{red}",
      "\\set foo {3}",
      "\\label{a}\\mark{m}\\penalty 50",
    )
    for item <- items do
      s"$item then a line break" in {
        leadingWidth(lines(s"\\noindent$item\nText.").head) shouldBe 0.0 +- 0.01
      }
      s"$item then a space" in {
        leadingWidth(lines(s"\\noindent$item Text.").head) shouldBe 0.0 +- 0.01
      }
  }

  "an indented paragraph opened by a label keeps exactly its indent" in {
    val plain   = leadingWidth(lines("\\indent\nText.").head)
    val labeled = leadingWidth(lines("\\indent\\label{a}\nText.").head)
    labeled shouldBe plain +- 0.01
  }

  // ---- a set-nothing item between two words ----------------------------------------

  "a label between two words leaves one space, whichever side the spaces are on" in {
    same(gaps("\\noindent aa \\label{x} bb"), oneGap)
    same(gaps("\\noindent aa\\label{x} bb"), oneGap)
    same(gaps("\\noindent aa \\label{x}bb"), oneGap)
    same(gaps("\\noindent aa\n\\label{x}\nbb"), oneGap)
  }

  "a mark between two words leaves one space" in {
    same(gaps("\\noindent aa \\mark{m} bb"), oneGap)
  }

  "a label with no space either side joins nothing and adds none" in {
    gaps("\\noindent aa\\label{x}bb") shouldBe Nil
  }

  "two labels between two words still leave one space" in {
    same(gaps("\\noindent aa \\label{x} \\label{y} bb"), oneGap)
  }

  // ---- the control space -------------------------------------------------------------

  "\\ sets one interword space" in {
    same(gaps("\\noindent aa\\ bb"), oneGap)
  }

  "\\ is always set, so two of them double" in {
    val two = gaps("\\noindent aa\\ \\ bb")
    two.length shouldBe 1
    two.head shouldBe (2 * oneGap.head) +- 0.01
  }

  "a typed space after \\ is redundant, as after \\space" in {
    same(gaps("\\noindent aa\\  bb"), oneGap)
  }

  "\\ after a period is an interword space, not a sentence space" in {
    val sentence = gaps("\\noindent end. Next").head
    val control  = gaps("\\noindent end.\\ Next").head
    sentence should be > oneGap.head + 0.01
    control shouldBe oneGap.head +- 0.01
  }

  "\\ at the start of a paragraph is kept" in {
    leadingWidth(lines("\\noindent\\ aa").head) shouldBe oneGap.head +- 0.01
  }

  "\\ in vertical mode starts a paragraph" in {
    val ls = lines("\\set parindent {0}\n\\ aa")
    ls.length shouldBe 1
    leadingWidth(ls.head) shouldBe oneGap.head +- 0.01
  }

  "a backslash ending a line is a control space, as plain TeX defines \\^^M" in {
    same(gaps("\\noindent aa\\\nbb"), oneGap)
  }

  "\\ in an expression is a space" in {
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\set x {a\\ b}")
    Value.display(t.get("x").get) shouldBe "a b"
  }

  "\\ in math sets a space the width of an interword space" in {
    val ls = lines("\\noindent $a\\ b$")
    ls.length shouldBe 1
    def spaces(bs: Seq[Box]): Seq[Double] = bs.flatMap {
      case s: HSpaceBox => Seq(s.width)
      case h: HBox      => spaces(h.boxes)
      case _            => Nil
    }
    val ws = spaces(ls.head.boxes)
    withClue(ws) { ws.exists(w => math.abs(w - oneGap.head) < 0.01) shouldBe true }
  }
