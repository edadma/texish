package io.github.edadma.texish.parser

import io.github.edadma.texish.{Builder, HBox, HeadlessTypesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream

// \leftskip / \rightskip narrow every line of a paragraph and \hangindent / \hangafter narrow the
// lines they select — TeX's paragraph-shape parameters, now honoured by the line breaker. Each line
// is still set to the full \hsize, with the margins folded in as leading/trailing glue, so the
// inset shows up as the width of a line's leading box. The HeadlessTypesetter sets every character 6
// wide, so the geometry is exact.
class LineMarginTests extends AnyFreeSpec with Matchers:

  // The paragraph's set lines (each HBox is one line), after applying the given numeric variables.
  private def lines(src: String, vars: (String, Double)*): List[HBox] =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9) // one page, no page breaking during the probe
    vars.foreach((k, v) => t.set(k, v))
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new ByteArrayOutputStream) {
      proc.process(src)
      t.paragraph() // close the last paragraph so its lines reach the page list
    }
    t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h }

  // long enough to wrap to several lines at the test's hsize
  private val para = (1 to 40).map(_ => "word").mkString(" ") + "\n"

  "\\leftskip insets the left of every line, and each line still fills hsize" in {
    val ls = lines(para, "hsize" -> 200.0, "leftskip" -> 40.0)
    ls.length should be > 1
    ls.foreach { line =>
      line.boxes.head.width shouldBe 40.0 // the leading margin
      line.width shouldBe 200.0 +- 0.1    // the whole line still sets to hsize
    }
  }

  "\\rightskip narrows the measure, so the paragraph needs more lines" in {
    val plain  = lines(para, "hsize" -> 200.0)
    val narrow = lines(para, "hsize" -> 200.0, "rightskip" -> 80.0)
    narrow.length should be > plain.length
  }

  "\\hangindent with \\hangafter 1 indents the continuation lines only" in {
    val ls = lines(para, "hsize" -> 200.0, "hangindent" -> 30.0, "hangafter" -> 1.0)
    ls.length should be > 1
    ls.head.boxes.head.width shouldBe 0.0 // first line at the margin
    ls.tail.foreach(_.boxes.head.width shouldBe 30.0) // every later line hangs
  }

  "a negative \\hangafter hangs the first lines instead" in {
    val ls = lines(para, "hsize" -> 200.0, "hangindent" -> 30.0, "hangafter" -> -1.0)
    ls.length should be > 1
    ls.head.boxes.head.width shouldBe 30.0       // first line hangs
    ls.tail.foreach(_.boxes.head.width shouldBe 0.0) // the rest are at the margin
  }

  "\\hangindent and \\hangafter revert to their defaults after the paragraph" in {
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9)
    t.set("hangindent", 30.0)
    t.set("hangafter", 2.0)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new ByteArrayOutputStream) {
      proc.process(para)
      t.paragraph()
    }
    t.getNumber("hangindent") shouldBe 0.0
    t.getNumber("hangafter") shouldBe 1.0
  }

  // \hangindent / \hangafter as primitive assignments, written the way TeX writes them.

  // the typesetter after running `src` to the end of its last paragraph, plus the text it printed
  private def ran(src: String): (HeadlessTypesetter, String, List[HBox]) =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9)
    t.set("hsize", 200.0)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val out = new ByteArrayOutputStream
    Console.withOut(out) {
      proc.process(src)
      t.paragraph()
    }
    (t, out.toString, t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h })

  private def indents(ls: List[HBox]): List[Double] = ls.map(_.boxes.head.width)

  private def typeset(src: String): List[HBox] = ran(src)._3

  "\\hangindent and \\hangafter are assignments: no stray text, continuation lines hang" in {
    val (_, out, ls) = ran("\\hangindent 30pt \\hangafter 1\n" + para)
    out shouldBe ""
    ls.length should be > 1
    ls.head.boxes.head.width shouldBe 0.0
    ls.tail.foreach(_.boxes.head.width shouldBe 30.0)
    // no stray text: the lines hold exactly what the \set form's lines do
    val viaSet = typeset("\\set hangindent {30} \\set hangafter {1}\n" + para)
    ls.map(_.boxes.length) shouldBe viaSet.map(_.boxes.length)
    ls.map(_.boxes.map(_.width)) shouldBe viaSet.map(_.boxes.map(_.width))
  }

  "an optional = is accepted before the value" in {
    val ls = typeset("\\hangindent=30pt \\hangafter=1\n" + para)
    ls.tail.foreach(_.boxes.head.width shouldBe 30.0)
    val spaced = typeset("\\hangindent = 30pt \\hangafter = 1\n" + para)
    indents(spaced) shouldBe indents(ls)
  }

  "\\hangindent takes any unit" in {
    val inches = typeset("\\hangindent 0.5in \\hangafter 1\n" + para)
    inches.tail.foreach(_.boxes.head.width shouldBe 36.0 +- 0.01)
    val ems = typeset("\\hangindent 3em \\hangafter 1\n" + para)
    val set = typeset("\\set hangindent {3em} \\set hangafter {1}\n" + para)
    ems.tail.head.boxes.head.width should be > 0.0
    indents(ems) shouldBe indents(set)
  }

  "a negative \\hangindent hangs on the right: the left stays flush and the measure narrows" in {
    val plain = typeset(para)
    val ls    = typeset("\\hangindent -30pt \\hangafter 1\n" + para)
    ls.length should be > 1
    ls.foreach(_.boxes.head.width shouldBe 0.0)
    ls.tail.dropRight(1).foreach(_.boxes.last.width shouldBe 30.0)
    ls.length should be >= plain.length
    typeset("\\set hangindent {-30} \\set hangafter {1}\n" + para).map(_.boxes.last.width) shouldBe ls.map(_.boxes.last.width)
  }

  "a negative \\hangafter hangs the first lines" in {
    val ls = typeset("\\hangindent 30pt \\hangafter -1\n" + para)
    ls.length should be > 1
    ls.head.boxes.head.width shouldBe 30.0
    ls.tail.foreach(_.boxes.head.width shouldBe 0.0)
  }

  "\\hangafter 2 hangs from the third line on" in {
    val ls = typeset("\\hangindent 30pt \\hangafter 2\n" + para)
    ls.length should be > 3
    indents(ls).take(2) shouldBe List(0.0, 0.0)
    indents(ls).drop(2).foreach(_ shouldBe 30.0)
  }

  "the primitives set the variables, and the paragraph end resets them" in {
    val (t, _, _) = ran("\\hangindent 30pt \\hangafter 3\n" + para)
    t.getNumber("hangindent") shouldBe 0.0
    t.getNumber("hangafter") shouldBe 1.0
    val (t2, _, _) = ran("\\hangindent 30pt \\hangafter 3")
    t2.getNumber("hangindent") shouldBe 30.0
    t2.getNumber("hangafter") shouldBe 3.0
  }

  "\\the reads the assigned value back" in {
    val (t, _, _) = ran("\\hangindent 12pt \\hangafter -2")
    t.getNumber("hangindent") shouldBe 12.0
    t.getNumber("hangafter") shouldBe -2.0
  }

  "the next paragraph is not hung" in {
    val ls = typeset("\\hangindent 30pt \\hangafter 1\n" + para + "\n" + para)
    val n1 = typeset("\\hangindent 30pt \\hangafter 1\n" + para).length
    ls.length should be > n1 + 1
    indents(ls.drop(n1)).foreach(_ shouldBe 0.0)
  }

  "an assignment inside a group that closes before the paragraph ends is reverted" in {
    typeset("{\\hangindent 30pt \\hangafter 1}\n" + para).foreach(_.boxes.head.width shouldBe 0.0)
  }

  "an assignment in a group that holds the whole paragraph applies, then the group restores" in {
    val (t, _, ls) = ran("{\\hangindent 30pt \\hangafter 1\n" + para + "\n}")
    ls.tail.foreach(_.boxes.head.width shouldBe 30.0)
    t.getNumber("hangindent") shouldBe 0.0
  }

  "an assignment mid-paragraph governs that paragraph: the value at its end counts" in {
    val ls = typeset("word word word \\hangindent 30pt \\hangafter 1 " + para)
    ls.length should be > 1
    ls.head.boxes.head.width shouldBe 0.0
    ls.tail.foreach(_.boxes.head.width shouldBe 30.0)
  }

  "\\global\\hangindent is not required: \\set form still works alongside" in {
    val ls = typeset("\\set hangindent {30} \\set hangafter {1}\n" + para)
    ls.tail.foreach(_.boxes.head.width shouldBe 30.0)
  }

  "\\hangindent without a dimension is an error, not stray text" in {
    val ex = intercept[Exception](ran("\\hangindent {x}\n" + para))
    ex.getMessage should include("hangindent")
  }
