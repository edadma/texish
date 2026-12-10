package io.github.edadma.texish.parser

import io.github.edadma.texish.{Builder, CharBox, HBox, HeadlessTypesetter}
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

  // \leftskip, \rightskip, \parfillskip and the other TeX parameters as assignments.

  private val short = "word word\n"

  "\\leftskip is an assignment: no stray text, every line inset" in {
    val (_, out, ls) = ran("\\leftskip 40pt\n" + para)
    out shouldBe ""
    ls.length should be > 1
    ls.foreach { l =>
      l.boxes.head.width shouldBe 40.0
      l.width shouldBe 200.0 +- 0.1
    }
    indents(typeset("\\leftskip=40pt\n" + para)) shouldBe indents(ls)
    indents(typeset("\\leftskip = 40pt\n" + para)) shouldBe indents(ls)
    indents(typeset("\\set leftskip {40}\n" + para)) shouldBe indents(ls)
  }

  "\\rightskip is an assignment: the measure narrows" in {
    val plain = typeset(para).length
    val (_, out, ls) = ran("\\rightskip 80pt\n" + para)
    out shouldBe ""
    ls.length should be > plain
    typeset("\\rightskip=80pt\n" + para).length shouldBe ls.length
    typeset("\\set rightskip {80}\n" + para).length shouldBe ls.length
  }

  "\\leftskip, \\rightskip and \\parfillskip with plus 1fil centre a short line" in {
    val (t, out, ls) = ran("\\leftskip 0pt plus 1fil \\rightskip 0pt plus 1fil \\parfillskip 0pt\n" + short)
    out shouldBe ""
    ls.length shouldBe 1
    val left  = ls.head.boxes.head.width
    val right = ls.head.boxes.last.width
    left should be > 10.0
    left shouldBe right +- 0.1
    ls.head.width shouldBe 200.0 +- 0.1
    val g = t.getGlue("leftskip")
    (g.naturalSize, g.stretch, g.stretchOrder) shouldBe (0.0, 1.0, 1)
    t.getGlue("parfillskip").stretch shouldBe 0.0
  }

  "glue syntax: plus, minus, fill, units, and the = form" in {
    val (t, _, _) = ran("\\leftskip=2pt plus 3pt minus 1pt \\rightskip 1in plus 1fill minus 2fil")
    val l = t.getGlue("leftskip")
    (l.naturalSize, l.stretch, l.shrink, l.stretchOrder, l.shrinkOrder) shouldBe (2.0, 3.0, 1.0, 0, 0)
    val r = t.getGlue("rightskip")
    (r.naturalSize, r.stretch, r.shrink, r.stretchOrder, r.shrinkOrder) shouldBe (72.0, 1.0, 2.0, 2, 1)
  }

  "\\parfillskip 0pt makes the last line of a paragraph justify" in {
    val (_, _, ls) = ran("\\parfillskip 0pt plus 0pt\n" + para)
    ls.last.width shouldBe 200.0 +- 0.1
    ls.last.boxes.last.width should be < 100.0
  }

  "\\leftskip and friends persist past the paragraph and revert at the group's end" in {
    val (t, _, _) = ran("\\leftskip 40pt\n" + para + "\n" + para)
    t.getGlue("leftskip").naturalSize shouldBe 40.0
    val ls = typeset("\\leftskip 40pt\n" + para + "\n" + para)
    ls.foreach(_.boxes.head.width shouldBe 40.0)
    val (t2, _, _) = ran("{\\leftskip 40pt\n" + para + "\n}")
    t2.getGlue("leftskip").naturalSize shouldBe 0.0
    val (t3, _, _) = ran("{\\global\\leftskip 40pt\n" + para + "\n}")
    t3.getGlue("leftskip").naturalSize shouldBe 40.0
  }

  "\\the reads an assigned glue back" in {
    val (t, _, _) = ran("\\leftskip 4pt plus 2pt \\set back {\\the\\leftskip}")
    Value.display(t.getVar("back")) should include("4")
    Value.display(t.getVar("back")) should include("plus")
  }

  "a glue parameter without glue is an error, not stray text" in {
    intercept[Exception](ran("\\leftskip {x}\n" + para)).getMessage should include("leftskip")
    intercept[Exception](ran("\\parfillskip {x}\n" + para)).getMessage should include("parfillskip")
  }

  // The sweep: every TeX parameter texish has as a variable assigns from `\name value`, prints nothing, and
  // takes the `=` form, a \global prefix, and the group's scope.
  private val glueParams = List("parfillskip", "parskip", "baselineskip", "lineskip", "spaceskip", "xspaceskip",
    "topskip", "abovedisplayskip", "belowdisplayskip", "leftskip", "rightskip")
  private val dimenParams =
    List("parindent", "hsize", "vsize", "lineskiplimit", "emergencystretch", "hoffset", "voffset")
  private val countParams = List("tolerance", "pretolerance", "hyphenpenalty", "exhyphenpenalty", "linepenalty",
    "adjdemerits", "clubpenalty", "widowpenalty", "interlinepenalty")

  for name <- glueParams do
    s"\\$name assigns glue" in {
      val (t, out, _) = ran(s"\\$name 3pt plus 1fil minus 2pt")
      out shouldBe ""
      val g = t.getGlue(name)
      (g.naturalSize, g.stretch, g.shrink, g.stretchOrder) shouldBe (3.0, 1.0, 2.0, 1)
      val (t2, out2, _) = ran(s"\\$name=5pt")
      out2 shouldBe ""
      t2.getGlue(name).naturalSize shouldBe 5.0
      val (t3, _, _) = ran(s"{\\$name 7pt}")
      t3.getGlue(name).naturalSize should not be 7.0
      val (t4, _, _) = ran(s"{\\global\\$name 9pt}")
      t4.getGlue(name).naturalSize shouldBe 9.0
    }

  for name <- dimenParams do
    s"\\$name assigns a dimension" in {
      val (t, out, _) = ran(s"\\$name 1.5in")
      out shouldBe ""
      t.getNumber(name) shouldBe 108.0
      val (t2, out2, _) = ran(s"\\$name=30pt")
      out2 shouldBe ""
      t2.getNumber(name) shouldBe 30.0
      val (t3, _, _) = ran(s"{\\$name 31pt}")
      t3.getNumber(name) should not be 31.0
      val (t4, _, _) = ran(s"{\\global\\$name 33pt}")
      t4.getNumber(name) shouldBe 33.0
    }

  for name <- countParams do
    s"\\$name assigns a number" in {
      val (t, out, _) = ran(s"\\$name 1234")
      out shouldBe ""
      t.getNumber(name) shouldBe 1234.0
      val (t2, out2, _) = ran(s"\\$name=-5")
      out2 shouldBe ""
      t2.getNumber(name) shouldBe -5.0
      val (t3, _, _) = ran(s"{\\$name 77}")
      t3.getNumber(name) should not be 77.0
      val (t4, _, _) = ran(s"{\\global\\$name 99}")
      t4.getNumber(name) shouldBe 99.0
    }

  "\\hsize and \\parindent assignments govern the paragraph" in {
    val ls = typeset("\\hsize 120pt\n" + para)
    ls.foreach(_.width should be <= 120.1)
    def lead(src: String) = typeset(src).head.boxes.takeWhile(!_.isInstanceOf[CharBox]).map(_.width).sum
    lead("\\set parindent {33}\\indent " + para) shouldBe 33.0
    lead("\\parindent 33pt \\indent " + para) shouldBe 33.0
    lead("\\parindent=33pt \\indent " + para) shouldBe 33.0
  }

  "\\tolerance and \\emergencystretch parse next to other assignments" in {
    val (t, out, _) = ran("\\tolerance 10000 \\pretolerance=-1 \\emergencystretch 3em\n" + para)
    out shouldBe ""
    t.getNumber("tolerance") shouldBe 10000.0
    t.getNumber("pretolerance") shouldBe -1.0
  }

  "a parameter still reads as a value inside an expression" in {
    val (t, out, _) = ran("\\set w {\\hsize}\\set n {\\tolerance}")
    out shouldBe ""
    t.getNumber("w") shouldBe 200.0
    t.getNumber("n") shouldBe 200.0
  }
