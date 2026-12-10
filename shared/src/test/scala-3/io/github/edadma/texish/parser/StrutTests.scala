package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, Builder, DocumentMode, Glue, HBox, HeadlessTypesetter, StrutBox, VBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** \strut adds an invisible box one baselineskip tall to the current line, so leading stays regular whatever the
  * line's glyphs are — TeX's \strut, and the mechanism that holds a footnote's first line to a uniform height.
  */
class StrutTests extends AnyFreeSpec with Matchers:

  private class CapturingDocument(t: HeadlessTypesetter) extends DocumentMode(t):
    override infix def add(box: Box): Unit = super.add(box)

  private def fixture(): (HeadlessTypesetter, Processor) =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    t.document = new CapturingDocument(t)
    (t, proc)

  private def verticalList(t: HeadlessTypesetter): List[Box] =
    t.mode.asInstanceOf[Builder].list.toList

  private def struts(box: Box): List[StrutBox] = box match
    case v: VBox     => v.boxes.toList.flatMap(struts)
    case h: HBox     => h.boxes.toList.flatMap(struts)
    case s: StrutBox => List(s)
    case _           => Nil

  "\\strut adds a zero-width box one baselineskip tall, split about 0.7 above the baseline and 0.3 below" in {
    val (t, proc) = fixture()
    t.set("baselineskip", Glue(20))

    proc.process("\\strut word")
    t.paragraph()

    // it left vertical mode: there is exactly one paragraph line
    val lines = verticalList(t).collect { case h: HBox => h }
    lines.length shouldBe 1

    val found = lines.flatMap(struts)
    found.length shouldBe 1
    found.head.ascent shouldBe 14.0 +- 1e-9
    found.head.descent shouldBe 6.0 +- 1e-9
    found.head.width shouldBe 0.0
  }

  "a strut's height and depth sum to the baselineskip EXACTLY, so strutted lines meet with a gap of exactly zero" in {
    // 10.5 * 0.7 + 10.5 * 0.3 is not 10.5 in floating point; a strut split that way left a gap of about -1e-15,
    // which is below a \lineskiplimit of 0 and drew \lineskip between every row of a ruled table.
    for leading <- List(10.5, 13.7, 12.0, 9.3, 0.1, 20.0) do
      val (t, _) = fixture()
      t.set("baselineskip", Glue(leading))
      val s = t.strut
      (s.ascent + s.descent) shouldBe leading
      ((Glue(leading) - s.descent) - s.ascent).naturalSize shouldBe 0.0
  }

  // The glue directly above the second line: the interline glue between the two lines.
  private def interlineGlue(t: HeadlessTypesetter): List[Double] =
    val list   = verticalList(t)
    val second = list.zipWithIndex.collect { case (_: HBox, i) => i }(1)
    list(second - 1) match
      case g: Glue => List(g.naturalSize)
      case other   => fail(s"expected glue above the second line, found $other")

  // A leading of 30 gives a strut 21 tall and 9 deep, above every glyph of the test font, so the struts alone set
  // each line's height and depth and the two lines touch exactly.
  private def twoStruttedLines(leading: Double, limit: Double, lineskip: Double): List[Double] =
    val (t, proc) = fixture()
    t.set("baselineskip", Glue(leading))
    t.set("lineskiplimit", limit)
    t.set("lineskip", Glue(lineskip))
    proc.process("\\noindent\\strut a\\par\\noindent\\strut b")
    t.paragraph()
    interlineGlue(t)

  "two strutted lines that exactly touch get zero baselineskip glue, not \\lineskip (TeX: lineskip only BELOW the limit)" in {
    twoStruttedLines(30, 0.0, 3.0) shouldBe List(0.0)
  }

  "a gap below \\lineskiplimit still gets \\lineskip" in {
    twoStruttedLines(30, 1.0, 3.0) shouldBe List(3.0)
  }

  "a gap above \\lineskiplimit gets the baselineskip glue" in {
    twoStruttedLines(30, -1.0, 3.0) shouldBe List(0.0)
  }
