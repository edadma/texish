package io.github.edadma.texish.parser

import io.github.edadma.texish.{
  Box,
  Builder,
  CharBox,
  DocumentMode,
  HBox,
  HSpaceBox,
  HeadlessTypesetter,
  ShiftBox,
  VBox,
}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** Horizontal material — inline glue (\hskip), a shifted box (\raise, a superscript) — begins a paragraph when it
  * is met in vertical mode, exactly as a character does and as TeX's engine does. It does not strand on the
  * vertical list, and the paragraph it opens honours the running indent state. A bare \hbox stays a vertical-list
  * item and is the deliberate exception.
  */
class LeaveVmodeTests extends AnyFreeSpec with Matchers:

  private class CapturingDocument(t: HeadlessTypesetter) extends DocumentMode(t):
    override infix def add(box: Box): Unit = super.add(box)

  private def fixture(): (HeadlessTypesetter, Processor) =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    t.document = new CapturingDocument(t)
    (t, proc)

  private def texts(box: Box): List[String] = box match
    case v: VBox     => v.boxes.toList.flatMap(texts)
    case h: HBox     => h.boxes.toList.flatMap(texts)
    case s: ShiftBox => texts(s.box)
    case c: CharBox  => List(c.text)
    case _           => Nil

  private def verticalList(t: HeadlessTypesetter): List[Box] =
    t.mode.asInstanceOf[Builder].list.toList

  "a superscript that leads a paragraph opens it rather than stranding on the vertical list" in {
    val (t, proc) = fixture()

    proc.process("\\textsup{1}word after")
    t.paragraph()

    val items = verticalList(t)

    // the script did not land as a bare box on the vertical list
    items.collect { case s: ShiftBox => s } shouldBe empty

    // one paragraph line holds both the raised "1" and the following words
    val lines = items.collect { case h: HBox => h }
    lines.length shouldBe 1
    lines.head.boxes.exists(_.isInstanceOf[ShiftBox]) shouldBe true
    texts(lines.head) should contain allOf ("1", "word", "after")
  }

  "\\hskip leaves vertical mode, like \\vskip ends a paragraph" in {
    val (t, proc) = fixture()

    proc.process("\\hskip 5 word")
    t.paragraph()

    val lines = verticalList(t).collect { case h: HBox => h }
    lines.length shouldBe 1
    texts(lines.head) should contain("word")
  }

  private def hasIndentBox(line: HBox): Boolean =
    line.boxes.exists { case h: HSpaceBox => h.indent; case _ => false }

  "the paragraph a superscript opens is indented when the indent state is on" in {
    val (t, proc) = fixture()
    t.indentParagraph = true

    proc.process("\\textsup{1}word")
    t.paragraph()

    val firstLine = verticalList(t).collect { case h: HBox => h }.head
    hasIndentBox(firstLine) shouldBe true
  }

  // \verb used to add its box straight to the vertical list, so a paragraph that began with a command name came out
  // as that name alone on a line, with the rest of the paragraph below it.
  "\\verb that leads a paragraph opens it, on one line with the words after it" in {
    val (t, proc) = fixture()

    proc.process("\\verb|\\ic| draws a box")
    t.paragraph()

    val items = verticalList(t)

    items.collect { case c: CharBox => c } shouldBe empty

    val lines = items.collect { case h: HBox => h }
    lines.length shouldBe 1
    texts(lines.head) should contain allOf ("\\ic", "draws", "box")
  }

  "the paragraph \\verb opens honours the indent state" in {
    val (t, proc) = fixture()
    t.indentParagraph = true

    proc.process("\\verb|x| word")
    t.paragraph()

    hasIndentBox(verticalList(t).collect { case h: HBox => h }.head) shouldBe true

    val (t2, proc2) = fixture()
    t2.indentParagraph = false

    proc2.process("\\verb|x| word")
    t2.paragraph()

    hasIndentBox(verticalList(t2).collect { case h: HBox => h }.head) shouldBe false
  }

  "\\verb inside a paragraph stays in it, with its spaces" in {
    val (t, proc) = fixture()

    proc.process("before \\verb|mid| after")
    t.paragraph()

    val lines = verticalList(t).collect { case h: HBox => h }
    lines.length shouldBe 1
    texts(lines.head) shouldBe List("before", "mid", "after")
  }

  // The LR boxes are horizontal material, as LaTeX's are (each begins with \leavevmode): in vertical mode they
  // open a paragraph instead of standing on the vertical list as a line of their own.
  private val lrBoxes = Seq(
    "\\mbox{B}",
    "\\makebox{B}",
    "\\makebox[40pt][c]{B}",
    "\\fbox{B}",
    "\\framebox{B}",
    "\\colorbox{yellow}{B}",
    "\\fcolorbox{red}{yellow}{B}",
    "\\rotatebox{10}{B}",
    "\\scalebox{2}{B}",
    "\\reflectbox{B}",
    "\\resizebox{20pt}{!}{B}",
    "\\raisebox{2pt}{B}",
    "\\underline{B}",
  )

  "an LR box that leads a paragraph opens it, on one line with the words after it" in {
    for src <- lrBoxes do
      withClue(src) {
        val (t, proc) = fixture()

        proc.process(s"$src word after")
        t.paragraph()

        // one paragraph line, holding the box (the line's first item after any indent) and the words, and
        // nothing but lines and glue on the vertical list — the box did not land there on its own
        val items = verticalList(t)
        val lines = items.collect { case h: HBox => h }
        lines.length shouldBe 1
        items.filterNot(_.isInstanceOf[HBox]).filter(_.width > 0) shouldBe empty
        texts(lines.head) should contain allOf ("word", "after")
        lines.head.boxes.count(b => !b.isInstanceOf[CharBox] && b.width > 0 && !b.isInstanceOf[HSpaceBox]) should be >= 1
      }
  }

  "the paragraph an LR box opens honours the indent state" in {
    for src <- lrBoxes; indent <- Seq(true, false) do
      withClue(s"$src indent=$indent") {
        val (t, proc) = fixture()
        t.indentParagraph = indent

        proc.process(s"$src word")
        t.paragraph()

        hasIndentBox(verticalList(t).collect { case h: HBox => h }.head) shouldBe indent
      }
  }

  "an LR box inside a paragraph stays in it" in {
    for src <- lrBoxes do
      withClue(src) {
        val (t, proc) = fixture()

        proc.process(s"before $src after")
        t.paragraph()

        val lines = verticalList(t).collect { case h: HBox => h }
        lines.length shouldBe 1
        texts(lines.head) should contain allOf ("before", "after")
      }
  }

  "an LR box inside an \\hbox opens no paragraph" in {
    for src <- lrBoxes do
      withClue(src) {
        val (t, proc) = fixture()
        t.indentParagraph = true

        proc.process(s"\\hbox{$src}")

        val lines = verticalList(t).collect { case h: HBox => h }
        lines.length shouldBe 1
        hasIndentBox(lines.head) shouldBe false
      }
  }

  "a bare \\hbox is still a vertical-list item, so a stack of them stays a stack" in {
    val (t, proc) = fixture()
    t.indentParagraph = true

    proc.process("\\hbox{one}\\hbox{two}")

    val lines = verticalList(t).collect { case h: HBox => h }
    lines.map(texts) shouldBe List(List("one"), List("two"))
    lines.foreach(b => hasIndentBox(b) shouldBe false)
  }

  "the paragraph a superscript opens is flush when the indent state is off" in {
    val (t, proc) = fixture()
    t.indentParagraph = false

    proc.process("\\textsup{1}word")
    t.paragraph()

    val firstLine = verticalList(t).collect { case h: HBox => h }.head
    hasIndentBox(firstLine) shouldBe false
  }
