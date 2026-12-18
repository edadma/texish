package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Box, CharBox, Glue, HBox, HSpaceBox, HeadlessTypesetter, ListingStrip, Penalty, Typesetter, VSpaceBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** The listing look settings (`\set codesize`, `codeabove`, `codebackground`, `codeminlines`, … and their
  * `verbatim…` twins): with none set a listing is laid out as it always was; each one, set, changes only its own
  * aspect. */
class ListingStyleTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val added = ArrayBuffer[Box]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)

  private def fixture(): (Capture, Processor, ArrayBuffer[String]) =
    val t       = new Capture
    val warned  = ArrayBuffer[String]()
    t.warningSink = warned += _
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc, warned)

  private val fiveLines = "\\code{a\nb\nc\nd\ne}"

  private def charSize(b: Box): Double = b match
    case h: HBox    => h.boxes.collectFirst { case c: CharBox => c.font.size }.get
    case other      => fail(s"not a line: $other")

  "with no setting a listing is the original stack of plain line boxes" in {
    val (t, proc, warned) = fixture()
    proc.process(fiveLines)
    t.added.count(_.isInstanceOf[HBox]) shouldBe 5
    t.added.exists(b => b.isInstanceOf[Penalty] || b.isInstanceOf[VSpaceBox] || b.isInstanceOf[ListingStrip]) shouldBe false
    warned shouldBe empty
  }

  "codesize sets the listing face's size and leads it at 1.2x, restoring the running leading after" in {
    val (t, proc, _) = fixture()
    val before       = t.getGlue("baselineskip").naturalSize
    proc.process("\\set codesize 8.5\n\\code{x}")
    charSize(t.added.collect { case h: HBox => h }.head) shouldBe 8.5
    t.getGlue("baselineskip").naturalSize shouldBe before
  }

  "codeleading sets the listing's baseline distance" in {
    val (t, proc, _) = fixture()
    proc.process("\\set codesize 8\n\\set codeleading 11\n\\set codebar gray\n\\code{x\ny\nz}")
    // a middle strip is exactly one leading tall, and strips meet with no glue, so baselines are 11pt apart
    val strips = t.added.collect { case s: ListingStrip => s }
    (strips(1).ascent + strips(1).descent) shouldBe 11.0 +- 1e-9
  }

  "codeabove and codebelow put space around the listing" in {
    val (t, proc, _) = fixture()
    proc.process("\\set codeabove 6\n\\set codebelow 7\n\\code{x\ny}")
    // glue, as \vskip is: a page may break at the space below (see ListingExactTests), never at the space above,
    // which is \nobreak\vskip
    t.added.head should matchPattern { case p: Penalty if p.penalty == Penalty.Inhibit => }
    t.added(1) should matchPattern { case g: Glue if g.naturalSize == 6.0 && !g.nobreak => }
    t.added.last should matchPattern { case g: Glue if g.naturalSize == 7.0 && !g.nobreak => }
    t.added.exists(_.isInstanceOf[VSpaceBox]) shouldBe false
  }

  "codeminlines forbids a break that would leave fewer lines at either end" in {
    val (t, proc, _) = fixture()
    proc.process("\\set codeminlines 2\n" + fiveLines)
    // a b | c | d e: breaks after a and after d are forbidden, after b and after c allowed
    val items = t.added.toSeq
    items.count { case p: Penalty => p.penalty == Penalty.Inhibit; case _ => false } shouldBe 2
    val pattern = items.map { case _: Penalty => "p"; case _: HBox => "l"; case _ => "" }.mkString
    pattern shouldBe "lplllpl"
  }

  "codeminlines keeps a short listing whole" in {
    val (t, proc, _) = fixture()
    proc.process("\\set codeminlines 2\n\\code{a\nb\nc}")
    t.added.count(_.isInstanceOf[Penalty]) shouldBe 2
  }

  "a decoration sets each line as a strip the width of the measure, padded at the ends" in {
    val (t, proc, _) = fixture()
    proc.process("\\set codebackground {#eeeeee}\n\\set codepadding 5\n\\code{a\nb\nc}")
    val strips = t.added.collect { case s: ListingStrip => s }
    strips.length shouldBe 3
    strips.foreach(_.width shouldBe t.getNumber("hsize"))
    strips.foreach(_.inset shouldBe 5.0)
    strips(0).first shouldBe true
    strips(1).first shouldBe false
    strips(2).last shouldBe true
    strips(0).ascent - strips(1).ascent shouldBe 5.0 +- 1e-9
    strips(2).descent - strips(1).descent shouldBe 5.0 +- 1e-9
    // strutted to one leading: consecutive strips meet exactly
    (strips(1).ascent + strips(1).descent) shouldBe t.getGlue("baselineskip").naturalSize +- 1e-9
  }

  "a frame grows the ends by its width and a bar sets the text in past it" in {
    val (t, proc, _) = fixture()
    proc.process("\\set codeframe black\n\\set codeframewidth 1\n\\set codebar {#3366cc}\n\\set codebarwidth 3\n\\code{a\nb}")
    val strips = t.added.collect { case s: ListingStrip => s }
    strips.head.inset shouldBe 3.0 + 4.0 // bar + default padding
    strips.head.ascent - strips.last.ascent shouldBe 5.0 +- 1e-9 // padding + frame
  }

  "a line wider than the measure is reported as overfull, naming it, and still set" in {
    val (t, proc, warned) = fixture()
    val long              = "x" * 400
    proc.process(s"\\code{short\n$long}")
    warned.length shouldBe 1
    warned.head should include("overfull listing line 2")
    warned.head should include("xxxx")
    t.added.count(_.isInstanceOf[HBox]) shouldBe 2
  }

  "a decorated listing's room is the measure less its insets" in {
    val (t, proc, warned) = fixture()
    val chars             = (t.getNumber("hsize") / 6.0).toInt // about the measure in a 10pt mono face
    proc.process("\\set codebackground {#eeeeee}\n\\set codepadding 40\n\\code{" + ("x" * chars) + "}")
    warned.exists(_.contains("overfull listing line 1")) shouldBe true
  }

  "the verbatim family is styled independently of the code family" in {
    val (t, proc, _) = fixture()
    proc.process("\\set codebackground {#eeeeee}\n\\begin{verbatim}\nout\n\\end{verbatim}\n")
    t.added.exists(_.isInstanceOf[ListingStrip]) shouldBe false
    val (t2, proc2, _) = fixture()
    proc2.process("\\set verbatimbar {#888888}\n\\begin{verbatim}\nout\n\\end{verbatim}\n\\code{x}")
    t2.added.count(_.isInstanceOf[ListingStrip]) shouldBe 1 // the verbatim line; the code line is plain
  }

  "a group scopes a per-listing look" in {
    val (t, proc, _) = fixture()
    proc.process("{\\set codebackground {#eeeeee}\n\\code{a}}\n\\code{b}")
    t.added.count(_.isInstanceOf[ListingStrip]) shouldBe 1
  }

  /** The open paragraph's list — the text set after the listing, still unbroken. */
  private def openParagraph(t: Capture): List[Box] =
    t.mode match
      case p: io.github.edadma.texish.ParagraphMode => p.list
      case other                                     => fail(s"no open paragraph: $other")

  "text right after a listing continues flush; after a blank line it is a new, indented paragraph" in {
    for listing <- Seq("\\code{x}", "\\begin{code}\nx\n\\end{code}", "\\begin{verbatim}\nx\n\\end{verbatim}") do
      val (t, proc, _) = fixture()
      proc.process(s"Some text.\n\nIntro:\n$listing\nand more.")
      withClue(listing) {
        openParagraph(t).head shouldBe a[CharBox] // the text itself: no indent, no stray space before it
      }
      val (t2, proc2, _) = fixture()
      proc2.process(s"Some text.\n\nIntro:\n$listing\n\nA new paragraph.")
      withClue(listing) {
        val para = openParagraph(t2)
        para.head should matchPattern { case h: HSpaceBox if h.indent => }
        para(1) shouldBe a[CharBox] // one indent, nothing more
      }
  }

  "a listing changes nothing in the text after it: interword glue and leading are the running ones again" in {
    val (t, proc, _) = fixture()
    val space        = t.getGlue("spaceskip")
    val xspace       = t.getGlue("xspaceskip")
    val lead         = t.getGlue("baselineskip")
    // the group is left open on purpose, to read the settings still inside it; the end of input reports it as never
    // closed once everything before has run
    val e = intercept[io.github.edadma.texish.TexishException](
      proc.process("{Intro:\n\\code{x}\n\\begin{code}\ny\n\\end{code}\n\\begin{verbatim}\nz\n\\end{verbatim}\nafter"),
    )
    e.getMessage should include("never closed")
    t.getGlue("spaceskip") shouldBe space
    t.getGlue("xspaceskip") shouldBe xspace
    t.getGlue("baselineskip") shouldBe lead
    t.currentFont.typeface should not be "jetbrains"
  }
