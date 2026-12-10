package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Box, Color, FillRule, HeadlessTypesetter, PictureBox, PictureMode, PictureOp, TexishException, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** `\clip` collects an outline: shapes inside it add to the clip path and paint nothing. `\fillrule` chooses the
  * rule fills and clips use, scoped to the group. These tests read the display list the primitives build. */
class PictureClipFillTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val pictures = ArrayBuffer[PictureBox]()
    override infix def add(box: Box): Typesetter =
      box match
        case pb: PictureBox => pictures += pb
        case _              =>
      super.add(box)

  private def run(src: String): Vector[PictureOp] =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)
    t.pictures should have size 1
    t.pictures.head.displayList

  private def pic(body: String): Vector[PictureOp] = run(s"\\picture width:100 height:100 {$body}")

  private def isPaint(op: PictureOp): Boolean = op.isInstanceOf[PictureOp.Paint]

  private def clipBody(ops: Vector[PictureOp]): Vector[PictureOp] =
    ops.slice(ops.indexOf(PictureOp.NewPath), ops.indexOf(PictureOp.Clip))

  // ─── a shape inside \clip contributes outline and paints nothing ────────────────

  "a \\clip of segment commands still builds the clip path (control)" in {
    val ops = pic("\\fill{red}\\clip{\\moveto{0 0}\\lineto{10 0}\\lineto{10 10}\\close}")
    ops.exists(isPaint) shouldBe false
    ops.count(_ == PictureOp.Clip) shouldBe 1
  }

  for (name, src) <- Seq(
      "rect"    -> "\\rect{0 40 100 20}",
      "circle"  -> "\\circle{50 50 20}",
      "ellipse" -> "\\ellipse{50 50 30 10}",
      "polygon" -> "\\polygon{0 0 10 0 10 10}",
      "arc"     -> "\\arc{50 50 20 0 90}",
      "path"    -> "\\path{\\moveto{0 0}\\lineto{10 0}\\lineto{10 10}\\close}",
      "line"    -> "\\line{0 0 10 10}",
    )
  do
    s"\\$name inside \\clip adds outline, paints nothing, and a later shape still paints" in {
      val ops = pic(s"\\fill{red}\\clip{$src}\\circle{50 50 5}")
      val clip = ops.indexOf(PictureOp.Clip)
      clip should be > 0
      ops.take(clip).exists(isPaint) shouldBe false
      ops.drop(clip).count(isPaint) shouldBe 1
      ops.drop(clip) should contain(PictureOp.Paint(Some(Color("red")), None))
    }

  "several shapes in one \\clip body make one path" in {
    val ops  = pic("\\clip{\\rect{0 0 10 10}\\circle{50 50 5}\\path{\\moveto{80 80}\\lineto{90 80}\\lineto{90 90}\\close}}")
    val body = clipBody(ops)
    body.count(_ == PictureOp.NewPath) shouldBe 1
    body.count(_ == PictureOp.Close) shouldBe 3
    ops.count(_ == PictureOp.Clip) shouldBe 1
  }

  "a circle after another shape in a clip starts with its own moveto, so no bridge joins them" in {
    val body = clipBody(pic("\\clip{\\rect{0 0 10 10}\\circle{50 50 5}}"))
    val arc  = body.indexWhere(_.isInstanceOf[PictureOp.Arc])
    body(arc - 1) shouldBe PictureOp.MoveTo(55, 50)
  }

  "a lone circle outside \\clip keeps its list: no extra moveto" in {
    val ops = pic("\\circle{50 50 5}")
    ops.exists(_.isInstanceOf[PictureOp.MoveTo]) shouldBe false
  }

  "a clip inside a group is closed with the group, and the shapes after it paint" in {
    val ops = pic("\\fill{red}\\group{\\clip{\\rect{0 0 10 10}}\\rect{1 1 2 2}}\\circle{50 50 5}")
    val gs  = ops.indexOf(PictureOp.GSave)
    val cl  = ops.indexOf(PictureOp.Clip)
    val gr  = ops.indexOf(PictureOp.GRestore)
    (gs < cl && cl < gr) shouldBe true
    ops.slice(cl, gr).count(isPaint) shouldBe 1 // the rect inside the group paints
    ops.drop(gr).count(isPaint) shouldBe 1      // so does the circle after it
  }

  "the clip flag does not outlive the body" in {
    val ops = pic("\\clip{\\rect{0 0 10 10}}\\rect{1 1 2 2}")
    ops.drop(ops.indexOf(PictureOp.Clip)).count(isPaint) shouldBe 1
  }

  "\\at, \\glyph and \\arrow inside \\clip are errors" in {
    for src <- Seq("\\at{5 5}{x}", "\\glyph{5 5}{65}", "\\arrow{0 0 10 10}", "\\arrowhead{0 0 10 10}") do
      val e = intercept[TexishException](pic(s"\\clip{$src}"))
      e.getMessage should include("not allowed inside \\clip")
  }

  "\\path arrow: inside \\clip is an error" in {
    val e = intercept[TexishException](pic("\\clip{\\path arrow:end {\\moveto{0 0}\\lineto{10 10}}}"))
    e.getMessage should include("inside \\clip")
  }

  "\\at after a \\clip body still works" in {
    noException should be thrownBy pic("\\clip{\\rect{0 0 10 10}}\\at{5 5}{x}")
  }

  // ─── \fillrule ──────────────────────────────────────────────────────────────────

  "\\fillrule emits the rule, and nothing is emitted by default" in {
    pic("\\rect{0 0 1 1}").exists(_.isInstanceOf[PictureOp.SetFillRule]) shouldBe false
    pic("\\fillrule{evenodd}\\rect{0 0 1 1}") should contain(PictureOp.SetFillRule(FillRule.EvenOdd))
    pic("\\fillrule{nonzero}") should contain(PictureOp.SetFillRule(FillRule.NonZero))
  }

  "\\fillrule precedes the paint and the clip it governs" in {
    val ops = pic("\\fillrule{evenodd}\\clip{\\rect{0 0 1 1}}\\rect{0 0 1 1}")
    val set = ops.indexOf(PictureOp.SetFillRule(FillRule.EvenOdd))
    set should be < ops.indexOf(PictureOp.Clip)
    set should be < ops.indexWhere(isPaint)
  }

  "an unknown fill rule is an error naming the choices" in {
    val e = intercept[TexishException](pic("\\fillrule{sideways}"))
    e.getMessage should include("unknown fill rule 'sideways'")
    e.getMessage should include("evenodd")
  }

  "\\fillrule outside a picture is an error" in {
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    intercept[TexishException](proc.process("\\fillrule{evenodd}")).getMessage should include("only allowed inside \\picture")
  }

  "the fill rule is restored at the end of a \\group (collection state)" in {
    val t  = new HeadlessTypesetter
    val pm = new PictureMode(t, 10, 10)
    pm.fillRule shouldBe FillRule.NonZero
    pm.groupBegin()
    pm.setFillRule(FillRule.EvenOdd)
    pm.fillRule shouldBe FillRule.EvenOdd
    pm.groupEnd()
    pm.fillRule shouldBe FillRule.NonZero
  }

  "fillrule names are case-insensitive and accept even-odd" in {
    FillRule.fromString("EvenOdd") shouldBe Some(FillRule.EvenOdd)
    FillRule.fromString("even-odd") shouldBe Some(FillRule.EvenOdd)
    FillRule.fromString("NonZero") shouldBe Some(FillRule.NonZero)
    FillRule.fromString("winding") shouldBe None
  }
