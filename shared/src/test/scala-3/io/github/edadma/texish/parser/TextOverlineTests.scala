package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Box, HeadlessTypesetter, OverlineBox, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** \overline in text: a bar over the content, as an active-low signal name is written (R/\overline{W}). In math it
  * is the math bar and is covered with the other math constructions; this is the text half, which used to be an
  * error. The HeadlessTypesetter gives every character a width of 6 and an ascent of 8.
  */
class TextOverlineTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val added = ArrayBuffer[Box]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)

  private def fixture(): (Capture, Processor) =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  private def overlines(t: Capture): Vector[OverlineBox] = t.added.collect { case o: OverlineBox => o }.toVector

  "\\overline in text wraps its content in a barred box as wide as the content" in {
    val (t, proc) = fixture()
    proc.process("R/\\overline{WE}")
    val bars = overlines(t)
    bars should have size 1
    bars.head.width shouldBe 12.0
  }

  "the bar is scaled to the font and the box grows to hold it" in {
    val (t, proc) = fixture()
    proc.process("\\overline{W}")
    val bar  = overlines(t).head
    val size = t.currentFont.size
    bar.thickness shouldBe (size * 0.06) +- 1e-9
    bar.gap shouldBe (size * 0.1) +- 1e-9
    bar.ascent shouldBe (bar.inner.ascent + bar.gap + bar.thickness) +- 1e-9
    bar.descent shouldBe bar.inner.descent
  }

  "a barred box measures taller than the plain one, as wide" in {
    val (_, proc) = fixture()
    proc.process("\\setbox a \\hbox{AS}\\setbox b \\hbox{\\overline{AS}}\\set ha {\\ht a}\\set hb {\\ht b}\\set wa {\\wd a}\\set wb {\\wd b}")
    val (ha, hb) = (proc.handler.get("ha"), proc.handler.get("hb"))
    (ha, hb) match
      case (Value.Dimen(a), Value.Dimen(b)) => b should be > a
      case other                            => fail(s"not dimensions: $other")
    proc.handler.get("wa") shouldBe proc.handler.get("wb")
  }

  "in vertical mode it starts a paragraph, as \\underline does" in {
    val (t, proc) = fixture()
    noException should be thrownBy proc.process("\\overline{AS} asserted\\par")
    overlines(t) should have size 1
  }

  "an empty argument is an empty barred box" in {
    val (t, proc) = fixture()
    proc.process("x\\overline{}y")
    overlines(t).map(_.width) shouldBe Vector(0.0)
  }

  "it nests and takes other markup" in {
    val (t, proc) = fixture()
    proc.process("\\overline{\\bold{A}\\overline{B}}")
    overlines(t) should have size 2
  }

  "in math it is still the math bar, not a text box" in {
    val (t, proc) = fixture()
    proc.process("$\\overline{x}$")
    overlines(t) shouldBe empty
  }
