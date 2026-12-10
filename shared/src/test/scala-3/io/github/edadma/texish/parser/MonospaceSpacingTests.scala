package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, Builder, CharBox, HBox, HSpaceBox, HeadlessTypesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream

/** A monospace face's interword glue is rigid, as TeX's typewriter fonts have zero stretch and shrink: code set in a
  * justified paragraph (`LW r1, [r2 + 4]`) keeps one character's width between its words, and only the text around it
  * stretches to fill the line.
  */
class MonospaceSpacingTests extends AnyFreeSpec with Matchers:

  private def fixture(): (HeadlessTypesetter, Processor) =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  private def lines(src: String, hsize: Double): List[HBox] =
    val (t, proc) = fixture()
    t.set("hsize", hsize)
    t.set("tolerance", 10000)
    Console.withOut(new ByteArrayOutputStream) {
      proc.process(src)
      t.paragraph()
    }
    t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h }.toList

  // The widths of the interword spaces of `line` whose neighbours on both sides are, or are not, monospace.
  private def gaps(line: HBox, mono: Boolean): List[Double] =
    val bs = line.boxes.toIndexedSeq
    def isMono(b: Box) = b match
      case c: CharBox => c.monospace == mono
      case _          => false
    (1 until bs.length - 1).collect {
      case i if bs(i).isInstanceOf[HSpaceBox] && isMono(bs(i - 1)) && isMono(bs(i + 1)) => bs(i).width
    }.toList

  "a monospace face's interword glue has no stretch or shrink, after a sentence too" in {
    val (t, proc) = fixture()
    proc.process("\\ttfamily")
    val space = t.currentFont.space
    t.getGlue("spaceskip").naturalSize shouldBe space
    t.getGlue("spaceskip").stretch shouldBe 0.0
    t.getGlue("spaceskip").shrink shouldBe 0.0
    t.getGlue("xspaceskip").naturalSize shouldBe space
    t.getGlue("xspaceskip").stretch shouldBe 0.0
    t.getGlue("xspaceskip").shrink shouldBe 0.0
  }

  "a text face's interword glue still stretches and shrinks" in {
    val (t, proc) = fixture()
    proc.process("\\ttfamily\\rmfamily")
    t.getGlue("spaceskip").stretch should be > 0.0
    t.getGlue("spaceskip").shrink should be > 0.0
  }

  "in a justified paragraph the code keeps its spacing and only the text around it stretches" in {
    val src = "\\noindent " + Seq.fill(10)("load \\mono{LW r1, [r2 + 4]} then").mkString(" ") + "\n"
    val set = lines(src, 230)
    val justified = set.init // the last line is set at its natural width
    justified.length should be > 2

    val monoGaps  = justified.flatMap(gaps(_, mono = true))
    val romanGaps = justified.flatMap(gaps(_, mono = false))
    monoGaps should not be empty
    romanGaps should not be empty

    val (t, proc) = fixture()
    proc.process("\\ttfamily")
    val monoSpace = t.currentFont.space
    all(monoGaps) shouldBe monoSpace +- 1e-9
    // the slack went to the text: its gaps stretched or shrank away from their natural width
    val (t2, proc2) = fixture()
    proc2.process("\\rmfamily")
    val romanSpace = t2.currentFont.space
    romanGaps.exists(g => math.abs(g - romanSpace) > 0.01) shouldBe true
  }

  "a declaration (\\ttfamily, \\bfseries) takes its face's own interword glue, as \\mono does" in {
    val (t, proc) = fixture()
    proc.process("\\bfseries")
    t.getGlue("spaceskip").naturalSize shouldBe t.currentFont.space
    t.getGlue("spaceskip").stretch should be > 0.0
    proc.process("\\ttfamily")
    t.getGlue("spaceskip").stretch shouldBe 0.0
    proc.process("\\rmfamily")
    t.getGlue("spaceskip").stretch should be > 0.0
  }

  "the glue is restored with the font at the end of a group" in {
    val (t, proc) = fixture()
    val before    = t.getGlue("spaceskip").stretch
    proc.process("{\\ttfamily x}")
    t.getGlue("spaceskip").stretch shouldBe before
  }
