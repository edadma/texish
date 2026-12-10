package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, Builder, HBox, HeadlessTypesetter, LeaderBox, RuleBox, VerticalBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** As in TeX, a rule's height and depth may each be negative: its ink runs from -depth to height, it paints nothing
  * when height + depth is not positive, and a box holding it measures from the largest height and depth of its
  * contents (starting at zero).
  */
class NegativeRuleTests extends AnyFreeSpec with Matchers:

  private class RectRecorder extends HeadlessTypesetter:
    val rects = ArrayBuffer.empty[(Double, Double, Double, Double)]
    override def fillRect(x: Double, y: Double, width: Double, height: Double): Unit = rects += ((x, y, width, height))

  private def vlist(src: String): List[Box] =
    val t       = new HeadlessTypesetter
    t.set("vsize", 1.0e9)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process(src)
      t.paragraph()
    }
    t.mode.asInstanceOf[Builder].list

  private def hbox(src: String): HBox = vlist(src).collectFirst { case h: HBox => h }.get

  /** Draws the box with its baseline at y = 100 and returns the rectangles painted. */
  private def painted(b: Box): Seq[(Double, Double, Double, Double)] =
    val t = new RectRecorder
    b.draw(t, 0, 100)
    t.rects.toSeq

  private val eps = 1e-9

  "the raised-rule leader" - {
    "renders and the leader fills the space" in {
      val line   = hbox("\\hbox to:2in{A\\leaders\\hbox{\\vrule width:1 height:2.8 depth:-2.3}{0pt plus 1fil}B}")
      val leader = line.boxes.collectFirst { case l: LeaderBox => l }.get
      leader.width should be > 100.0
      line.width shouldBe 144.0 +- 1e-6
    }
  }

  "an \\hbox around a raised \\vrule" - {
    "has the rule's height and a depth that stays zero" in {
      val b = hbox("\\hbox{\\vrule width:1 height:2.8 depth:-2.3}")
      b.ascent shouldBe 2.8 +- eps
      b.descent shouldBe 0.0 +- eps
    }
    "takes the maximum over its contents" in {
      val b = hbox("\\hbox{\\vrule width:1 height:2.8 depth:-2.3\\vrule width:1 height:1 depth:4}")
      b.ascent shouldBe 2.8 +- eps
      b.descent shouldBe 4.0 +- eps
    }
    "paints a bar from 2.3 above the baseline up to 2.8" in {
      val rects = painted(hbox("\\hbox{\\vrule width:1 height:2.8 depth:-2.3}"))
      rects should have size 1
      val (_, y, w, h) = rects.head
      y shouldBe 100 - 2.8 +- eps
      h shouldBe 0.5 +- 1e-9
      w shouldBe 1.0 +- eps
    }
  }

  "a rule whose height plus depth is not positive" - {
    "paints nothing and gives no error when the sum is zero" in {
      val b = hbox("\\hbox{\\vrule width:1 height:2 depth:-2}")
      painted(b) shouldBe empty
    }
    "paints nothing when the sum is negative" in {
      val b = hbox("\\hbox{\\vrule width:1 height:1 depth:-3}")
      painted(b) shouldBe empty
    }
  }

  "a rule with a negative height" - {
    "paints from -depth up to the (lower) top and keeps the box height at zero" in {
      val b = hbox("\\hbox{\\vrule width:1 height:-1 depth:3}")
      b.ascent shouldBe 0.0 +- eps
      b.descent shouldBe 3.0 +- eps
      val rects = painted(b)
      rects should have size 1
      val (_, y, _, h) = rects.head
      y shouldBe 100 + 1.0 +- eps
      h shouldBe 2.0 +- eps
    }
    "with no room for ink paints nothing" in {
      painted(hbox("\\hbox{\\vrule width:1 height:-3 depth:1}")) shouldBe empty
    }
  }

  "\\hrule with a negative depth in a \\vbox" - {
    "is accepted and the rule keeps its height and depth" in {
      val v = vlist("\\vbox{\\hrule width:20pt height:2.8 depth:-2.3}").collectFirst { case v: VerticalBox => v }.get
      val r = v.boxes.collectFirst { case r: RuleBox => r }.get
      r.ascent shouldBe 2.8 +- eps
      r.descent shouldBe -2.3 +- eps
      r.height shouldBe 0.5 +- 1e-9
    }
    "paints the 0.5pt bar" in {
      val v     = vlist("\\vbox{\\hrule width:20pt height:2.8 depth:-2.3}").collectFirst { case v: VerticalBox => v }.get
      val r     = v.boxes.collectFirst { case r: RuleBox => r }.get
      val rects = painted(r)
      rects should have size 1
      rects.head._4 shouldBe 0.5 +- 1e-9
    }
    "with height plus depth not positive paints nothing" in {
      val r = vlist("\\hrule width:20pt height:1 depth:-1").collectFirst { case r: RuleBox => r }.get
      painted(r) shouldBe empty
    }
  }
