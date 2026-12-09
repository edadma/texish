package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, Builder, HBox, HeadlessTypesetter, RuleBox, VSpaceBox, VerticalBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** \hrule and \vrule take TeX's defaults and honour every dimension keyword; \kern follows the direction of the
  * list it lands in.
  */
class RuleKernTests extends AnyFreeSpec with Matchers:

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

  private def rule(src: String): RuleBox = vlist(src).collectFirst { case r: RuleBox => r }.get

  /** The first rule found in the first line of the document, i.e. a \vrule resolved by its HBox. */
  private def inlineRule(src: String): RuleBox =
    vlist(src).collectFirst { case h: HBox => h.boxes.collectFirst { case r: RuleBox => r } }.flatten.get

  private def vbox(src: String): VerticalBox = vlist(src).collectFirst { case v: VerticalBox => v }.get

  private val eps = 1e-9

  "\\hrule" - {
    "is 0.4pt high and 0pt deep by default" in {
      val r = rule("\\hrule")
      r.ascent shouldBe 0.4 +- eps
      r.descent shouldBe 0.0 +- eps
      r.running shouldBe true
    }
    "height: sets the thickness" in {
      rule("\\hrule height:2pt").ascent shouldBe 2.0 +- eps
    }
    "a unit-less height is points" in {
      rule("\\hrule height:2").ascent shouldBe 2.0 +- eps
    }
    "depth: sets the depth" in {
      val r = rule("\\hrule height:0.4pt depth:1.5pt")
      r.ascent shouldBe 0.4 +- eps
      r.descent shouldBe 1.5 +- eps
    }
    "height:0.4pt depth:0pt is the default rule" in {
      val r = rule("\\hrule height:0.4pt depth:0pt")
      r.ascent shouldBe 0.4 +- eps
      r.descent shouldBe 0.0 +- eps
    }
    "ascent: and descent: remain synonyms of height: and depth:" in {
      val r = rule("\\hrule ascent:1.4 descent:0.6")
      r.ascent shouldBe 1.4 +- eps
      r.descent shouldBe 0.6 +- eps
    }
    "height: wins over ascent:" in {
      rule("\\hrule ascent:5 height:2").ascent shouldBe 2.0 +- eps
    }
    "width: gives the exact width and is not running" in {
      val r = rule("\\hrule width:50pt")
      r.width shouldBe 50.0 +- eps
      r.running shouldBe false
    }
    "three rules of different height measure differently" in {
      val heights = vlist("\\hrule\n\\hrule height:2pt\n\\hrule height:0.4pt depth:0pt").collect {
        case r: RuleBox => r.height
      }
      heights.map(h => math.round(h * 10).toInt) shouldBe List(4, 20, 4)
    }
    "in a \\vbox takes the width of the box" in {
      val v = vbox("\\vbox{\\hbox to:100pt{}\\hrule}")
      val r = v.boxes.collectFirst { case r: RuleBox => r }.get
      r.width shouldBe 100.0 +- eps
      v.width shouldBe 100.0 +- eps
    }
  }

  "\\vrule" - {
    "is 0.4pt wide by default" in {
      inlineRule("\\hbox{a\\vrule b}\n").width shouldBe 0.4 +- eps
    }
    "width: sets the thickness" in {
      inlineRule("\\hbox{a\\vrule width:3pt b}\n").width shouldBe 3.0 +- eps
    }
    "runs to the height and depth of its line by default" in {
      val line = vlist("\\hbox{a\\vrule b}").collectFirst { case h: HBox => h }.get
      val r    = line.boxes.collectFirst { case r: RuleBox => r }.get
      r.ascent shouldBe line.ascent +- eps
      r.descent shouldBe line.descent +- eps
    }
    "height: fixes the height and leaves the depth running" in {
      val line = vlist("\\hbox{a\\vrule height:30pt b}").collectFirst { case h: HBox => h }.get
      val r    = line.boxes.collectFirst { case r: RuleBox => r }.get
      r.ascent shouldBe 30.0 +- eps
      line.ascent shouldBe 30.0 +- eps
    }
    "height: and depth: fix both" in {
      val r = vlist("\\hbox{\\vrule height:9pt depth:3pt}").collectFirst { case h: HBox => h }.get.boxes
        .collectFirst { case r: RuleBox => r }.get
      r.ascent shouldBe 9.0 +- eps
      r.descent shouldBe 3.0 +- eps
    }
    "ascent: and descent: remain synonyms" in {
      val r = vlist("\\hbox{\\vrule ascent:7 descent:2}").collectFirst { case h: HBox => h }.get.boxes
        .collectFirst { case r: RuleBox => r }.get
      r.ascent shouldBe 7.0 +- eps
      r.descent shouldBe 2.0 +- eps
    }
  }

  "\\kern" - {
    def height(src: String): Double = vbox(src).height

    "in a \\vbox adds that much vertical space" in {
      val plain = height("\\vbox{\\hbox{G}\\hbox{H}}")
      height("\\vbox{\\hbox{G}\\kern 20pt\\hbox{H}}") shouldBe plain + 20.0 +- eps
    }
    "in a \\vbox equals \\vskip of the same size" in {
      height("\\vbox{\\hbox{G}\\kern 20pt\\hbox{H}}") shouldBe height("\\vbox{\\hbox{G}\\vskip 20pt\\hbox{H}}") +- eps
    }
    "does not replace the interline glue between the boxes" in {
      val g = vbox("\\vbox{\\hbox{G}\\kern 20pt\\hbox{H}}").boxes
      g.exists(_.isInstanceOf[VSpaceBox]) shouldBe true
      g.count(_.isInstanceOf[HBox]) shouldBe 2
      g.map(_.height).sum should be > (g.collect { case h: HBox => h.height }.sum + 20.0)
    }
    "negative closes the gap" in {
      val plain = height("\\vbox{\\hbox{G}\\hbox{H}}")
      height("\\vbox{\\hbox{G}\\kern -3pt\\hbox{H}}") shouldBe plain - 3.0 +- eps
    }
    "in a \\vtop adds vertical space" in {
      val plain = vlist("\\vtop{\\hbox{G}\\hbox{H}}").collectFirst { case v: VerticalBox => v.height }.get
      val kern  = vlist("\\vtop{\\hbox{G}\\kern 20pt\\hbox{H}}").collectFirst { case v: VerticalBox => v.height }.get
      kern shouldBe plain + 20.0 +- eps
    }
    "a unit-less number is points" in {
      val plain = height("\\vbox{\\hbox{G}\\hbox{H}}")
      height("\\vbox{\\hbox{G}\\kern 20\\hbox{H}}") shouldBe plain + 20.0 +- eps
    }
    "on the main vertical list lands between paragraphs" in {
      val without = vlist("alpha\n\nbeta\n").map(_.height).sum
      val kerned  = vlist("alpha\n\n\\kern 20pt\n\nbeta\n").map(_.height).sum
      kerned shouldBe without + 20.0 +- eps
    }
    "in horizontal mode stays horizontal" in {
      val plain = vlist("\\hbox{ab}").collectFirst { case h: HBox => h }.get
      val kern  = vlist("\\hbox{a\\kern 5pt b}").collectFirst { case h: HBox => h }.get
      kern.height shouldBe plain.height +- eps
      kern.width should be > plain.width + 4.0
    }
    "in a paragraph adds width, not height" in {
      val plain = vlist("ab\n").map(_.height).sum
      vlist("a\\kern 5pt b\n").map(_.height).sum shouldBe plain +- eps
    }
  }
