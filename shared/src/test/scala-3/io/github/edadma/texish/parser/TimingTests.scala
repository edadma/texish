package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{
  Box,
  CharBox,
  Color,
  HBox,
  HeadlessTypesetter,
  OverlineBox,
  PictureBox,
  PictureOp,
  TexishException,
  Typesetter,
  VBox,
}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** The `timing` package (packages/timing.texish) drawn through the full parser onto the picture layer.
  *
  * Every diagram here fixes the label column (`timinglabelw` 20, so the time axis starts at x = 20 + 2 × 6 = 32) and
  * keeps the defaults otherwise: a period of 32 points, a row 12 high with a 14-point gap under it, a 3-point slope
  * (so an edge runs 1.5 either side of its time), and a 4-point top margin. A diagram of N rows is then 4 + 26N high,
  * and row r has its high level at H − 4 − 26r, its low level 12 below that and its middle 6 below. With one row:
  * high 26, middle 20, low 14.
  */
class TimingTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val pictures = ArrayBuffer[PictureBox]()
    override infix def add(box: Box): Typesetter =
      box match
        case pb: PictureBox => pictures += pb
        case _              =>
      super.add(box)

  /** A stroke or fill: the points of the path it painted, and its fill and stroke colours. */
  private case class Shape(points: Vector[(Double, Double)], fill: Option[Color], stroke: Option[Color])
  private case class Label(text: String, x: Double, y: Double, box: Box)
  private case class Drawing(pic: PictureBox, ops: Vector[PictureOp], shapes: Vector[Shape], labels: Vector[Label]):
    /** The stroked segments: each straight two-point path, as (x0, y0, x1, y1). */
    def lines: Vector[(Double, Double, Double, Double)] =
      shapes.collect { case Shape(Vector((a, b), (c, d)), _, Some(_)) => (a, b, c, d) }
    def texts: Vector[String] = labels.map(_.text)

  private def text(b: Box): String = b match
    case c: CharBox     => c.text
    case o: OverlineBox => "‾" + text(o.inner)
    case h: HBox        => h.boxes.map(x => if x.isSpace then " " else text(x)).mkString // a value's spaces are glue
    case v: VBox        => v.boxes.map(text).mkString
    case _              => ""

  private def r(v: Double): Double = math.round(v * 1000) / 1000.0

  private def process(src: String): Capture =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)
    t

  private def draw(body: String, preamble: String = ""): Drawing =
    val t = process(s"\\use{timing}\\set timinglabelw {20}$preamble\\timing{$body}")
    t.pictures should have size 1
    val pic    = t.pictures.head
    val ops    = pic.displayList
    val shapes = Vector.newBuilder[Shape]
    val labels = Vector.newBuilder[Label]
    var path   = Vector.empty[(Double, Double)]
    for op <- ops do
      op match
        case PictureOp.NewPath             => path = Vector.empty
        case PictureOp.MoveTo(x, y)        => path :+= (r(x), r(y))
        case PictureOp.LineTo(x, y)        => path :+= (r(x), r(y))
        case PictureOp.Paint(fill, stroke) => shapes += Shape(path, fill, stroke)
        case PictureOp.Place(box, _, x, y) => labels += Label(text(box), r(x), r(y), box)
        case _                             =>
    Drawing(pic, ops, shapes.result(), labels.result())

  private def error(body: String, preamble: String = ""): String =
    intercept[TexishException](draw(body, preamble)).getMessage

  "levels and edges" - {
    "a high then a low step is two lines joined by an edge slanted across the slope" in {
      val d = draw("\\signal{S}{hl}")
      d.lines should contain((32.0, 26.0, 62.5, 26.0))
      d.lines should contain((62.5, 26.0, 65.5, 14.0))
      d.lines should contain((65.5, 14.0, 96.0, 14.0))
    }

    "1 and 0 are h and l" in {
      draw("\\signal{S}{10}").lines shouldBe draw("\\signal{S}{hl}").lines
    }

    "a dot carries the level on for another step" in {
      val d = draw("\\signal{S}{h.l}")
      d.lines should contain((32.0, 26.0, 94.5, 26.0))
      d.lines should contain((94.5, 26.0, 97.5, 14.0))
    }

    "two steps of one level merge into one line with no edge" in {
      val d = draw("\\signal{S}{hh}")
      d.lines shouldBe Vector((32.0, 26.0, 96.0, 26.0))
    }

    "spaces in a wave are ignored" in {
      draw("\\signal{S}{h l . h}").lines shouldBe draw("\\signal{S}{hl.h}").lines
    }

    "z is a line at mid level, and a level edge runs to and from it" in {
      val d = draw("\\signal{S}{zh}")
      d.lines should contain((32.0, 20.0, 62.5, 20.0))
      d.lines should contain((62.5, 20.0, 65.5, 26.0))
    }

    "the picture is as wide as the label column, the wave and the right pad" in {
      // 32 + 3 periods × 32 + 6
      draw("\\signal{S}{hlh}").pic.width shouldBe 134.0 +- 0.001
    }

    "the picture is as tall as its rows" in {
      draw("\\signal{A}{h}\\signal{B}{l}\\signal{C}{z}").pic.height shouldBe 82.0 +- 0.001
    }

    "rows stack downward, each 26 below the one before" in {
      val d = draw("\\signal{A}{h}\\signal{B}{h}")
      // two rows: H = 56; row 0 high at 52, row 1 high at 26
      d.lines should contain((32.0, 52.0, 64.0, 52.0))
      d.lines should contain((32.0, 26.0, 64.0, 26.0))
    }
  }

  "clocks" - {
    "p is one cycle, rising first: high for half the step, then low" in {
      val d = draw("\\signal{C}{p}")
      d.lines should contain((32.0, 26.0, 46.5, 26.0))
      d.lines should contain((46.5, 26.0, 49.5, 14.0))
      d.lines should contain((49.5, 14.0, 64.0, 14.0))
    }

    "n is one cycle, falling first" in {
      val d = draw("\\signal{C}{n}")
      d.lines should contain((32.0, 14.0, 46.5, 14.0))
      d.lines should contain((46.5, 14.0, 49.5, 26.0))
    }

    "a dot after a clock letter is another cycle, with the rising edge between them" in {
      val d = draw("\\signal{C}{p.}")
      d.lines should contain((62.5, 14.0, 65.5, 26.0))
      d.pic.width shouldBe 102.0 +- 0.001
    }

    "the clock shorthand draws whole periods even at half-period resolution" in {
      val shorthand = draw("\\clock{CLK}{2}", "\\set timingstep {0.5}")
      shorthand.lines shouldBe draw("\\signal{CLK}{pp}").lines
      shorthand.pic.width shouldBe 102.0 +- 0.001
    }
  }

  "half-period resolution" - {
    "with a step of 0.5 each letter is half a period, so an edge can fall mid-cycle" in {
      val d = draw("\\signal{S}{hl}", "\\set timingstep {0.5}")
      d.lines should contain((32.0, 26.0, 46.5, 26.0))
      d.lines should contain((46.5, 26.0, 49.5, 14.0))
      d.pic.width shouldBe 70.0 +- 0.001
    }
  }

  "buses" - {
    "a value is a hexagon with its text centred in it" in {
      val d    = draw("\\bus{D}{=}{DATA}")
      val hexes = d.shapes.filter(s => s.stroke.isDefined && s.points.length > 2)
      hexes.map(_.points) should contain(Vector((32.0, 26.0), (64.0, 26.0), (64.0, 14.0), (32.0, 14.0)))
      d.labels.find(_.text == "DATA").map(l => (l.x, l.y)) shouldBe Some((48.0, 20.0))
    }

    "two values in a row meet at the X of their crossover" in {
      val d     = draw("\\bus{D}{==}{A B}")
      val hexes = d.shapes.filter(s => s.stroke.isDefined && s.points.length > 2).map(_.points)
      // the first's right point and the second's left point are both the middle of the boundary
      hexes should contain(Vector((32.0, 26.0), (62.5, 26.0), (64.0, 20.0), (62.5, 14.0), (32.0, 14.0)))
      hexes should contain(Vector((64.0, 20.0), (65.5, 26.0), (96.0, 26.0), (96.0, 14.0), (65.5, 14.0)))
      d.texts should contain allOf ("A", "B")
    }

    "a dot lengthens a value rather than starting the next" in {
      val d = draw("\\bus{D}{=.=}{A B}")
      d.labels.find(_.text == "A").map(_.x) shouldBe Some(64.0)
      d.labels.find(_.text == "B").map(_.x) shouldBe Some(112.0)
    }

    "a value with spaces is one value when braced" in {
      draw("\\bus{D}{z=z}{{DATA IN}}").texts should contain("DATA IN")
      draw("\\bus{D}{==}{{VALID ADDR} {DATA IN}}").texts should contain allOf ("VALID ADDR", "DATA IN")
    }

    "a value letter with no value left draws an empty hexagon" in {
      val d = draw("\\bus{D}{==}{A}")
      d.texts should contain("A")
      d.shapes.count(s => s.stroke.isDefined && s.points.length > 2) shouldBe 2
    }

    "a level slants to the point of the value after it, and back from the point of one before it" in {
      val d = draw("\\bus{D}{h=l}{V}")
      d.lines should contain((62.5, 26.0, 64.0, 20.0))
      d.lines should contain((96.0, 20.0, 97.5, 14.0))
    }

    "a digit tints its value from the palette, = takes the bus fill" in {
      val tinted = draw("\\bus{D}{2}{V}")
      tinted.shapes.flatMap(_.fill) should contain(Color("lemonchiffon"))
      val plain = draw("\\bus{D}{=}{V}")
      plain.shapes.flatMap(_.fill) should contain(Color("white"))
      plain.shapes.flatMap(_.fill) should not contain Color("lemonchiffon")
    }

    "the value text is clipped to its hexagon" in {
      val d = draw("\\bus{D}{=}{V}")
      d.ops should contain(PictureOp.Clip)
    }
  }

  "don't care" - {
    "x is hatched by default: diagonal lines clipped to the band" in {
      val d       = draw("\\signal{S}{x}")
      d.ops should contain(PictureOp.Clip)
      // a hatch line rises the full 12 of the row over 12 across
      d.lines.exists { case (x0, y0, x1, y1) => y0 == 14.0 && y1 == 26.0 && x1 - x0 == 12.0 } shouldBe true
    }

    "with timingxstyle shade it is filled instead, with no hatch" in {
      val d = draw("\\signal{S}{x}", "\\set timingxstyle {shade}")
      d.shapes.flatMap(_.fill) should contain(Color("gainsboro"))
      d.lines.exists { case (x0, y0, x1, y1) => y0 == 14.0 && y1 == 26.0 } shouldBe false
    }

    "x then a value meet at a crossover like two values" in {
      val d     = draw("\\bus{A}{x=}{ADDR}")
      val hexes = d.shapes.filter(s => s.stroke.isDefined && s.points.length > 2).map(_.points)
      hexes should contain(Vector((64.0, 20.0), (65.5, 26.0), (96.0, 26.0), (96.0, 14.0), (65.5, 14.0)))
    }
  }

  "breaks" - {
    "| carries the state on and draws a white break across the row" in {
      val d = draw("\\signal{S}{h|h}")
      d.lines should contain((32.0, 26.0, 128.0, 26.0))
      // the break is centred in its step, at t = 1.5
      d.shapes.exists(s => s.fill.contains(Color("white")) && s.points.contains((80.0, 28.0))) shouldBe true
      d.lines should contain((77.0, 12.0, 80.0, 28.0))
    }
  }

  "labels" - {
    "a signal's label is set at the left, on its row's middle" in {
      val d = draw("\\signal{CLK}{h}")
      d.labels.find(_.text == "CLK").map(l => (l.x, l.y)) shouldBe Some((6.0, 20.0))
    }

    "a label beginning with a slash is active low: drawn with a bar, referred to without the slash" in {
      val d = draw("\\signal{/AS}{hl}\\timearrow{AS 1}{AS 1.5}{t}")
      val l = d.labels.find(_.text == "‾AS")
      l shouldBe defined
      d.texts should not contain "/AS"
    }

    "a label that is more than text takes a key to be referred to by" in {
      val d = draw("\\signal[RW]{R/\\overline{W}}{hl}\\timearrow{RW 0}{RW 1}{x}")
      d.texts should contain("R/‾W")
    }

    "the label column grows to the widest label when it is not fixed" in {
      val narrow = process("\\use{timing}\\timing{\\signal{A}{h}}").pictures.head.width
      val wide   = process("\\use{timing}\\timing{\\signal{ADDRESS}{h}}").pictures.head.width
      wide should be > narrow
    }

    "an empty wave draws its label and nothing else" in {
      val d = draw("\\signal{EMPTY}{}")
      d.texts shouldBe Vector("EMPTY")
      d.lines shouldBe empty
      d.pic.width shouldBe 38.0 +- 0.001
    }

    "the label face is a declaration the document can change" in {
      val t  = process("\\use{timing}\\def timinglabelfont {\\bfseries}\\set timinglabelw {20}\\timing{\\signal{S}{h}}")
      val pl = t.pictures.head.displayList.collectFirst { case PictureOp.Place(b, _, _, _) => b }.get
      def chars(b: Box): Vector[CharBox] = b match
        case c: CharBox => Vector(c)
        case h: HBox    => h.boxes.toVector.flatMap(chars)
        case _          => Vector.empty
      chars(pl).head.font.style should contain("bold")
    }
  }

  "guides and states" - {
    "guides are dashed vertical lines through every row at their times" in {
      val d = draw("\\guides{1 2}\\signal{A}{hhh}\\signal{B}{lll}")
      d.ops.exists { case PictureOp.SetDash(p, _) => p.nonEmpty; case _ => false } shouldBe true
      // two rows: H = 56, top of the guides 56 - 4 + 2 = 54, bottom 2 below the last row's low level (14)
      d.lines should contain((64.0, 54.0, 64.0, 12.0))
      d.lines should contain((96.0, 54.0, 96.0, 12.0))
    }

    "guides are drawn before, so under, the waveforms" in {
      val d     = draw("\\signal{A}{hh}\\guides{1}")
      val guide = d.shapes.indexWhere(_.points == Vector((64.0, 28.0), (64.0, 12.0)))
      val wave  = d.shapes.indexWhere(_.points == Vector((32.0, 26.0), (96.0, 26.0)))
      guide should be >= 0
      guide should be < wave
    }

    "a guide past the last wave widens the diagram to reach it" in {
      draw("\\signal{A}{h}\\guides{3}").pic.width shouldBe 134.0 +- 0.001
    }

    "states are named along the top, each centred on its period" in {
      val d = draw("\\states{T1 T2}\\signal{A}{hh}")
      // states add a 12-point band: H = 4 + 12 + 26 = 42, the names at 42 - 2 - 6 = 34
      d.pic.height shouldBe 42.0 +- 0.001
      d.labels.filter(_.text.startsWith("T")).map(l => (l.text, l.x, l.y)) shouldBe
        Vector(("T1", 48.0, 34.0), ("T2", 80.0, 34.0))
    }

    "states take a start and a width, for half-period states" in {
      val d = draw("\\states[0.5][0.5]{S1 S2}\\signal{A}{hh}")
      d.labels.filter(_.text.startsWith("S")).map(_.x) shouldBe Vector(56.0, 72.0)
    }
  }

  "timing arrows" - {
    "an arrow between edges on two signals runs in the gap below the lower one" in {
      val d = draw("\\signal{A}{hl}\\signal{B}{hhl}\\timearrow{A 1}{B 2}{x}")
      // two rows: H = 56; row 1 low at 14, so the arrow is at 14 - 7 = 7; the shaft is shortened at its heads
      d.lines.exists { case (x0, y0, x1, y1) => y0 == 7.0 && y1 == 7.0 && x0 > 64 && x1 < 96 } shouldBe true
      // dotted lines carry each edge from its row's middle down to the arrow
      d.lines should contain((64.0, 46.0, 64.0, 7.0))
      d.lines should contain((96.0, 20.0, 96.0, 7.0))
    }

    "an arrow may name the row it runs under and be shifted up" in {
      val d = draw("\\signal{A}{hl}\\signal{B}{hhl}\\timearrow[A][3]{A 1}{B 2}{x}")
      // under row 0 (low at 40): 40 - 7 + 3 = 36
      d.lines should contain((64.0, 46.0, 64.0, 36.0))
    }

    "an arrow may come before the signals it refers to" in {
      val d = draw("\\timearrow{A 1}{B 2}{lbl}\\signal{A}{hl}\\signal{B}{hhl}")
      d.texts should contain("lbl")
    }

    "the label sits on a long arrow, and right of a short one" in {
      val long = draw("\\signal{A}{hhhh}\\timearrow{A 0}{A 3}{L}")
      long.labels.find(_.text == "L").map(_.x) shouldBe Some(80.0)
      val short = draw("\\signal{A}{hl}\\timearrow{A 1}{A 1.25}{tooLongToFit}")
      short.labels.find(_.text == "tooLongToFit").map(_.x).get should be > 72.0
    }

    "an end on an unknown signal is an error naming it" in {
      error("\\signal{A}{hl}\\timearrow{A 1}{NOPE 2}{x}") should include("no signal 'NOPE'")
    }

    "an end that is not KEY time is an error" in {
      error("\\signal{A}{hl}\\timearrow{A}{A 2}{x}") should include("'KEY time'")
    }
  }

  "parameters" - {
    "a parameter's value comes from its one definition, in a diagram and in the text" in {
      val d = draw("\\signal{A}{hhhh}\\timearrow{A 0}{A 3}{\\tval{AS}}", "\\timingparam{AS}{35}")
      d.texts.exists(_.contains("35")) shouldBe true
      d.texts.exists(_.contains("ns")) shouldBe true
    }

    "changing the definition changes the label" in {
      val d = draw("\\signal{A}{hhhh}\\timearrow{A 0}{A 3}{\\tval{AS}}", "\\timingparam{AS}{40}\\set timingunit {us}")
      d.texts.exists(t => t.contains("40") && t.contains("us")) shouldBe true
    }

    "tname sets the parameter's name, tparam the name and the value" in {
      val d = draw("\\signal{A}{hhhh}\\timearrow{A 0}{A 3}{\\tparam{DS}}", "\\timingparam{DS}{25}")
      d.texts.exists(t => t.startsWith("t") && t.contains("=") && t.contains("25")) shouldBe true
    }

    "an undefined parameter is an error naming it" in {
      error("\\signal{A}{hhhh}\\timearrow{A 0}{A 3}{\\tval{XYZ}}") should include("no parameter 'XYZ'")
    }
  }

  "errors" - {
    "an unknown wave letter is an error naming the letter and the signal" in {
      val msg = error("\\signal{AS}{hqh}")
      msg should include("unknown wave letter 'q'")
      msg should include("'AS'")
    }

    "a wave cannot start with a dot or a break" in {
      error("\\signal{S}{.h}") should include("starts with '.'")
      error("\\signal{S}{|h}") should include("starts with '.'")
    }

    "two signals with one name are an error" in {
      error("\\signal{A}{h}\\signal{A}{l}") should include("two signals are named 'A'")
    }

    "a key tells two signals with one label apart" in {
      draw("\\signal[A1]{A}{h}\\signal[A2]{A}{l}").texts.count(_ == "A") shouldBe 2
    }
  }

  "a diagram is self-contained" in {
    // the second diagram has one row: nothing of the first one's rows, guides or states is left over
    val t = process(
      "\\use{timing}\\set timinglabelw {20}" +
        "\\timing{\\states{T1}\\guides{1}\\signal{A}{h}\\signal{B}{h}}" +
        "\\timing{\\signal{A}{h}}",
    )
    t.pictures should have size 2
    t.pictures(1).height shouldBe 30.0 +- 0.001
    t.pictures(1).displayList.exists { case PictureOp.SetDash(p, _) => p.nonEmpty; case _ => false } shouldBe false
  }
