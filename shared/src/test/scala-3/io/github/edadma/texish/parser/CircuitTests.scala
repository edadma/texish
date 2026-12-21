package io.github.edadma.texish.parser

import io.github.edadma.path.Path
import io.github.edadma.texish.{
  Anchor,
  Box,
  CharBox,
  Color,
  HBox,
  HeadlessTypesetter,
  PictureBox,
  PictureOp,
  TexishException,
  Typesetter,
  VBox,
}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The `circuit` package, checked through what it actually draws: every picture's display list is replayed through
  * its transforms, so a symbol drawn in a part's own rotated frame is asserted where it lands on the page, and a
  * label where it is placed and by which edge. Pins are read back as the named coordinates the package publishes.
  *
  * The package is read from the repository's own `packages/`, so this exercises the file that ships.
  */
class CircuitTests extends AnyFreeSpec with Matchers:

  private def repoRoot: Path =
    val here = Path(".").toAbsolutePath.normalize

    Iterator
      .iterate(here)(_.parent.orNull)
      .takeWhile(_ != null)
      .take(4)
      .find(p => (p / "packages" / "circuit.texish").exists)
      .getOrElse(fail(s"cannot find the packages directory from $here"))

  private class Capture extends HeadlessTypesetter:
    val pictures = ArrayBuffer[PictureBox]()
    override infix def add(box: Box): Typesetter =
      box match
        case pb: PictureBox => pictures += pb
        case _              =>
      super.add(box)

  /** One painted path, its points on the page, and the colours it was painted with. */
  private case class Stroke(points: Vector[(Double, Double)], fill: Option[Color], stroke: Option[Color])

  /** A label: its text, the anchor it was placed by, and the point on the page it was placed at. */
  private case class Label(text: String, anchor: Anchor, x: Double, y: Double)

  private case class Drawing(strokes: Vector[Stroke], labels: Vector[Label], t: Capture):
    def allPoints: Vector[(Double, Double)] = strokes.flatMap(_.points)
    def label(text: String): Label          = labels.find(_.text == text).getOrElse(fail(s"no label '$text' in $labels"))
    def pin(name: String): (Double, Double) =
      t.get(coordinateKey(name)) match
        case Some(Value.Point(x, y)) => (x, y)
        case other                   => fail(s"pin '$name' is not a published point: $other")

  // An affine map x' = a x + c y + e, y' = b x + d y + f.
  private case class M(a: Double, b: Double, c: Double, d: Double, e: Double, f: Double):
    def apply(x: Double, y: Double): (Double, Double) = (a * x + c * y + e, b * x + d * y + f)
    // this ∘ o: apply o first, as a picture's \translate / \rotate / \scale compose
    def andThen(o: M): M =
      M(
        a * o.a + c * o.b,
        b * o.a + d * o.b,
        a * o.c + c * o.d,
        b * o.c + d * o.d,
        a * o.e + c * o.f + e,
        b * o.e + d * o.f + f,
      )

  private val identity = M(1, 0, 0, 1, 0, 0)

  private def text(b: Box): String = b match
    case c: CharBox => c.text
    case h: HBox    => h.boxes.map(text).mkString
    case v: VBox    => v.boxes.map(text).mkString
    case _          => ""

  private def replay(ops: Vector[PictureOp], t: Capture): Drawing =
    val strokes = Vector.newBuilder[Stroke]
    val labels  = Vector.newBuilder[Label]
    var m       = identity
    var stack   = List.empty[M]
    var path    = Vector.empty[(Double, Double)]

    for op <- ops do
      op match
        case PictureOp.GSave            => stack = m :: stack
        case PictureOp.GRestore         => m = stack.head; stack = stack.tail
        case PictureOp.Translate(dx, dy) => m = m.andThen(M(1, 0, 0, 1, dx, dy))
        case PictureOp.Scale(sx, sy)     => m = m.andThen(M(sx, 0, 0, sy, 0, 0))
        case PictureOp.Rotate(r) =>
          m = m.andThen(M(math.cos(r), math.sin(r), -math.sin(r), math.cos(r), 0, 0))
        case PictureOp.NewPath                  => path = Vector.empty
        case PictureOp.MoveTo(x, y)             => path :+= m(x, y)
        case PictureOp.LineTo(x, y)             => path :+= m(x, y)
        case PictureOp.CurveTo(_, _, _, _, x, y) => path :+= m(x, y)
        case PictureOp.Arc(cx, cy, r, a0, a1, _) =>
          path :+= m(cx + r * math.cos(a0), cy + r * math.sin(a0))
          path :+= m(cx + r * math.cos(a1), cy + r * math.sin(a1))
        case PictureOp.Paint(fill, stroke) => strokes += Stroke(path, fill, stroke)
        case PictureOp.Place(box, anchor, x, y) =>
          val (px, py) = m(x, y)
          labels += Label(text(box), anchor, px, py)
        case _ =>

    Drawing(strokes.result(), labels.result(), t)

  /** Draw `body` in one picture with the circuit package loaded, and replay what it drew. */
  private def draw(body: String, preamble: String = "", pkg: String = "circuit"): Drawing =
    val original = Typesetter.home
    val t        = new Capture
    val handler  = new TypesetterHandler(t)
    val proc     = new Processor(handler)

    registerTypesettingPrimitives(proc, handler)

    try
      Typesetter.home = repoRoot.toPlatformString
      proc.process(s"\\use{$pkg}$preamble\\picture width:400 height:400 {$body}")
    finally Typesetter.home = original

    t.pictures should have size 1
    replay(t.pictures.head.displayList, t)

  private val eps = 1e-6

  private def near(p: (Double, Double), q: (Double, Double), tol: Double = 1e-6): Boolean =
    math.abs(p._1 - q._1) < tol && math.abs(p._2 - q._2) < tol

  // Distance from a point to the infinite line through a and b.
  private def offLine(p: (Double, Double), a: (Double, Double), b: (Double, Double)): Double =
    val (dx, dy) = (b._1 - a._1, b._2 - a._2)
    math.abs((p._1 - a._1) * dy - (p._2 - a._2) * dx) / math.hypot(dx, dy)

  "a two-terminal part is drawn between its two points" - {
    "the leads reach exactly to both points and the zigzag is centred between them" in {
      val d = draw("\\resistor{(0,0)}{(100,0)}{}")
      val pts = d.allPoints

      pts.exists(near(_, (0, 0))) shouldBe true
      pts.exists(near(_, (100, 0))) shouldBe true
      pts.map(_._1).min shouldBe 0.0 +- eps
      pts.map(_._1).max shouldBe 100.0 +- eps

      // the zigzag's peaks are at ±ckheight, and only between the ends of the 28-point body
      val peaks = pts.filter(p => math.abs(p._2) > 1)
      peaks.map(p => math.abs(p._2)).distinct.map(v => math.round(v * 1000) / 1000.0) shouldBe Vector(6.0)
      peaks.size shouldBe 6
      all(peaks.map(_._1)) should (be >= 36.0 and be <= 64.0)
    }

    "a vertical part turns with its line" in {
      val d = draw("\\resistor{(50,0)}{(50,100)}{}")

      all(d.allPoints.map(_._1)) should (be >= 44.0 - eps and be <= 56.0 + eps)
      d.allPoints.map(_._2).min shouldBe 0.0 +- eps
      d.allPoints.map(_._2).max shouldBe 100.0 +- eps
    }

    "a diagonal part stays within its symbol's half-height of the line" in {
      val (a, b) = ((10.0, 20.0), (90.0, 80.0))
      val d      = draw("\\resistor{(10,20)}{(90,80)}{}")

      all(d.allPoints.map(offLine(_, a, b))) should be <= 6.0 + eps
      d.allPoints.exists(near(_, a)) shouldBe true
      d.allPoints.exists(near(_, b)) shouldBe true
    }

    "points closer than the symbol's length shrink the symbol to fit, with no leads" in {
      val d = draw("\\resistor{(0,0)}{(10,0)}{}")

      all(d.allPoints.map(_._1)) should (be >= 0.0 - eps and be <= 10.0 + eps)
    }

    "two coincident points draw without failing" in {
      noException should be thrownBy draw("\\resistor{(5,5)}{(5,5)}{}")
    }

    "named coordinates and units work as end points" in {
      val d = draw("\\coordinate{A}{(1in, 0)} \\capacitor{(A)}{(2in, 0)}{}")

      d.allPoints.exists(near(_, (72, 0))) shouldBe true
      d.allPoints.exists(near(_, (144, 0))) shouldBe true
    }

    "every part with two terminals draws between its points" in {
      val parts = Seq(
        "resistor", "varresistor", "capacitor", "ecapacitor", "inductor", "fuse", "lamp", "switch", "battery",
        "vsource", "isource", "acsource", "ammeter", "voltmeter", "ohmmeter", "diode", "zener", "led", "photodiode",
      )
      for part <- parts; style <- Seq("ansi", "iec") do
        withClue(s"$part ($style): ") {
          val d = draw(s"\\$part{(20,50)}{(120,50)}{}", s"\\set ckstyle {$style}")
          d.allPoints.exists(near(_, (20, 50))) shouldBe true
          d.allPoints.exists(near(_, (120, 50))) shouldBe true
          // nothing is drawn beyond the two points along the line
          all(d.allPoints.map(_._1)) should (be >= 20.0 - eps and be <= 120.0 + eps)
        }
    }
  }

  "labels" - {
    "a label goes above a horizontal part, anchored by its bottom edge" in {
      val l = draw("\\resistor{(0,0)}{(100,0)}{R1}").label("R1")

      l.anchor shouldBe Anchor.South
      l.x shouldBe 50.0 +- eps
      l.y shouldBe 10.0 +- eps // half-height 6 + gap 4
    }

    "still above when the part runs right to left" in {
      val l = draw("\\resistor{(100,0)}{(0,0)}{R1}").label("R1")

      l.anchor shouldBe Anchor.South
      l.y shouldBe 10.0 +- eps
    }

    "a label goes to the right of a vertical part, whichever way it runs" in {
      val up   = draw("\\resistor{(0,0)}{(0,100)}{R}").label("R")
      val down = draw("\\resistor{(0,100)}{(0,0)}{R}").label("R")

      for l <- Seq(up, down) do
        l.anchor shouldBe Anchor.West
        l.x shouldBe 10.0 +- eps
        l.y shouldBe 50.0 +- eps
    }

    "an optional side moves it" in {
      val below = draw("\\resistor[below]{(0,0)}{(100,0)}{R}").label("R")
      below.anchor shouldBe Anchor.North
      below.y shouldBe -10.0 +- eps

      val left = draw("\\resistor[left]{(0,0)}{(0,100)}{R}").label("R")
      left.anchor shouldBe Anchor.East
      left.x shouldBe -10.0 +- eps
    }

    "an empty label places nothing" in {
      draw("\\resistor{(0,0)}{(100,0)}{}").labels shouldBe empty
    }

    "a label clears the symbol it belongs to" in {
      // a source's circle has radius 10, so its label sits 14 out
      draw("\\vsource{(0,0)}{(100,0)}{V}").label("V").y shouldBe 14.0 +- eps
    }

    "an LED's automatic label goes on the side away from its rays" in {
      val d     = draw("\\led{(0,0)}{(100,0)}{D}")
      val rays  = d.allPoints.filter(_._2 > 7)
      rays should not be empty // the rays rise on the part's left, which is up for a left-to-right part
      d.label("D").anchor shouldBe Anchor.North
    }
  }

  "polarity follows the direction of current, from the first point to the second" - {
    // the filled triangle: its apex is the point that is not on the base
    def apex(d: Drawing): (Double, Double) =
      val tri = d.strokes.find(s => s.fill.isDefined && s.points.size >= 3).getOrElse(fail("no filled triangle"))
      tri.points.find(p => math.abs(p._2) < eps).getOrElse(fail(s"no apex in ${tri.points}"))

    "a diode's triangle points at the second point" in {
      apex(draw("\\diode{(0,0)}{(100,0)}{}"))._1 shouldBe 55.0 +- eps
      apex(draw("\\diode{(100,0)}{(0,0)}{}"))._1 shouldBe 45.0 +- eps
    }

    "a battery's long plate is next to the second point" in {
      val d      = draw("\\battery{(0,0)}{(100,0)}{}")
      val plates = d.strokes.map(_.points).filter(ps => ps.size == 2 && math.abs(ps(0)._1 - ps(1)._1) < eps)
      // the span is 12, so the plates stand at 44, 48, 52 and 56, short and long alternately
      def height(x: Double) =
        plates.find(ps => math.abs(ps(0)._1 - x) < eps).map(ps => math.abs(ps(0)._2 - ps(1)._2)).getOrElse(fail(s"no plate at $x"))
      height(56) shouldBe 18.0 +- eps
      height(44) shouldBe 9.0 +- eps

      val reversed = draw("\\battery{(100,0)}{(0,0)}{}")
      val rplates  = reversed.strokes.map(_.points).filter(ps => ps.size == 2 && math.abs(ps(0)._1 - ps(1)._1) < eps)
      val near44 = rplates.find(ps => math.abs(ps(0)._1 - 44) < eps).getOrElse(fail("no plate at 44"))
      math.abs(near44(0)._2 - near44(1)._2) shouldBe 18.0 +- eps
    }
  }

  "symbol standards" - {
    "ANSI draws a zigzag resistor, IEC a rectangle" in {
      val ansi = draw("\\resistor{(0,0)}{(100,0)}{}")
      val iec  = draw("\\resistor{(0,0)}{(100,0)}{}", "\\set ckstyle {iec}")

      ansi.allPoints.exists(p => math.abs(math.abs(p._2) - 6) < eps) shouldBe true
      iec.allPoints.exists(p => math.abs(math.abs(p._2) - 6) < eps) shouldBe false
      iec.allPoints.exists(p => math.abs(math.abs(p._2) - 3.6) < eps) shouldBe true
    }

    "a grouped \\set confines the style to its group" in {
      val d = draw("{\\set ckstyle {iec}} \\resistor{(0,0)}{(100,0)}{}")
      d.allPoints.exists(p => math.abs(math.abs(p._2) - 6) < eps) shouldBe true
    }
  }

  "ink" - {
    "symbols and wires are drawn in the document's pen" in {
      val d = draw("\\resistor{(0,0)}{(100,0)}{}\\wire{(0,10)}{(100,10)}", "\\color{#aa0000}")
      all(d.strokes.flatMap(_.stroke)) shouldBe Color("#aa0000")
    }

    "ckcolor overrides the pen" in {
      val d = draw("\\resistor{(0,0)}{(100,0)}{}", "\\set ckcolor {#0000aa}")
      all(d.strokes.flatMap(_.stroke)) shouldBe Color("#0000aa")
    }

    "a junction is a filled dot in the ink" in {
      val d = draw("\\junction{(10,10)}")
      d.strokes.exists(s => s.fill.contains(Color("#000000")) && s.stroke.isEmpty) shouldBe true
    }
  }

  "wires" - {
    "\\wirehv turns level with its first point" in {
      draw("\\wirehv{(0,0)}{(50,30)}").strokes.head.points shouldBe Vector((0.0, 0.0), (50.0, 0.0), (50.0, 30.0))
    }

    "\\wirevh turns level with its second point" in {
      draw("\\wirevh{(0,0)}{(50,30)}").strokes.head.points shouldBe Vector((0.0, 0.0), (0.0, 30.0), (50.0, 30.0))
    }

    "\\wires runs through every point as one path" in {
      draw("\\wires{(0,0) (10,0) (10,10) (20,10)}").strokes.head.points shouldBe
        Vector((0.0, 0.0), (10.0, 0.0), (10.0, 10.0), (20.0, 10.0))
    }
  }

  "pins" - {
    "an npn publishes base, collector and emitter, collector on top" in {
      val d = draw("\\npn{Q1}{(100,100)}{}")
      d.pin("Q1.B") shouldBe (80.0, 100.0)
      d.pin("Q1.C") shouldBe (106.0, 120.0)
      d.pin("Q1.E") shouldBe (106.0, 80.0)
    }

    "a pnp has its emitter on top" in {
      val d = draw("\\pnp{Q2}{(100,100)}{}")
      d.pin("Q2.E") shouldBe (106.0, 120.0)
      d.pin("Q2.C") shouldBe (106.0, 80.0)
    }

    "mirroring puts the base on the right, and the drawing with it" in {
      val d = draw("\\npn[mirror]{Q1}{(100,100)}{}")
      d.pin("Q1.B") shouldBe (120.0, 100.0)
      d.pin("Q1.C") shouldBe (94.0, 120.0)
      d.allPoints.exists(near(_, (120, 100))) shouldBe true
      d.allPoints.exists(near(_, (80, 100))) shouldBe false
    }

    "the MOSFETs publish gate, drain and source" in {
      val n = draw("\\nmos{M1}{(100,100)}{}")
      n.pin("M1.G") shouldBe (80.0, 100.0)
      n.pin("M1.D") shouldBe (106.0, 120.0)
      n.pin("M1.S") shouldBe (106.0, 80.0)

      val p = draw("\\pmos{M2}{(100,100)}{}")
      p.pin("M2.S") shouldBe (106.0, 120.0)
      p.pin("M2.D") shouldBe (106.0, 80.0)
    }

    "an op-amp's inverting input is on top unless asked otherwise" in {
      val d = draw("\\opamp{U1}{(100,100)}{}")
      d.pin("U1.minus") shouldBe (70.0, 110.0)
      d.pin("U1.plus") shouldBe (70.0, 90.0)
      d.pin("U1.out") shouldBe (130.0, 100.0)
      d.pin("U1.up") shouldBe (100.0, 112.0)
      d.pin("U1.down") shouldBe (100.0, 88.0)

      val f = draw("\\opamp[plus]{U1}{(100,100)}{}")
      f.pin("U1.plus") shouldBe (70.0, 110.0)
      f.pin("U1.minus") shouldBe (70.0, 90.0)
    }

    "an IC publishes every pin, each side centred on the box" in {
      val d     = draw("\\ic{U1}{(200,200)}{IC}{A B C}{X Y}")
      val (ax, ay) = d.pin("U1.A")
      val (_, by)  = d.pin("U1.B")
      val (_, cy)  = d.pin("U1.C")
      val (xx, xy) = d.pin("U1.X")
      val (_, yy)  = d.pin("U1.Y")

      Seq(ay, by, cy) shouldBe Seq(214.0, 200.0, 186.0)
      Seq(xy, yy) shouldBe Seq(207.0, 193.0)
      (200 - ax) shouldBe (xx - 200) +- eps // the box is symmetric about its position
      // the pins end ckpinlength beyond the box's sides
      d.allPoints.exists(near(_, (ax + 10, 214))) shouldBe true
    }

    "an IC's pin names may carry digits" in {
      val d = draw("\\ic{U2}{(200,200)}{}{A0 A1}{Q0}")
      d.pin("U2.A1")._2 shouldBe 193.0 +- eps
      d.pin("U2.Q0")._2 shouldBe 200.0 +- eps
    }

    "a wire reaches a pin published by an earlier part" in {
      val d = draw("\\npn{Q1}{(100,100)}{} \\wire{(Q1.B)}{(20,100)}")
      d.strokes.last.points shouldBe Vector((80.0, 100.0), (20.0, 100.0))
    }

    "a pin that does not exist is a positioned error" in {
      val e = the[TexishException] thrownBy draw("\\npn{Q1}{(100,100)}{} \\wire{(Q1.X)}{(20,100)}")
      e.getMessage should include("unknown coordinate 'Q1.X'")
      e.getMessage should not include "internal error"
    }
  }

  "the logic package" - {
    def gate(body: String, preamble: String = "") = draw(body, preamble, pkg = "logic")

    "a two-input gate publishes its inputs top down and its output" in {
      val d = gate("\\andgate{G}{(100,100)}")
      d.pin("G.in1") shouldBe (77.0, 105.0)
      d.pin("G.in2") shouldBe (77.0, 95.0)
      d.pin("G.out") shouldBe (123.0, 100.0)
    }

    "more inputs keep their pitch and stay centred on the gate" in {
      val d  = gate("\\orgate[4]{G}{(100,100)}")
      val ys = (1 to 4).map(i => d.pin(s"G.in$i")._2)
      ys shouldBe Seq(115.0, 105.0, 95.0, 85.0)
    }

    "a negated gate's output is beyond its bubble" in {
      val plain   = gate("\\andgate{G}{(100,100)}").pin("G.out")
      val negated = gate("\\nandgate{G}{(100,100)}").pin("G.out")
      negated._1 shouldBe (plain._1 + 5.0) +- eps
    }

    "a one-input gate calls its input both in and in1" in {
      val d = gate("\\notgate{N}{(100,100)}")
      d.pin("N.in") shouldBe d.pin("N.in1")
      d.pin("N.in")._2 shouldBe 100.0
    }

    "every input lead runs from its pin to the body" in {
      for g <- Seq("andgate", "nandgate", "orgate", "norgate", "xorgate", "xnorgate"); style <- Seq("ansi", "iec") do
        withClue(s"$g ($style): ") {
          val d = gate(s"\\$g[3]{G}{(100,100)}", s"\\set ckstyle {$style}")
          for i <- 1 to 3 do
            val (px, py) = d.pin(s"G.in$i")
            val lead     = d.strokes.find(s => s.points.size == 2 && near(s.points.head, (px, py)))
            lead shouldBe defined
            val (ex, ey) = lead.get.points(1)
            ey shouldBe py +- eps
            ex should be > px
            ex should be >= 85.0 - 4 - eps // at or beyond the back (XOR's second curve is 4 behind it)
            ex should be < 100.0           // and never into the front half of the body
        }
    }

    "an OR gate's leads meet its curved back, longer in the middle than at the edges" in {
      val d    = gate("\\orgate[3]{G}{(100,100)}")
      val ends = (1 to 3).map { i =>
        val (px, py) = d.pin(s"G.in$i")
        d.strokes.find(s => s.points.size == 2 && near(s.points.head, (px, py))).get.points(1)._1
      }
      ends(1) should be > ends(0)
      ends(0) shouldBe ends(2) +- 1e-6
    }

    "an XOR gate's leads stop at its second back curve, four points behind the OR's" in {
      def middle(g: String) =
        val d        = gate(s"\\$g[3]{G}{(100,100)}")
        val (px, py) = d.pin("G.in2")
        d.strokes.find(s => s.points.size == 2 && near(s.points.head, (px, py))).get.points(1)._1
      middle("xorgate") shouldBe (middle("orgate") - 4) +- eps
    }

    "IEC gates carry their qualifying symbol" in {
      val syms = Seq("andgate" -> "&", "xorgate" -> "=1", "buffergate" -> "1")
      for (g, sym) <- syms do
        gate(s"\\$g{G}{(100,100)}", "\\set ckstyle {iec}").labels.map(_.text) should contain(sym)
    }

    "gates and circuit parts share one picture" in {
      val d = gate("\\notgate{N}{(100,100)} \\resistor{(N.out)}{(200,100)}{}")
      d.allPoints.exists(near(_, (200, 100))) shouldBe true
    }
  }

  "the demonstration scripts render" in {
    for name <- Seq("circuit-demo", "logic-demo") do
      withClue(name) {
        val src = new String(java.nio.file.Files.readAllBytes(java.nio.file.Paths.get((repoRoot / "scripts" / s"$name.script").toPlatformString)), "UTF-8")
        val original = Typesetter.home
        val t        = new Capture
        val handler  = new TypesetterHandler(t)
        val proc     = new Processor(handler)

        registerTypesettingPrimitives(proc, handler)

        try
          Typesetter.home = repoRoot.toPlatformString
          Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(src))
          t.end()
        finally Typesetter.home = original

        t.pictures.size should be >= 5
      }
  }
