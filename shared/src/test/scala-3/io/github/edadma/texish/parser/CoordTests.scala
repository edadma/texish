package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Box, PictureBox, PictureOp, HeadlessTypesetter, TexishException, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** The parenthesised coordinate sublanguage: Cartesian `(x,y)`, polar `(a:r)`, and named `(name)` coordinates,
  * both as a pure parser and driven through `\picture` primitives — interoperating with the old bare-scalar form.
  * Also the point value type (`\point` / `\coordinate` make a `Value.Point`) and the relative markers `++` / `+`.
  */
class CoordTests extends AnyFreeSpec with Matchers:

  private def approx(a: Double, b: Double): Boolean = math.abs(a - b) < 1e-6

  "a point value renders as (x, y)" in {
    Value.display(Value.Point(2.0, 3.0)) shouldBe "(2, 3)"
    Value.display(Value.Point(1.5, -4.0)) shouldBe "(1.5, -4)"
  }

  "the Coord parser" - {
    val noVars  = (_: String) => Option.empty[Double]
    val noUnits = (_: String) => Option.empty[Double]
    val noNamed = (_: String) => Option.empty[(Double, Double)]

    "Cartesian components are full expressions with units" in {
      Coord.parse("(2in, 3in)", noVars, noUnits, noNamed) shouldBe (144.0, 216.0)
      val (x, y) = Coord.parse("(1+1, 2*3)", noVars, noUnits, noNamed)
      x shouldBe 2.0; y shouldBe 6.0
    }

    "polar (angle:radius) converts degrees and radius to a point" in {
      val (x0, y0) = Coord.parse("(0:10)", noVars, noUnits, noNamed)
      assert(approx(x0, 10.0) && approx(y0, 0.0))
      val (x9, y9) = Coord.parse("(90:10)", noVars, noUnits, noNamed)
      assert(approx(x9, 0.0) && approx(y9, 10.0))
      val (x6, y6) = Coord.parse("(60:1in)", noVars, noUnits, noNamed)
      assert(approx(x6, 36.0) && approx(y6, 72 * math.sin(math.toRadians(60))))
    }

    "a named coordinate is looked up" in {
      val named = Map("A" -> (5.0, 7.0))
      Coord.parse("(A)", noVars, noUnits, named.get) shouldBe (5.0, 7.0)
    }

    "components may reference variables" in {
      val vars = Map("R" -> 36.0)
      val (x, y) = Coord.parse("(R*cosd(0), 0)", vars.get, noUnits, noNamed)
      assert(approx(x, 36.0) && approx(y, 0.0))
    }

    "a comma inside a function call is not the coordinate separator" in {
      val (x, y) = Coord.parse("(atan2d(1,1), 2)", (_: String) => None, noUnits, noNamed)
      assert(approx(x, 45.0) && approx(y, 2.0))
    }

    "malformed coordinates and unknown names are reported" in {
      a[Coord.CoordException] should be thrownBy Coord.parse("2,3", noVars, noUnits, noNamed) // no parens
      a[Coord.CoordException] should be thrownBy Coord.parse("(Z)", noVars, noUnits, noNamed) // unknown name
    }
  }

  "through \\picture primitives" - {
    def run(src: String): Vector[PictureOp] =
      val t       = new Capture
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      proc.process(src)
      t.pictures should have size 1
      t.pictures.head.displayList

    "paren and polar coordinates drive a shape, interoperating with bare scalars" in {
      val ops = run("\\picture width:1in height:1in { \\stroke{black} \\line{(0,0) (90:10)} }")
      ops should contain(PictureOp.MoveTo(0, 0))
      val Some(PictureOp.LineTo(x, y)) = ops.collectFirst { case l: PictureOp.LineTo => l }: @unchecked
      assert(approx(x, 0.0) && approx(y, 10.0)) // 90 degrees, radius 10
    }

    "named coordinates: \\coordinate stores a point that (name) reads back" in {
      val ops = run(
        "\\picture width:1in height:1in { \\coordinate{A}{(0,0)} \\coordinate{B}{(60:36)} \\stroke{black} \\line{(A) (B)} }",
      )
      ops should contain(PictureOp.MoveTo(0, 0))
      val Some(PictureOp.LineTo(x, y)) = ops.collectFirst { case l: PictureOp.LineTo => l }: @unchecked
      assert(approx(x, 36 * math.cos(math.toRadians(60))) && approx(y, 36 * math.sin(math.toRadians(60))))
    }

    "the old bare-scalar form still works unchanged" in {
      val ops = run("\\picture width:1in height:1in { \\stroke{black} \\line{0 0 10 20} }")
      ops should contain(PictureOp.MoveTo(0, 0))
      ops should contain(PictureOp.LineTo(10, 20))
    }

    def moves(ops: Vector[PictureOp]) = ops.collect { case PictureOp.MoveTo(x, y) => (x, y) }
    def lines(ops: Vector[PictureOp]) = ops.collect { case PictureOp.LineTo(x, y) => (x, y) }

    "++ advances the current point so relative steps walk a shape" in {
      // a 40-unit square from (10,10), each side a ++ step from the previous corner
      val ops = run("\\picture width:1in height:1in { \\stroke{black}\\nofill \\polygon{(10,10) ++(40,0) ++(0,40) ++(-40,0)} }")
      moves(ops) shouldBe Vector((10.0, 10.0))
      lines(ops) shouldBe Vector((50.0, 10.0), (50.0, 50.0), (10.0, 50.0))
    }

    "++ chains across the segment commands of a path" in {
      val ops = run(
        "\\picture width:1in height:1in { \\stroke{black}\\nofill \\path{ \\moveto{(80,10)} \\lineto{++(40,0)} \\lineto{++(0,40)} \\lineto{++(-40,0)} \\close } }",
      )
      moves(ops) shouldBe Vector((80.0, 10.0))
      lines(ops) shouldBe Vector((120.0, 10.0), (120.0, 50.0), (80.0, 50.0))
    }

    "+ is relative to the current point but does not advance it" in {
      // three spokes from one hub: each line starts at the hub, + measures an offset without moving it
      val ops = run(
        "\\picture width:1in height:1in { \\coordinate{hub}{(100,50)} \\stroke{black}\\nofill \\line{(hub) +(0,40)} \\line{(hub) +(30,0)} \\line{(hub) +(-30,-20)} }",
      )
      moves(ops) shouldBe Vector((100.0, 50.0), (100.0, 50.0), (100.0, 50.0))
      lines(ops) shouldBe Vector((100.0, 90.0), (130.0, 50.0), (70.0, 30.0))
    }

    "an absolute coordinate sets the current point for a following ++" in {
      val ops = run("\\picture width:1in height:1in { \\stroke{black}\\nofill \\line{(10,10) ++(5,0)} }")
      moves(ops) shouldBe Vector((10.0, 10.0))
      lines(ops) shouldBe Vector((15.0, 10.0))
    }

    "\\point makes a first-class point value a (name) reference can read" in {
      val ops = run("\\picture width:1in height:1in { \\set p {\\point{(7,8)}} \\stroke{black}\\nofill \\circle{(p) 3} }")
      ops should contain(PictureOp.Arc(7, 8, 3, 0, 2 * math.Pi, false))
    }

    // each point op is exercised by feeding its result into a circle centre, so the resolved point appears in the Arc
    def centre(src: String): (Double, Double) =
      val ops = run(s"\\picture width:1in height:1in { \\stroke{black}\\nofill $src }")
      val Some(PictureOp.Arc(cx, cy, _, _, _, _)) = ops.collectFirst { case a: PictureOp.Arc => a }: @unchecked
      (cx, cy)

    "\\padd and \\psub add and subtract points" in {
      centre("\\circle{\\padd{(1,2)}{(3,4)} 5}") shouldBe (4.0, 6.0)
      centre("\\circle{\\psub{(10,8)}{(3,2)} 5}") shouldBe (7.0, 6.0)
    }

    "\\pmid is the midpoint and \\pdist the distance" in {
      centre("\\circle{\\pmid{(0,0)}{(10,20)} 5}") shouldBe (5.0, 10.0)
      // \pdist returns a number, used here as the radius from (0,0) — a 3-4-5 triangle gives 5
      val ops = run("\\picture width:1in height:1in { \\stroke{black}\\nofill \\circle{0 0 \\pdist{(0,0)}{(3,4)}} }")
      ops should contain(PictureOp.Arc(0, 0, 5, 0, 2 * math.Pi, false))
    }

    "\\pnormalize and \\pscale make a unit vector and step it to a length" in {
      val (x, y) = centre("\\circle{\\pscale{\\pnormalize{(3,4)}}{10} 1}")
      assert(approx(x, 6.0) && approx(y, 8.0)) // (3,4) has length 5, so the unit vector times 10 is (6,8)
    }

    "\\pperp turns a vector a quarter-turn" in {
      centre("\\circle{\\pperp{(3,4)} 1}") shouldBe (-4.0, 3.0)
    }

    // A package macro does its work inside {{ }}, so a coordinate it names there has to be able to outlive that
    // group — that is the only way a node's centre or a component's pin reaches the rest of the picture.
    "\\coordinate is local to its group, like \\set" in {
      val e = the[TexishException] thrownBy run(
        "\\picture width:1in height:1in { {\\coordinate{A}{(3,4)}} \\stroke{black}\\nofill \\circle{(A) 1} }",
      )
      e.getMessage should include("unknown coordinate 'A'")
    }

    "\\global\\coordinate outlives the group it is made in" in {
      centre("{\\global\\coordinate{A}{(3,4)}} \\circle{(A) 1}") shouldBe (3.0, 4.0)
    }

    "a name with a dot, as a pin is named, is an ordinary coordinate name" in {
      centre("{\\global\\coordinate{U1.out}{(5,6)}} \\circle{(U1.out) 1}") shouldBe (5.0, 6.0)
    }

    "\\global on a coordinate does not leak into the next assignment" in {
      val e = the[TexishException] thrownBy run(
        "\\picture width:1in height:1in { {\\global\\coordinate{A}{(3,4)} \\coordinate{B}{(1,1)}} \\stroke{black}\\nofill \\circle{(B) 1} }",
      )
      e.getMessage should include("unknown coordinate 'B'")
    }

    "a coordinate and a variable of the same name are apart; (name) prefers the coordinate" in {
      centre("\\set p {\\point{(7,8)}} \\coordinate{p}{(1,2)} \\circle{(p) 1}") shouldBe (1.0, 2.0)
      centre("\\set p {\\point{(7,8)}} \\coordinate{p}{(1,2)} \\circle{\\p 1}") shouldBe (7.0, 8.0)
    }

    // chem's \\dbond keeps its offset in a local `o`, which sent the bond of an atom named o to the offset instead.
    "a macro's working variable does not hide a coordinate of its name" in {
      centre("\\coordinate{o}{(3,4)} {\\set o {\\point{(9,9)}} \\circle{(o) 1}}") shouldBe (3.0, 4.0)
    }

    "a global coordinate does not replace a command or variable of its name" in {
      centre("\\set x {5} {\\global\\coordinate{x}{(3,4)}} \\circle{(\\x, 0) 1}") shouldBe (5.0, 0.0)
    }

    "a group-local coordinate shadows a global one only inside the group" in {
      centre("\\coordinate{A}{(1,1)} {\\coordinate{A}{(9,9)}} \\circle{(A) 1}") shouldBe (1.0, 1.0)
    }

    // These used to escape as "internal error (…CoordException)" with a JVM stack trace.
    "an unknown named coordinate is a positioned document error, not an internal one" in {
      val e = the[TexishException] thrownBy run("\\picture width:1in height:1in { \\stroke{black}\\nofill \\circle{(Nowhere) 1} }")
      e.getMessage should include("unknown coordinate 'Nowhere'")
      e.getMessage should not include "internal error"
      e.getMessage should include("line 1")
    }

    "a bad expression inside a coordinate is a positioned document error" in {
      val e = the[TexishException] thrownBy run("\\picture width:1in height:1in { \\stroke{black}\\nofill \\circle{(nosuchfn(1), 0) 1} }")
      e.getMessage should include("coordinate '(nosuchfn(1), 0)'")
      e.getMessage should not include "internal error"
    }

    // A shape given too few numbers used to index past the end of them and escape as an internal
    // IndexOutOfBoundsException. Each fixed-arity primitive now names what it wanted.
    "a shape or transform given too few numbers says what it expected" in {
      val cases = Seq(
        "\\line{0 0 10}"                       -> "\\line expects 4 numbers",
        "\\rect{0 0 10}"                       -> "\\rect expects 4 numbers",
        "\\circle{0 0}"                        -> "\\circle expects 3 numbers",
        "\\ellipse{0 0 5}"                     -> "\\ellipse expects 4 numbers",
        "\\arc{0 0 5 0}"                       -> "\\arc expects 5 numbers",
        "\\arcn{0 0 5 0}"                      -> "\\arcn expects 5 numbers",
        "\\translate{5}"                       -> "\\translate expects 2 numbers",
        "\\scale{2}"                           -> "\\scale expects 2 numbers",
        "\\path{\\moveto{5}}"                  -> "\\moveto expects 2 numbers",
        "\\path{\\moveto{0 0}\\lineto{5}}"     -> "\\lineto expects 2 numbers",
        "\\path{\\moveto{0 0}\\curveto{1 2 3 4 5}}" -> "\\curveto expects 6 numbers",
      )
      for (src, msg) <- cases do
        withClue(src) {
          val e = the[TexishException] thrownBy run(s"\\picture width:1in height:1in { \\stroke{black}\\nofill $src }")
          e.getMessage should include(msg)
          e.getMessage should include("but got")
          e.getMessage should not include "internal error"
        }
    }

    "a point counts as two numbers toward a shape's arity" in {
      centre("\\circle{(3,4) 2}") shouldBe (3.0, 4.0)
    }

    "a bad relative coordinate is reported the same way" in {
      val e = the[TexishException] thrownBy run("\\picture width:1in height:1in { \\stroke{black}\\nofill \\line{(0,0) ++(Nowhere)} }")
      e.getMessage should include("unknown coordinate 'Nowhere'")
      e.getMessage should not include "internal error"
    }
  }

  private class Capture extends HeadlessTypesetter:
    val pictures = ArrayBuffer[PictureBox]()
    override infix def add(box: Box): Typesetter =
      box match
        case pb: PictureBox => pictures += pb
        case _              =>
      super.add(box)
