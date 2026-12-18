package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Anchor, Box, CharBox, Color, GlyphBox, HBox, PictureBox, PictureOp, HeadlessTypesetter, TexishException, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Phase 3 of the picture-graphics layer: the `\picture` language primitives. These drive the full parser, so
  * they check that the surface syntax reaches the [[io.github.edadma.texish.PictureMode]] collector — coordinate
  * groups evaluate (literals, dimensions, and computed expressions alike), the active colours bake into each
  * shape's paint, and a drawing command outside a `\picture` is a clear error.
  */
class PicturePrimitivesTests extends AnyFreeSpec with Matchers:

  /** A stub typesetter that captures the [[PictureBox]]es added to the document, so a test can inspect the
    * display list the primitives built. */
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

  private def fixture(): (Capture, Processor) =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  "\\picture builds a box of the declared size" in {
    val (t, proc) = fixture()
    proc.process("\\picture width:2in height:1in { }")
    t.pictures should have size 1
    t.pictures.head.width shouldBe 144.0  // 2in
    t.pictures.head.ascent shouldBe 72.0  // 1in
  }

  "a shape lowers to a path and a paint carrying the active colours" in {
    val ops = run("\\picture width:1in height:1in { \\fill{red} \\stroke{blue} \\rect{0 0 72 72} }")
    ops shouldBe Vector(
      PictureOp.NewPath,
      PictureOp.MoveTo(0, 0),
      PictureOp.LineTo(72, 0),
      PictureOp.LineTo(72, 72),
      PictureOp.LineTo(0, 72),
      PictureOp.Close,
      PictureOp.Paint(Some(Color("red")), Some(Color("blue"))),
    )
  }

  "\\opacity scales the fill and stroke alpha baked into a paint" in {
    val ops = run("\\picture width:1in height:1in { \\fill{red} \\stroke{blue} \\opacity{0.5} \\rect{0 0 72 72} }")
    ops should contain(PictureOp.Paint(Some(Color("red", 0.5)), Some(Color("blue", 0.5))))
  }

  "\\fillopacity and \\strokeopacity set the two channels independently" in {
    val ops = run("\\picture width:1in height:1in { \\fill{red} \\stroke{blue} \\fillopacity{0.25} \\strokeopacity{0.75} \\rect{0 0 72 72} }")
    ops should contain(PictureOp.Paint(Some(Color("red", 0.25)), Some(Color("blue", 0.75))))
  }

  "a \\group restores the opacity it changed" in {
    val ops = run(
      "\\picture width:1in height:1in { \\fill{red} \\group{ \\opacity{0.3} \\rect{0 0 10 10} } \\rect{0 0 20 20} }",
    )
    // inside the group: alpha 0.3; after the group: back to opaque
    ops should contain(PictureOp.Paint(Some(Color("red", 0.3)), None))
    ops should contain(PictureOp.Paint(Some(Color("red")), None))
  }

  "coordinates may be dimensions, and parse to points" in {
    val ops = run("\\picture width:1in height:1in { \\stroke{black} \\line{0.5in 0 1in 36pt} }")
    ops should contain(PictureOp.MoveTo(36, 0))   // 0.5in
    ops should contain(PictureOp.LineTo(72, 36))  // 1in, 36pt
  }

  "an arithmetic coordinate is evaluated, not taken literally" in {
    val ops = run("\\set n {3} \\picture width:1in height:1in { \\stroke{black} \\rect{\\*{\\n}{10} 0 5 5} }")
    ops should contain(PictureOp.MoveTo(30, 0)) // \*{\n}{10} = 30
  }

  "\\circle lowers to an arc" in {
    val ops = run("\\picture width:1in height:1in { \\stroke{black} \\circle{36 36 20} }")
    ops should contain(PictureOp.Arc(36, 36, 20, 0, 2 * math.Pi, false))
  }

  "\\rotate takes degrees and records radians" in {
    val ops = run("\\picture width:1in height:1in { \\rotate{90} }")
    ops should contain(PictureOp.Rotate(math.toRadians(90)))
  }

  "\\group brackets its body with a save and restore" in {
    val ops = run("\\picture width:1in height:1in { \\group{ \\stroke{black} \\circle{0 0 1} } }")
    ops.head shouldBe PictureOp.GSave
    ops.last shouldBe PictureOp.GRestore
  }

  "\\fontglyph places a glyph from a named typeface at a codepoint" in {
    // The headless glyph seam uses the codepoint itself as the glyph index, so the placed GlyphBox carries the
    // requested codepoint. gClef is U+E050 = 57424. The default anchor is the baseline.
    val ops = run("\\picture width:1in height:1in { \\fill{black} \\fontglyph{36 36}{bravura}{32}{57424} }")
    val placed = ops.collect { case p: PictureOp.Place => p }
    placed should have size 1
    placed.head match
      case PictureOp.Place(g: GlyphBox, anchor, x, y) =>
        g.glyph shouldBe 0xe050
        g.font.typeface shouldBe "bravura"
        g.font.size shouldBe 32.0
        anchor shouldBe Anchor.Baseline
        x shouldBe 36.0
        y shouldBe 36.0
      case other => fail(s"expected a placed GlyphBox, got $other")
  }

  "\\fontglyph honours an explicit anchor" in {
    val ops = run("\\picture width:1in height:1in { \\fill{black} \\fontglyph anchor:center {0 0}{bravura}{40}{57476} }")
    val placed = ops.collect { case p: PictureOp.Place => p }
    placed.head.anchor shouldBe Anchor.Center
    placed.head.box.asInstanceOf[GlyphBox].glyph shouldBe 0xe084 // timeSig4
  }

  "\\glyphwidth measures a glyph and yields a number usable in a coordinate" in {
    // the headless backend reports every glyph as 6 wide with a zero bearing, so the measured ink width is 6
    val ops = run("\\picture width:1in height:1in { \\stroke{black} \\line{\\glyphwidth{bravura}{40}{65} 0  0 0} }")
    ops should contain(PictureOp.MoveTo(6.0, 0.0))
  }

  "\\glyphheight and \\glyphdepth measure a glyph's ink above and below its baseline" in {
    // the headless backend's glyph ink runs from 8 above the baseline (yBearing -8) to 2 below (height 10)
    run("\\picture width:1in height:1in { \\stroke{black} \\line{\\glyphheight{bravura}{40}{65} 0  0 0} }") should
      contain(PictureOp.MoveTo(8.0, 0.0))
    run("\\picture width:1in height:1in { \\stroke{black} \\line{\\glyphdepth{bravura}{40}{65} 0  0 0} }") should
      contain(PictureOp.MoveTo(2.0, 0.0))
  }

  "\\char sets the character with a codepoint as text" in {
    // a private-use music symbol, set inside ordinary text in a box, exactly as if it had been typed
    val placed = run("\\picture width:1in height:1in { \\at {0 0}{x\\char{57952}y} }").collect {
      case PictureOp.Place(b: HBox, _, _, _) => b
    }
    placed should have size 1
    placed.head.boxes.collect { case c: CharBox => c.text }.mkString shouldBe "xy"
  }

  "\\char of a value that is not a codepoint is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\char{-1}")
  }

  "bold asked of a face with no bold cut is a synthetic bold; a real bold cut is not" in {
    val t = new HeadlessTypesetter
    t.makeFont("bravura", 12, Set("bold")).syntheticBold shouldBe true // Bravura has one weight
    t.makeFont("bravura", 12, Set.empty).syntheticBold shouldBe false
    t.makeFont("bravura", 12, Set("light")).syntheticBold shouldBe false // a missing light weight is not bold
    t.makeFont("lmroman", 12, Set("bold")).syntheticBold shouldBe false  // Latin Modern has a real bold
    t.makeFont("bravura", 12, Set("bold")).emboldenWidth shouldBe (12 * 0.035) +- 1e-9
  }

  "a synthetic-bold run is drawn emboldened, and the setting does not outlive it" in {
    // record the embolden width the backend sees for each string it is asked to draw
    class Recording extends HeadlessTypesetter:
      val seen                                                       = ArrayBuffer[(String, Double)]()
      override def drawString(text: String, x: Double, y: Double): Unit = seen += ((text, embolden))
    val t    = new Recording
    val bold = new CharBox(t, "", t.makeFont("bravura", 12, Set("bold")), Color("black"))
    val real = new CharBox(t, "B", t.makeFont("lmroman", 12, Set("bold")), Color("black"))
    bold.draw(t, 0, 0)
    real.draw(t, 0, 0)
    t.seen.toVector shouldBe Vector(("", 12 * 0.035), ("B", 0.0))
    t.embolden shouldBe 0.0
  }

  "a drawing command outside \\picture is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\rect{0 0 1 1}")
  }

  // \arrow / \arrowhead lower to the existing path + paint ops, so they need no new backend support; these check the
  // geometry reaches the display list. The head is filled in the pen colour (fill set, stroke clear), the shaft is
  // stroked in it (stroke set, fill clear), and the shaft is shortened so it meets the back of the head.
  "\\arrow draws a filled head at the tip and a shortened stroked shaft" in {
    val ops = run("\\picture width:1in height:1in { \\stroke{black} \\arrow head:triangle size:7 {0 0 20 0} }")
    ops should contain(PictureOp.MoveTo(20, 0))               // the head's tip sits on the endpoint
    ops should contain(PictureOp.Paint(Some(Color("black")), None)) // the head, filled in the pen colour
    ops should contain(PictureOp.LineTo(13, 0))               // the shaft stops a head-length short of the tip
    ops should contain(PictureOp.Paint(None, Some(Color("black")))) // the shaft, stroked in the pen colour
  }

  "\\arrow heads:both caps both ends" in {
    val ops = run("\\picture width:1in height:1in { \\stroke{black} \\arrow head:triangle heads:both size:7 {0 0 30 0} }")
    ops.count { case PictureOp.Paint(Some(_), None) => true; case _ => false } shouldBe 2
    ops should contain(PictureOp.MoveTo(30, 0)) // tip of the end head
    ops should contain(PictureOp.MoveTo(0, 0))  // tip of the start head, pointing back from b
  }

  "\\arrowhead head:dot lowers to a filled disc on the tip" in {
    val ops = run("\\picture width:1in height:1in { \\stroke{black} \\arrowhead head:dot size:8 {0 0 10 0} }")
    ops should contain(PictureOp.Arc(10, 0, 4, 0, 2 * math.Pi, false)) // radius = size/2, centred on the tip
    ops should contain(PictureOp.Paint(Some(Color("black")), None))
  }

  "\\arrowhead defaults to the stealth head" in {
    val ops = run("\\picture width:1in height:1in { \\stroke{black} \\arrowhead size:10 {0 0 10 0} }")
    // a stealth head has a concave notch, so its outline is four points (tip, base, notch, base), not three
    ops.count { case _: PictureOp.LineTo => true; case _ => false } shouldBe 3
  }

  "an unknown arrowhead style is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy
      proc.process("\\picture width:1in height:1in { \\stroke{black} \\arrowhead head:wedge {0 0 1 0} }")
  }

  "\\arrow outside \\picture is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\arrow{0 0 1 1}")
  }

  // \path arrow:… caps the path with a head oriented to its TRUE end tangent, not the start→end chord. The curve
  // below starts at (0,40) and ends at (72,0) with its last control point at (36,0), so its end tangent is purely
  // horizontal even though the chord is diagonal. A head pointing horizontally has both its base corners at the
  // same x (tip-x minus head-length); a head pointing along the chord would not. So the base x's distinguish them.
  "\\path arrow:end orients the head to the end tangent, not the chord" in {
    val ops = run(
      "\\picture width:2in height:1in { \\stroke{black} " +
        "\\path arrow:end head:triangle size:7 { \\moveto{0 40} \\curveto{0 0  36 0  72 0} } }",
    )
    // the head tip lies on the horizontal tangent line through the endpoint (y = 0), pushed a little past x = 72
    ops.exists { case PictureOp.MoveTo(x, 0.0) => x >= 72.0; case _ => false } shouldBe true
    // both base corners share one x ⇒ the head points horizontally (the true tangent); along the diagonal chord
    // (72,0)−(0,40) they would not
    val baseXs = ops.collect { case PictureOp.LineTo(x, _) => x }
    baseXs should have size 2
    baseXs(0) shouldBe baseXs(1)
    ops.last shouldBe PictureOp.Paint(Some(Color("black")), None) // the head is drawn last, over the path end
  }

  "\\path arrow:both caps both ends of the path" in {
    val ops = run(
      "\\picture width:2in height:1in { \\stroke{black} " +
        "\\path arrow:both head:triangle size:6 { \\moveto{0 0} \\lineto{50 0} } }",
    )
    ops.count { case PictureOp.Paint(Some(_), None) => true; case _ => false } shouldBe 2
    ops.exists { case PictureOp.MoveTo(x, 0.0) => x >= 50.0; case _ => false } shouldBe true // head off the right end
    ops.exists { case PictureOp.MoveTo(x, 0.0) => x <= 0.0; case _  => false } shouldBe true // head off the left end
  }

  "\\path with no arrow option draws no head" in {
    val ops = run("\\picture width:2in height:1in { \\stroke{black} \\path{ \\moveto{0 0} \\lineto{50 0} } }")
    ops.exists { case PictureOp.Paint(Some(_), None) => true; case _ => false } shouldBe false
  }

  "an unknown \\path arrow value is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy
      proc.process("\\picture width:1in height:1in { \\stroke{black} \\path arrow:middle { \\moveto{0 0} \\lineto{1 0} } }")
  }

  // A bracketed option is not texish call syntax. It must be a TexishException naming the command, never an
  // internal IndexOutOfBounds from reading the bracket as the coordinates.
  private def bracketError(call: String, name: String): Unit =
    val (_, proc) = fixture()
    val e = the[TexishException] thrownBy proc.process(s"\\picture width:300 height:120 { $call }")
    e.getMessage should include(s"\\$name takes its options as bare name:value")

  "a bracketed option on \\at is a texish error, not an internal exception" in {
    bracketError("\\at[anchor:northwest]{0 115}{\\vbox{\\hsize 280pt Some text.}}", "at")
  }

  "a bracketed option on \\glyph is an error" in { bracketError("\\glyph[anchor:baseline]{0 0}{65}", "glyph") }

  "a bracketed option on \\fontglyph is an error" in {
    bracketError("\\fontglyph[anchor:baseline]{0 0}{lmroman}{10}{65}", "fontglyph")
  }

  "a bracketed option on \\arrow is an error" in {
    bracketError("\\arrow[head:stealth size:7 heads:end]{0 0 10 10}", "arrow")
  }

  "a bracketed option on \\arrowhead is an error" in {
    bracketError("\\arrowhead[head:stealth size:7]{0 0 10 10}", "arrowhead")
  }

  "a bracketed option on \\path is an error" in {
    bracketError("\\path[arrow:end]{ \\moveto{0 0} \\lineto{1 0} }", "path")
  }

  "a bracketed option on \\usebitmap is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\usebitmap[width:10]{x}")
  }

  "a bracketed option on \\picture is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\picture[width:10 height:10]{ }")
  }

  "bare options with a space before the group still place \\at" in {
    val ops = run("\\picture width:300 height:120 { \\at anchor:northwest {0 115}{\\vbox{\\hsize 280pt Some text.}} }")
    ops should not be empty
  }

  // ─── a picture sized to its ink ───────────────────────────────────────────────────────────────────────────────

  // Process `src` (one \picture) and return the box it made and the warnings it raised.
  private def picture(src: String, prelude: String = ""): (PictureBox, List[String]) =
    val (t, proc) = fixture()
    val warned    = ArrayBuffer[String]()
    t.warningSink = warned += _
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(prelude + src))
    t.pictures.last -> warned.toList

  private def auto(body: String, prelude: String = ""): PictureBox = picture(s"\\picture {$body}", prelude)._1

  // The box is the ink exactly: its size is the expected extent, and the ink measured in the box's own frame starts
  // at its origin and ends at its far corner.
  private def fits(pb: PictureBox, w: Double, h: Double, tol: Double = 1e-6): Unit =
    withClue(s"box ${pb.width} x ${pb.ascent}, ink ${pb.ink}: ") {
      pb.width shouldBe w +- tol
      pb.ascent shouldBe h +- tol
      val ink = pb.ink.get
      ink.minX shouldBe 0.0 +- tol
      ink.minY shouldBe 0.0 +- tol
      ink.maxX shouldBe w +- tol
      ink.maxY shouldBe h +- tol
    }

  "a picture with no width or height is the size of its ink: a filled rect" in {
    val pb = auto("\\fill{red} \\rect{10 20 30 40}")
    fits(pb, 30, 40)
    (pb.originX, pb.originY) shouldBe ((-10.0, -20.0))
  }

  "a stroked line's ink includes half the line width either side, and its caps" in {
    fits(auto("\\stroke{black} \\linewidth{2} \\line{0 0 100 0}"), 100, 2)               // butt: no further than the ends
    fits(auto("\\stroke{black} \\linewidth{2} \\linecap{round} \\line{0 0 100 0}"), 102, 2) // round: a disc at each end
    fits(auto("\\stroke{black} \\linewidth{2} \\linecap{square} \\line{0 0 100 0}"), 102, 2)
    fits(auto("\\stroke{black} \\line{0 0 0 50}"), 1, 50)                                  // the default pen is 1pt
  }

  "a stroked rect reaches half the line width past its outline on every side" in {
    fits(auto("\\stroke{black} \\linewidth{2} \\rect{0 0 72 36}"), 74, 38)
  }

  "a circle's ink is its diameter, plus the pen when stroked" in {
    fits(auto("\\fill{red} \\circle{50 50 20}"), 40, 40, 1e-3)
    fits(auto("\\stroke{black} \\linewidth{2} \\circle{50 50 20}"), 42, 42, 1e-3)
  }

  "a Bézier's ink is its curve's extrema, not its control points' hull" in {
    // the control points reach y = 40, the curve itself only 3/4 of that
    fits(auto("\\nostroke \\fill{red} \\path{ \\moveto{0 0} \\curveto{0 40 100 40 100 0} }"), 100, 30)
  }

  "a node is its frame and its text, whichever reaches further" in {
    // the label is 8 characters of 6pt (48pt) centred on a 40pt frame, so it overhangs the frame by 4pt either side
    fits(auto("\\stroke{black} \\rect{0 0 40 20} \\at anchor:center {20 10}{abcdefgh}"), 48, 21)
    // a short label stays inside: the frame and its stroke make the box
    fits(auto("\\stroke{black} \\rect{0 0 40 20} \\at anchor:center {20 10}{ab}"), 41, 21)
  }

  "an edge's arrowhead and label are ink" in {
    // stealth head, 7pt long and 2 x 0.36 x 7pt wide, its tip on the end point; a 12pt label sitting 3pt above
    fits(auto("\\stroke{black} \\arrow{0 0 100 0} \\at anchor:south {50 3}{ab}"), 100, 13 + 0.36 * 7)
  }

  "a transform is applied to the ink" in {
    val d = 10 * math.sqrt(2)
    fits(auto("\\fill{red} \\rotate{45} \\rect{0 0 10 10}"), d, d)
    // stroked with miter joins, each corner's miter tip reaches sqrt 2 x half the width further along the diagonal
    fits(auto("\\stroke{black} \\linewidth{2} \\rotate{45} \\rect{0 0 10 10}"), d + 2 * math.sqrt(2), d + 2 * math.sqrt(2))
    fits(auto("\\fill{red} \\scale{2 3} \\rect{0 0 10 10}"), 20, 30)
    fits(auto("\\fill{red} \\translate{50 50} \\rect{0 0 10 10}"), 10, 10)
  }

  "rotated text takes its ink with it" in {
    // 4 characters, 24pt wide and 10pt tall, turned a quarter: 10 wide and 24 tall
    fits(auto("\\rotate{90} \\at anchor:center {0 0}{abcd}"), 10, 24)
  }

  "text's ink is its glyphs, without the side bearings of its first and last letters" in {
    // every glyph inks 1pt in from its advance on each side
    val t = new Capture:
      override def getTextExtents(text: String, font: RenderFont): io.github.edadma.texish.TextExtents =
        io.github.edadma.texish.TextExtents(1, -8, text.length * 6 - 2, 10, text.length * 6, 0)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\picture {\\at anchor:west {0 0}{abc}}")
    fits(t.pictures.head, 16, 10)
  }

  "named coordinates and unpainted paths are not ink" in {
    fits(auto("\\coordinate{far}{(500, 500)} \\nostroke \\nofill \\rect{-100 -100 50 50} \\fill{red} \\rect{0 0 10 10}"), 10, 10)
  }

  "a clip limits the ink to what survives it" in {
    fits(auto("\\fill{red} \\group{ \\clip{\\rect{0 0 10 10}} \\circle{0 0 50} }"), 10, 10)
  }

  "padding: adds space round the ink on every side" in {
    val pb = picture("\\picture padding:5 {\\fill{red} \\rect{0 0 10 20}}")._1
    pb.width shouldBe 20.0
    pb.ascent shouldBe 30.0
    pb.ink.get shouldBe io.github.edadma.texish.InkBounds(5, 5, 15, 25)
  }

  "width:auto and height:auto are the same as leaving them out" in {
    val pb = picture("\\picture width:auto height:auto {\\fill{red} \\rect{10 20 30 40}}")._1
    fits(pb, 30, 40)
  }

  "an empty picture is a zero box" in {
    val (pb, w) = picture("\\picture { }")
    pb.width shouldBe 0.0
    pb.ascent shouldBe 0.0
    pb.ink shouldBe None
    w shouldBe empty
    auto("\\coordinate{a}{(3, 4)}").width shouldBe 0.0
  }

  "with only a width the x coordinates are the document's and the height comes from the ink" in {
    val (pb, w) = picture("\\picture width:100 {\\fill{red} \\rect{10 20 30 40}}")
    pb.width shouldBe 100.0
    pb.ascent shouldBe 40.0
    (pb.originX, pb.originY) shouldBe ((0.0, -20.0))
    w shouldBe empty
  }

  "with only a height the y coordinates are the document's and the width comes from the ink" in {
    val (pb, w) = picture("\\picture height:100 {\\fill{red} \\rect{10 20 30 40}}")
    pb.width shouldBe 30.0
    pb.ascent shouldBe 100.0
    (pb.originX, pb.originY) shouldBe ((-10.0, 0.0))
    w shouldBe empty
  }

  "a declared size keeps the document's coordinates" in {
    val (pb, w) = picture("\\picture width:100 height:50 {\\fill{red} \\rect{10 20 30 20}}")
    (pb.width, pb.ascent, pb.originX, pb.originY) shouldBe ((100.0, 50.0, 0.0, 0.0))
    w shouldBe empty
  }

  "ink outside a declared box is reported once, naming the sides and how far" in {
    val (_, w) = picture(
      "\n\n\\picture width:100 height:50 {\n\\fill{red} \\rect{-3 10 113 20}\n\\rect{0 0 10 60}\n}\n",
    )
    withClue(w.toString)(w should have size 1)
    w.head should include("3.00pt past the left")
    w.head should include("10.00pt past the right")
    w.head should include("10.00pt past the top")
    w.head should not include "bottom"
    w.head should include("leave out width: and height: and the picture sizes itself to its drawing")
    w.head should include("at lines 3--")
  }

  "a stroke's half width counts toward overflow, within the 0.5pt tolerance" in {
    // a 1pt pen on the box's edge spills 0.5pt: tolerated; a 2pt pen spills 1pt: reported
    picture("\\picture width:100 height:50 {\\stroke{black} \\rect{0 0 100 50}}")._2 shouldBe empty
    picture("\\picture width:100 height:50 {\\stroke{black} \\linewidth{2} \\rect{0 0 100 50}}")._2 should have size 1
  }

  "ink inside a declared box raises no warning" in {
    picture("\\picture width:100 height:50 {\\stroke{black} \\rect{10 10 80 30} \\at anchor:center {50 25}{label}}")._2 shouldBe empty
  }

  "a declared axis alone reports overflow on that axis only" in {
    val (_, w) = picture("\\picture width:20 {\\fill{red} \\rect{0 -50 30 200}}")
    w should have size 1
    w.head should include("10.00pt past the right")
    w.head should include("leave out width: and")
  }

  "an auto-sized picture in a \\centerline has equal space either side of its ink" in {
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val rows = ArrayBuffer[HBox]()
    val doc = new io.github.edadma.texish.DocumentMode(t):
      override infix def add(box: Box): Unit =
        def walk(b: Box): Unit = b match
          case h: HBox =>
            if h.boxes.exists(_.isInstanceOf[PictureBox]) then rows += h
            h.boxes.foreach(walk)
          case v: io.github.edadma.texish.VBox => v.boxes.foreach(walk)
          case _                               =>
        walk(box)
        super.add(box)
    t.document = doc
    t.set("hsize", 300.0)
    // ink from x = 29.5 to x = 155, far from the coordinate origin, with a label poking out on the right
    Console.withOut(new java.io.ByteArrayOutputStream)(
      proc.process(
        "\\use{base}\n\\centerline{\\picture {\\stroke{black} \\rect{30 0 100 20} \\at anchor:west {131 10}{abcd}}}\n",
      ),
    )
    t.end()
    rows should have size 1
    val row      = rows.head
    val i        = row.boxes.indexWhere(_.isInstanceOf[PictureBox])
    val pb       = row.boxes(i).asInstanceOf[PictureBox]
    val before   = row.boxes.take(i).map(_.width).sum
    val ink      = pb.ink.get
    val left     = before + ink.minX
    val right    = row.width - (before + ink.maxX)
    row.width shouldBe 300.0 +- 1e-6
    left shouldBe right +- 1e-6
    left should be > 0.0
  }

  "\\at, \\glyph and \\fontglyph with too few coordinates are errors, not out-of-bounds" in {
    for call <- Seq("\\at{0}{x}", "\\glyph{0}{65}", "\\fontglyph{0}{lmroman}{10}{65}", "\\at{}{x}") do
      val (_, proc) = fixture()
      a[TexishException] should be thrownBy proc.process(s"\\picture width:100 height:100 { $call }")
  }
