package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** The `\geometry` primitive resolves the page frame from texish name:value options and sets the underlying
  * variables — the sheet (paperwidth/paperheight), the text size (hsize/vsize), and the top-left offset
  * (hoffset/voffset). The far margin is always `paper − offset − size`, so the cases below check the frame closes
  * the way LaTeX's geometry package would. Lengths are in points (72 per inch); the A-series sizes come out in
  * millimetre-derived points.
  */
class GeometryTests extends AnyFreeSpec with Matchers:

  /** Run a fragment and read back the resolved page variables. */
  private def geom(src: String): Map[String, Double] =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)
    Seq("paperwidth", "paperheight", "hsize", "vsize", "hoffset", "voffset", "headsep")
      .map(n => n -> t.getNumber(n))
      .toMap

  private val in = 72.0
  private val mm = (72.0 / 2.54) / 10

  "an equal margin sets all four margins and the text fills the rest" in {
    val g = geom("\\geometry margin:2in")
    g("hoffset") shouldBe (2 * in +- 1e-9)
    g("voffset") shouldBe (2 * in +- 1e-9)
    g("hsize") shouldBe (8.5 * in - 4 * in +- 1e-9)  // letter width minus 2in each side
    g("vsize") shouldBe (11 * in - 4 * in +- 1e-9)
  }

  "a named paper size sets the sheet" in {
    val g = geom("\\geometry paper:a4")
    g("paperwidth") shouldBe (210 * mm +- 1e-6)
    g("paperheight") shouldBe (297 * mm +- 1e-6)
  }

  "every print-on-demand trim size resolves to its inch dimensions" in {
    val trims = Seq(
      "5x8"       -> (5.0, 8.0),
      "5.06x7.81" -> (5.06, 7.81),
      "5.25x8"    -> (5.25, 8.0),
      "5.5x8.5"   -> (5.5, 8.5),
      "6x9"       -> (6.0, 9.0),
      "6.14x9.21" -> (6.14, 9.21),
      "6.69x9.61" -> (6.69, 9.61),
      "7x10"      -> (7.0, 10.0),
      "7.44x9.69" -> (7.44, 9.69),
      "7.5x9.25"  -> (7.5, 9.25),
      "8x10"      -> (8.0, 10.0),
      "8.25x6"    -> (8.25, 6.0),
      "8.25x8.25" -> (8.25, 8.25),
      "8.5x8.5"   -> (8.5, 8.5),
      "8.27x11.69" -> (8.27, 11.69),
      "8.5x11"    -> (8.5, 11.0),
    )
    for (name, (w, h)) <- trims do
      val g = geom(s"\\geometry paper:$name margin:0.5in")
      withClue(name) {
        g("paperwidth") shouldBe (w * in +- 1e-6)
        g("paperheight") shouldBe (h * in +- 1e-6)
      }
  }

  "the trade names are aliases for trim sizes" in {
    val aliases = Seq(
      "us-trade"     -> (6.0, 9.0),
      "digest"       -> (5.5, 8.5),
      "royal"        -> (6.14, 9.21),
      "crown-quarto" -> (7.44, 9.69),
      "executive"    -> (7.0, 10.0),
    )
    for (name, (w, h)) <- aliases do
      val g = geom(s"\\geometry paper:$name margin:0.5in")
      withClue(name) {
        g("paperwidth") shouldBe (w * in +- 1e-6)
        g("paperheight") shouldBe (h * in +- 1e-6)
      }
  }

  "a width-by-height sheet takes an optional unit" in {
    val g = geom("\\geometry paper:148x210mm margin:10mm")
    g("paperwidth") shouldBe (148 * mm +- 1e-6)
    g("paperheight") shouldBe (210 * mm +- 1e-6)
    val c = geom("\\geometry paper:15x20cm margin:1cm")
    c("paperwidth") shouldBe (150 * mm +- 1e-6)
    c("paperheight") shouldBe (200 * mm +- 1e-6)
  }

  "landscape swaps a trim size" in {
    val g = geom("\\geometry paper:6x9 landscape:on margin:0.5in")
    g("paperwidth") shouldBe (9 * in +- 1e-6)
    g("paperheight") shouldBe (6 * in +- 1e-6)
  }

  "an unknown or malformed paper name is an error that lists what is accepted" in {
    for bad <- Seq("quarto", "6x", "x9", "6x9furlong", "0x9") do
      val e = the[TexishException] thrownBy geom(s"\\geometry paper:$bad")
      withClue(bad) {
        e.getMessage should include("unknown paper size")
        e.getMessage should include("us-trade")
        e.getMessage should include("<width>x<height>")
      }
  }

  "paper and margin compose, in any unit" in {
    val g = geom("\\geometry paper:a4 margin:2cm")
    g("hoffset") shouldBe (20 * mm +- 1e-6)
    g("hsize") shouldBe (210 * mm - 40 * mm +- 1e-6)
    g("vsize") shouldBe (297 * mm - 40 * mm +- 1e-6)
  }

  "two edge margins make the text the remainder" in {
    val g = geom("\\geometry left:1.5in right:1in")
    g("hoffset") shouldBe (1.5 * in +- 1e-9)
    g("hsize") shouldBe (8.5 * in - 1.5 * in - 1 * in +- 1e-9)
    g("voffset") shouldBe (1 * in +- 1e-9)  // vertical axis untouched, keeps the default 1in
  }

  "a text width with centering splits the slack evenly" in {
    val g = geom("\\geometry textwidth:6in centering:on")
    g("hsize") shouldBe (6 * in +- 1e-9)
    g("hoffset") shouldBe ((8.5 * in - 6 * in) / 2 +- 1e-9)
  }

  "landscape swaps the sheet so width exceeds height" in {
    val g = geom("\\geometry paper:a4 landscape:on")
    g("paperwidth") shouldBe (297 * mm +- 1e-6)
    g("paperheight") shouldBe (210 * mm +- 1e-6)
    g("paperwidth") should be > g("paperheight")
  }

  "headsep passes straight through" in {
    geom("\\geometry headsep:18pt")("headsep") shouldBe (18.0 +- 1e-9)
  }

  "the settings survive a group (they are global, like a LaTeX preamble)" in {
    geom("{\\geometry margin:2in}")("hsize") shouldBe (8.5 * in - 4 * in +- 1e-9)
  }

  "over-constrained margins that leave no text width are an error" in {
    a[TexishException] should be thrownBy geom("\\geometry margin:5in")
  }

  private def err(src: String): String = (the[TexishException] thrownBy geom(src)).getMessage

  private val a5 = (148 * mm, 210 * mm)
  private val a6 = (105 * mm, 148 * mm)

  "a paper alone keeps the current margins and resizes the text block" - {
    "for every named sheet" in {
      for name <- Typesetter.paperNames do
        val (w, h) = Typesetter.paperSize(name).get
        val g      = geom(s"\\geometry paper:$name")
        withClue(name) {
          g("paperwidth") shouldBe (w +- 1e-6)
          g("hoffset") shouldBe (1 * in +- 1e-6)
          g("hsize") shouldBe (w - 2 * in +- 1e-6)
          g("voffset") shouldBe (1 * in +- 1e-6)
          g("vsize") shouldBe (h - 2 * in +- 1e-6)
        }
    }

    "for a width-by-height sheet in each unit" in {
      for (spec, w, h) <- Seq(("6x9", 6 * in, 9 * in), ("148x210mm", a5._1, a5._2), ("15x20cm", 150 * mm, 200 * mm),
          ("400x600pt", 400.0, 600.0)) do
        val g = geom(s"\\geometry paper:$spec")
        withClue(spec) {
          g("hsize") shouldBe (w - 2 * in +- 1e-6)
          g("vsize") shouldBe (h - 2 * in +- 1e-6)
        }
    }

    "in landscape" in {
      val g = geom("\\geometry paper:a5 landscape:on")
      g("hsize") shouldBe (a5._2 - 2 * in +- 1e-6)
      g("vsize") shouldBe (a5._1 - 2 * in +- 1e-6)
    }

    "keeping margins an earlier call set, however unequal" in {
      val g = geom("\\geometry left:2in right:1in top:0.5in bottom:1.5in\n\\geometry paper:a5")
      g("hoffset") shouldBe (2 * in +- 1e-6)
      g("hsize") shouldBe (a5._1 - 3 * in +- 1e-6)
      g("voffset") shouldBe (0.5 * in +- 1e-6)
      g("vsize") shouldBe (a5._2 - 2 * in +- 1e-6)
    }

    "and a second paper call resizes again from the first" in {
      val g = geom("\\geometry paper:a6 margin:10mm\n\\geometry paper:a4")
      g("hoffset") shouldBe (10 * mm +- 1e-6)
      g("hsize") shouldBe (190 * mm +- 1e-6)
      g("vsize") shouldBe (277 * mm +- 1e-6)
    }

    "and centering re-centres it" in {
      val g = geom("\\geometry left:2in right:1in\n\\geometry paper:a5 centering:on")
      g("hsize") shouldBe (a5._1 - 3 * in +- 1e-6)
      g("hoffset") shouldBe (1.5 * in +- 1e-6)
    }

    "after the book format, keeping it two-sided" in {
      val t       = new HeadlessTypesetter
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      Console.withOut(new java.io.ByteArrayOutputStream)(proc.process("\\use{book}\n\\geometry paper:a5\n"))
      t.getNumber("hsize") shouldBe (a5._1 - 2 * in +- 1e-6)
      t.getNumber("twoside") shouldBe 1.0
    }

    "and the engine call the CLI's --paper uses does the same" in {
      val t = new HeadlessTypesetter
      t.resizePaper(a5._1, a5._2)
      t.getNumber("paperwidth") shouldBe (a5._1 +- 1e-6)
      t.getNumber("hsize") shouldBe (a5._1 - 2 * in +- 1e-6)
      t.getNumber("vsize") shouldBe (a5._2 - 2 * in +- 1e-6)
    }
  }

  "a lone margin keeps the opposite margin and the text takes the rest" - {
    "left" in {
      val g = geom("\\geometry paper:a5 left:2cm")
      g("hoffset") shouldBe (20 * mm +- 1e-6)
      g("hsize") shouldBe (a5._1 - 20 * mm - 1 * in +- 1e-6)
    }
    "right" in {
      val g = geom("\\geometry paper:a5 right:2cm")
      g("hoffset") shouldBe (1 * in +- 1e-6)
      g("hsize") shouldBe (a5._1 - 20 * mm - 1 * in +- 1e-6)
    }
    "top" in {
      val g = geom("\\geometry paper:a5 top:15mm")
      g("voffset") shouldBe (15 * mm +- 1e-6)
      g("vsize") shouldBe (a5._2 - 15 * mm - 1 * in +- 1e-6)
    }
    "bottom" in {
      val g = geom("\\geometry paper:a5 bottom:0.5in")
      g("voffset") shouldBe (1 * in +- 1e-6)
      g("vsize") shouldBe (a5._2 - 1.5 * in +- 1e-6)
    }
    "on the unchanged sheet" in {
      val g = geom("\\geometry left:2in")
      g("hoffset") shouldBe (2 * in +- 1e-6)
      g("hsize") shouldBe (5.5 * in +- 1e-6)
    }
  }

  "a margin with a text size places the block and the far margin is the remainder" - {
    "near edge" in {
      val g = geom("\\geometry paper:a5 left:1cm textwidth:10cm")
      g("hoffset") shouldBe (10 * mm +- 1e-6)
      g("hsize") shouldBe (100 * mm +- 1e-6)
    }
    "far edge" in {
      val g = geom("\\geometry paper:a5 bottom:2cm textheight:15cm")
      g("vsize") shouldBe (150 * mm +- 1e-6)
      g("voffset") shouldBe (a5._2 - 170 * mm +- 1e-6)
    }
    "text size alone centres" in {
      val g = geom("\\geometry paper:a5 textwidth:4in")
      g("hoffset") shouldBe ((a5._1 - 4 * in) / 2 +- 1e-6)
    }
  }

  "all three lengths on an axis" - {
    "are accepted when they sum to the sheet" in {
      val g = geom("\\geometry paperwidth:500pt left:100pt textwidth:300pt right:100pt")
      g("hoffset") shouldBe (100.0 +- 1e-6)
      g("hsize") shouldBe (300.0 +- 1e-6)
    }
    "are an error naming the conflict when they do not" in {
      val m = err("\\geometry paperwidth:500pt left:100pt textwidth:300pt right:50pt")
      m should include("left 100pt + textwidth 300pt + right 50pt = 450pt")
      m should include("paperwidth is 500pt")
      m should include("at most two of the three")
    }
    "on the vertical axis too" in {
      err("\\geometry paper:a6 top:10mm bottom:10mm textheight:10cm") should include("top")
    }
  }

  "lengths in each unit" in {
    for (spec, pts) <- Seq("1in" -> 72.0, "2.54cm" -> 72.0, "25.4mm" -> 72.0, "72pt" -> 72.0, "36" -> 36.0) do
      val g = geom(s"\\geometry paper:a5 left:$spec right:$spec")
      withClue(spec) { g("hsize") shouldBe (a5._1 - 2 * pts +- 1e-6) }
  }

  "a solution that does not fit the sheet is an error" - {
    "a text size wider than the sheet" in {
      err("\\geometry paper:a6 left:1cm textwidth:5in") should include("does not fit a paperwidth")
    }
    "a far margin that pushes the block off the near edge" in {
      err("\\geometry paper:a6 right:1cm textwidth:5in") should include("does not fit a paperwidth")
    }
    "margins with no room between them" in {
      err("\\geometry paper:a6 left:4in") should include("leave no room for text")
    }
  }

  "an unknown option is an error naming it and listing the valid ones" in {
    val m = err("\\geometry margins:3cm")
    m should include("unknown option 'margins'")
    for k <- Seq("paper", "margin", "left", "textwidth", "footskip", "twoside") do m should include(k)
  }

  "a length option given something other than a length is an error" in {
    err("\\geometry left:wide") should include("left takes a length")
  }

  "the CEM booklet frame is unchanged: all four margins on an A6 page" in {
    val g = geom("\\geometry paper:a6 top:10mm left:10mm right:10mm bottom:16mm footskip:5mm\n\\arrange two-up-booklet")
    g("hoffset") shouldBe (10 * mm +- 1e-6)
    g("hsize") shouldBe (85 * mm +- 1e-6)
    g("voffset") shouldBe (10 * mm +- 1e-6)
    g("vsize") shouldBe (122 * mm +- 1e-6)
    val (sw, sh) = new TwoUpBookletArrangement(None).sheetSize(g("paperwidth"), g("paperheight"))
    sw shouldBe (2 * a6._1 +- 1e-6)
    sh shouldBe (a6._2 +- 1e-6)
  }

  "the paper cannot change once page content has begun, but margins can" in {
    err("Text.\n\n\\geometry paper:a4") should include("cannot change after page content")
    geom("Text.\n\n\\geometry paper:letter left:2in")("hsize") shouldBe (5.5 * in +- 1e-6)
  }
