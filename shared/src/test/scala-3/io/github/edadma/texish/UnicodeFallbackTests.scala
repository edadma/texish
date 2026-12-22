package io.github.edadma.texish

import java.nio.charset.StandardCharsets
import java.nio.file.Files

import io.github.edadma.texish.parser.{Processor, TypesetterHandler, registerTypesettingPrimitives}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer

/** The glyph-fallback chain past the Computer Modern faces — the CJK faces, the emoji face, the text face that
  * carries U+FFFD — and how a monospaced run sets what it finds there: a wide character in two cells of the face's
  * advance, any other fallback character in one, centred, and a combining mark on its base in no cell of its own.
  *
  * The glyph tables are stubbed by face file (the headless render font is the file's path), so the tests do not
  * depend on a font release; `BundledGlyphCoverageTests` pins the real tables. Non-ASCII characters are built from
  * their codepoints to keep the source ASCII.
  */
class UnicodeFallbackTests extends AnyFreeSpec with Matchers:

  private def cp(n: Int): String = new String(Character.toChars(n))

  private val Ri     = cp(0x65e5) // 日
  private val Hon    = cp(0x672c) // 本
  private val Han    = cp(0xd55c) // 한, Hangul: only the Korean face has it
  private val Grin   = cp(0x1f600)
  private val Laptop = cp(0x1f4bb) // also in Noto Sans Symbols 2, as a text-style pictograph
  private val Heart  = cp(0x2764)  // text-default: Noto Sans Symbols 2 alone, emoji with U+FE0F
  private val Check  = cp(0x2713)
  private val Repl   = cp(0xfffd)
  private val VS16   = cp(0xfe0f)
  private val VS15   = cp(0xfe0e)
  private val Acute  = cp(0x0301)
  private val LinB   = cp(0x10000) // Linear B: in no face of the chain

  private def inFace(font: String, c: Int): Boolean =
    if c == 0x10000 || c == 0x10001 || c == 0x10002 || c == 0xfe0e then false
    else if c >= 0xac00 && c <= 0xd7a3 then font.contains("NotoSerifKR")
    else if UnicodeWidth.isEastAsianScript(c) then font.contains("NotoSerifCJK")
    else if c == 0x1f4bb || c == 0x2764 then font.contains("NotoEmoji") || font.contains("NotoSansSymbols2")
    else if c >= 0x1f000 || c == 0xfe0f then font.contains("NotoEmoji")
    else if c == 0x2713 then font.contains("NotoSansSymbols2")
    else if c == 0xfffd then font.contains("NotoSerif/NotoSerif-")
    else true

  // A fallback face's glyphs are 10 wide, the run's own 6 — so a test can tell a forced cell from a natural advance.
  private def wideFace(font: String): Boolean =
    Seq("NotoSerifCJK", "NotoEmoji", "NotoSansSymbols2", "NotoSerif/").exists(font.contains)

  /** `markBearing`: where the stubbed U+0301 draws its ink relative to its pen — at or right of it (a mark cut to be
    * placed by anchor, as JetBrains Mono's is) or left of it (an overstriking mark, as Latin Modern's is). */
  private class T(markBearing: Double = 1.0) extends HeadlessTypesetter:
    val strings = ListBuffer.empty[(String, Double)]
    val glyphs  = ListBuffer.empty[(Int, Double)]

    override def glyphIndex(font: RenderFont, c: Int): Int = if inFace(font, c) then c else 0

    // A render font is its file and its size, and advances go with the size: those above are at 10 points.
    override def makeFont(font: FontFace, size: Double): RenderFont = s"$font@$size"
    private def sizeOf(font: String): Double                        = font.substring(font.lastIndexOf('@') + 1).toDouble

    /** The size each string of `strings` was drawn at. */
    val sizes           = ListBuffer.empty[Double]
    private var current = ""

    override def setFont(font: RenderFont): Unit = current = font

    private def advance(font: String, c: Int): Double =
      (if UnicodeWidth.joinsPrevious(c) then 0 else if wideFace(font) then 10 else 6) * sizeOf(font) / 10

    override def getTextExtents(text: String, font: RenderFont): TextExtents =
      val w = CharBox.codepoints(text).map(advance(font, _)).sum
      TextExtents(0, -8, w, 10, w, 0)

    override def glyphExtents(font: RenderFont, glyph: Int): TextExtents =
      if glyph == 0x301 then TextExtents(markBearing, -9, 3, 2, 0, 0)
      else
        val w = advance(font, glyph)
        TextExtents(0, -8, w, 10, w, 0)

    override def drawString(text: String, x: Double, y: Double): Unit =
      strings += ((text, x))
      sizes += sizeOf(current)
    override def drawGlyph(font: RenderFont, glyph: Int, x: Double, y: Double): Unit = glyphs += ((glyph, x))

  private def segs(t: T, s: String, f: Font): Seq[(String, String)] =
    t.coverageSegments(s, f).toSeq.map((text, font) => (text, font.typeface))

  private def jet(t: T): Font  = t.makeFont("jetbrains", 10, Set.empty)
  private def mono(t: T): Font = t.makeFont("lmroman", 10, Set("mono")) // monospaced by its role

  "the chain" - {
    "runs New Computer Modern, the math face, the pictographs, Noto Serif, the CJK faces and the emoji face" in {
      new T().fallbackChain shouldBe Seq("newcm", "lmmath", "chess", "noto", "cjksc", "cjkjp", "cjkkr", "emoji")
    }

    "holds only the core faces on a bare installation" in {
      val t = new HeadlessTypesetter(catalogue = false)
      t.fallbackChain shouldBe Seq("newcm", "lmmath")
      t.emojiFallbackTypeface shouldBe None
      t.cjkFallbackTypefaces shouldBe Nil
      t.textFallbackTypeface shouldBe None
    }

    "reaches Han and kana in the first CJK face" in {
      val t = new T
      segs(t, "a" + Ri + Hon + "b", jet(t)) shouldBe Seq(("a", "jetbrains"), (Ri + Hon, "cjksc"), ("b", "jetbrains"))
    }

    "reaches Hangul in the Korean face" in {
      val t = new T
      segs(t, Han, jet(t)) shouldBe Seq((Han, "cjkkr"))
    }

    "reaches U+FFFD in the text face" in {
      val t = new T
      segs(t, "caf" + Repl, jet(t)) shouldBe Seq(("caf", "jetbrains"), (Repl, "noto"))
    }

    "sets an emoji from the emoji face" in {
      val t = new T
      segs(t, Grin, jet(t)) shouldBe Seq((Grin, "emoji"))
    }

    "takes an emoji the pictograph face also has from the emoji face, so all emoji share one design" in {
      val t = new T
      segs(t, Laptop, jet(t)) shouldBe Seq((Laptop, "emoji"))
    }

    "leaves a text-default symbol to the pictograph face" in {
      val t = new T
      segs(t, Heart, jet(t)) shouldBe Seq((Heart, "chess"))
      segs(t, Check, jet(t)) shouldBe Seq((Check, "chess"))
    }

    "takes a text-default symbol followed by U+FE0F from the emoji face, selector and all" in {
      val t = new T
      segs(t, Heart + VS16, jet(t)) shouldBe Seq((Heart + VS16, "emoji"))
    }

    "drops a variation selector no face of its cluster has" in {
      val t = new T
      segs(t, "x" + VS15 + "y", jet(t)) shouldBe Seq(("xy", "jetbrains"))
    }

    "keeps a combining mark in its base's face" in {
      val t = new T
      segs(t, Ri + Acute, jet(t)) shouldBe Seq((Ri + Acute, "cjksc"))
    }

    "warns about a character no face of the chain has, and sets it from the run's own face" in {
      val t      = new T
      val warned = ListBuffer.empty[String]
      t.warningSink = warned += _
      segs(t, "a" + LinB, jet(t)) shouldBe Seq(("a" + LinB, "jetbrains"))
      warned.size shouldBe 1
      warned.head should startWith("Missing character: There is no " + LinB + " (U+10000) in font jetbrains")
    }
  }

  "cells in a monospaced run" - {
    def width(t: T, s: String, f: Font): Double = new CharBox(t, s, f, Color("black")).width

    "a Han character takes two cells of the face's advance" in {
      val t = new T
      width(t, "a" + Ri + "b", mono(t)) shouldBe 24.0
    }

    "an emoji takes two cells, an emoji-presented symbol two, a text-presented one one" in {
      val t = new T
      width(t, Grin, mono(t)) shouldBe 12.0
      width(t, Heart + VS16, mono(t)) shouldBe 12.0
      width(t, Heart, mono(t)) shouldBe 6.0
    }

    "any other fallback character takes one cell, not its own advance" in {
      val t = new T
      width(t, "a" + Check, mono(t)) shouldBe 12.0
      width(t, "a" + Repl, mono(t)) shouldBe 12.0
    }

    "a run of wide characters is a whole number of cells, so it lines up with ASCII" in {
      val t = new T
      width(t, Ri + Hon + cp(0x8a9e) + "|", mono(t)) shouldBe width(t, "abcdef|", mono(t))
      width(t, Grin + Grin + Grin + "|", mono(t)) shouldBe width(t, "abcdef|", mono(t))
    }

    "the glyph is centred in its cells" in {
      val t = new T
      new CharBox(t, "a" + Ri + "b", mono(t), Color("black")).draw(t, 0, 0)
      t.strings.toList shouldBe List(("a", 0.0), (Ri, 7.0), ("b", 18.0))
    }

    "a glyph wider than its cell is set smaller to fit it, and prints over neither neighbour" in {
      val t = new T
      new CharBox(t, "Q" + Check + "x", mono(t), Color("black")).draw(t, 0, 0)
      t.strings.toList shouldBe List(("Q", 0.0), (Check, 6.0), ("x", 12.0))
      t.sizes.toList shouldBe List(10.0, 6.0, 10.0) // 10 wide into a cell of 6
    }

    // A face that draws U+2460 `ink` of an em wide from `bearing`, whatever its advance of half an em says.
    def circled(bearing: Double, ink: Double): (T, CharBox) =
      val One = cp(0x2460)
      val t = new T:
        override def glyphIndex(font: RenderFont, g: Int): Int =
          if g == 0x2460 && !font.contains("NotoSansSymbols2") then 0 else super.glyphIndex(font, g)
        override def getTextExtents(text: String, font: RenderFont): TextExtents =
          val e = super.getTextExtents(text, font)
          if text != One then e
          else
            val size = e.xAdvance // the stub's advance in this face is one em
            TextExtents(bearing * size, -8, ink * size, 10, size / 2, 0)
      val box = new CharBox(t, One, mono(t), Color("black"))
      box.draw(t, 0, 0)
      (t, box)

    "a glyph whose ink is wider than its cell is fitted by its ink, though its advance is narrow" in {
      val (t, box) = circled(-0.25, 1.0)
      box.width shouldBe 6.0
      t.sizes.toList shouldBe List(6.0)
      box.inkLeft shouldBe 0.0 +- 0.001
      box.inkRight shouldBe 6.0 +- 0.001
    }

    "ink that leans out of its cell on one side is moved into it" in {
      for bearing <- Seq(-0.4, 0.0) do
        withClue(s"$bearing: ") {
          val (t, box) = circled(bearing, 0.5)
          t.sizes.toList shouldBe List(10.0)
          box.inkLeft should be >= -0.001
          box.inkRight should be <= 6.001
        }
    }

    "a glyph that fits its cells keeps its size" in {
      val t = new T
      new CharBox(t, Ri + Grin, mono(t), Color("black")).draw(t, 0, 0)
      t.sizes.toList shouldBe List(10.0, 10.0)
    }

    "a mark on a fitted character is made smaller with it" in {
      val t   = new T(markBearing = -4.0)
      val box = new CharBox(t, Check + Acute, mono(t), Color("black"))
      box.draw(t, 0, 0)
      box.width shouldBe 6.0
      t.strings.toList shouldBe List((Check + Acute, 0.0))
      t.sizes.toList shouldBe List(6.0)
    }

    "a box-drawing, block or bracket-piece character keeps its size, so it still joins those around it" in {
      for c <- Seq(0x2500, 0x2502, 0x253c, 0x2588, 0x259f, 0x239b, 0x23a8, 0x23ae) do
        withClue(f"U+$c%04X: ") {
          val t = new T:
            override def glyphIndex(font: RenderFont, g: Int): Int =
              if g == c && !font.contains("NotoSansSymbols2") then 0 else super.glyphIndex(font, g)
          val box = new CharBox(t, cp(c), mono(t), Color("black"))
          box.draw(t, 0, 0)
          box.width shouldBe 6.0
          t.sizes.toList shouldBe List(10.0)
        }
    }

    "outside a monospaced run a fallback glyph keeps its size" in {
      val t = new T
      new CharBox(t, "a" + Check, t.makeFont("lmroman", 10, Set.empty), Color("black")).draw(t, 0, 0)
      t.sizes.toList shouldBe List(10.0, 10.0)
    }

    "outside a monospaced run a fallback glyph keeps its own advance" in {
      val t = new T
      width(t, "a" + Ri, t.makeFont("lmroman", 10, Set.empty)) shouldBe 16.0
    }
  }

  "combining marks" - {
    "a mark cut for anchor placement sits on its base and takes no cell" in {
      val t   = new T(markBearing = 1.0)
      val box = new CharBox(t, "cafe" + Acute, mono(t), Color("black"))
      box.width shouldBe 24.0
      box.draw(t, 0, 0)
      // over the e, whose advance is 18..24: centred, its ink (1 to 4 right of its pen) spans 19.5..22.5
      t.glyphs.toList.find(_._1 == 0x301).map(_._2) shouldBe Some(18.5)
    }

    "it does so in running text too" in {
      val t = new T(markBearing = 1.0)
      new CharBox(t, "cafe" + Acute, t.makeFont("lmroman", 10, Set.empty), Color("black")).width shouldBe 24.0
    }

    "a mark cut to overstrike is drawn as the face draws it, with the string" in {
      val t   = new T(markBearing = -4.0)
      val box = new CharBox(t, "cafe" + Acute, mono(t), Color("black"))
      box.width shouldBe 24.0
      box.draw(t, 0, 0)
      t.glyphs shouldBe empty
      t.strings.toList shouldBe List(("cafe" + Acute, 0.0))
    }

    "a mark on a wide fallback character stays in its cluster's two cells" in {
      val t = new T
      new CharBox(t, Ri + Acute + "x", mono(t), Color("black")).width shouldBe 18.0
    }
  }

  "listings warn about a missing character exactly as running text does" - {
    def warnings(src: String): List[String] =
      val t       = new T
      val warned  = ListBuffer.empty[String]
      t.warningSink = warned += _
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      proc.process(src)
      t.end()
      warned.toList

    def file(content: String, suffix: String = ".txt"): String =
      val p = Files.createTempFile("texish-unicode-", suffix)
      Files.write(p, content.getBytes(StandardCharsets.UTF_8))
      p.toString

    "verbatim" in {
      val w = warnings("\\set verbatimfont {jetbrains}\n\\begin{verbatim}\nx " + LinB + " y\n\\end{verbatim}\n")
      w.map(_.takeWhile(_ != ' ')) shouldBe List("Missing")
      w.head should include("(U+10000) in font jetbrains")
    }

    "\\verbatimfile" in {
      val w = warnings("\\set verbatimfont {jetbrains}\n\\verbatimfile{" + file("a " + LinB + "\n") + "}\n")
      w.size shouldBe 1
      w.head should include("(U+10000) in font jetbrains")
    }

    "\\codefile" in {
      val w = warnings("\\codefile{" + file("b = '" + cp(0x10001) + "'\n", ".py") + "}\n")
      w.size shouldBe 1
      w.head should include("(U+10001) in font jetbrains")
    }

    "\\mono and running text" in {
      val w = warnings("\\set monofont {jetbrains}\nText " + cp(0x10002) + " and \\mono{" + cp(0x10002) + "}\n\n")
      w.size shouldBe 2
      w.head should include("(U+10002) in font lmroman")
      w(1) should include("(U+10002) in font jetbrains")
    }

    "and a listing of CJK, emoji and U+FFFD warns about nothing" in {
      warnings(
        "\\set verbatimfont {jetbrains}\n\\begin{verbatim}\n" + Ri + Hon + " " + Grin + " " + Repl + " e" + Acute +
          "\n\\end{verbatim}\n",
      ) shouldBe Nil
    }
  }

  "UnicodeWidth" - {
    "classes Han, kana, Hangul, fullwidth forms and emoji as wide" in {
      Seq(0x65e5, 0x3042, 0x30ab, 0xac00, 0xff21, 0x1f600, 0x1f469, 0x1f4bb, 0x231a, 0x20000)
        .foreach(c => withClue(f"U+$c%04X: ")(UnicodeWidth.isWide(c) shouldBe true))
    }

    "and Latin, the euro, arrows, check marks, the replacement character and text-default symbols as narrow" in {
      Seq('a'.toInt, 0xe9, 0x20ac, 0x2192, 0x2713, 0xfffd, 0x2764, 0x3a9, 0xff61)
        .foreach(c => withClue(f"U+$c%04X: ")(UnicodeWidth.isWide(c) shouldBe false))
    }

    "gives a mark and a selector no cell" in {
      UnicodeWidth.cells(0x301) shouldBe 0
      UnicodeWidth.cells(0xfe0f) shouldBe 0
      CharBox.cellsOf(Heart + VS16) shouldBe 2
      CharBox.cellsOf(Heart) shouldBe 1
      CharBox.cellsOf("e" + Acute) shouldBe 1
    }

    "cuts a string into clusters of a character and what joins it" in {
      CharBox.clusters("e" + Acute + Ri + Heart + VS16).toSeq shouldBe Seq("e" + Acute, Ri, Heart + VS16)
    }
  }

end UnicodeFallbackTests
