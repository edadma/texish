package io.github.edadma.texish

import java.nio.file.{Files, Paths}

import io.github.edadma.texish.opentype.{Gsub, OtfFont}
import io.github.edadma.texish.parser.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer

/** Small capitals set in the bundled faces. A face with a small-caps cut (Latin Modern, Alegreya SC) sets them from
  * the cut; one with `smcp` (EB Garamond) through the feature; one with neither (Noto Serif) sets ordinary letters
  * and says so. `\allsmallcaps` makes the capitals small capitals too: through `c2sc` where the face has it, by
  * lowercasing into the cut where it has one, and through `smcp` after lowercasing, with a warning, where it has
  * `smcp` alone.
  */
class AllSmallcapsTests extends AnyFreeSpec with Matchers:

  private def typesetter(): Graphics2DTypesetter =
    val t = new Graphics2DTypesetter(dpi = 72)
    t.init(300, 200)
    t.loadBundledCatalogue()
    t

  private def otf(path: String) = new OtfFont(Files.readAllBytes(Paths.get(path)))

  private def glyphs(t: Typesetter, font: Font, text: String): Array[Int] =
    new CharBox(t, text, font, t.currentColor).shapedGlyphIds

  private def font(t: Typesetter, face: String, style: String*) = t.makeFont(face, 10, style.toSet)

  private def warnings(src: String): List[String] =
    val t      = typesetter()
    val warned = ListBuffer.empty[String]

    t.warningSink = warned += _
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)
    t.end()
    warned.toList

  private def smallcapsWarnings(src: String) = warnings(src).filter(w => w.contains("small capitals") || w.contains("c2sc"))

  // ─── what the bundled faces carry ──────────────────────────────────────────

  private val garamond = otf("fonts/EB_Garamond/static/EBGaramond-Regular.ttf")
  private val noto     = otf("fonts/NotoSerif/NotoSerif-Regular.ttf")

  "EB Garamond carries smcp and c2sc; Noto Serif carries neither" in {
    val gs = Gsub.fromSmallCaps(garamond.tableBytes("GSUB"), garamond.tableBytes("GDEF")).get
    gs.hasFeature("smcp") shouldBe true
    gs.hasFeature("c2sc") shouldBe true
    Gsub.fromSmallCaps(noto.tableBytes("GSUB"), noto.tableBytes("GDEF")) shouldBe None
  }

  // ─── the warning ───────────────────────────────────────────────────────────

  "small caps in a face with no small capitals warns once, naming the font and the line" in {
    val w = smallcapsWarnings("\\font noto 10 regular\n\\smallcaps{tlb} and \\smallcaps{alu}\n\nmore \\smallcaps{asid}\n")
    w.size shouldBe 1
    w.head should startWith("No small capitals in font noto: \\smallcaps sets lowercase")
    w.head should include(" at line ")
  }

  "a bold face with no small capitals is a different font and warns for itself" in {
    val w = smallcapsWarnings("\\font noto 10 regular\n\\smallcaps{tlb}\n\n\\bold{\\smallcaps{tlb}}\n")
    w.size shouldBe 2
    w.exists(_.contains("font noto (bold)")) shouldBe true
  }

  "no warning where the face has a small-caps cut or smcp" in {
    smallcapsWarnings("\\font lmroman 10 regular\n\\smallcaps{tlb ASID}\n") shouldBe Nil
    smallcapsWarnings("\\font alegreya 10 regular\n\\smallcaps{tlb ASID}\n") shouldBe Nil
    smallcapsWarnings("\\font ebgaramond 10 regular\n\\smallcaps{tlb ASID}\n") shouldBe Nil
    smallcapsWarnings("\\font ebgaramond 10 regular\n\\allsmallcaps{tlb ASID}\n") shouldBe Nil
  }

  "no warning when small caps are not asked for" in {
    smallcapsWarnings("\\font noto 10 regular\ntlb ASID\n") shouldBe Nil
  }

  "the warning appears under \\scshape and \\allsmallcaps as well" in {
    smallcapsWarnings("\\font noto 10 regular\n\\scshape tlb\n").size shouldBe 1
    val w = smallcapsWarnings("\\font noto 10 regular\n\\allsmallcaps{TLB}\n")
    w.size shouldBe 1
    w.head should startWith("No small capitals in font noto: \\allsmallcaps sets ordinary letters")
  }

  "the output with no small capitals is unchanged: the ordinary letters are set" in {
    val t = typesetter()
    glyphs(t, font(t, "noto", "smallcaps"), "tlb ASID") shouldBe null
    glyphs(t, font(t, "noto", "allsmallcaps"), "TLB") shouldBe null
  }

  // ─── \smallcaps (smcp): lowercase only ─────────────────────────────────────

  "\\smallcaps leaves capitals as capitals and turns lowercase into small capitals" in {
    val t  = typesetter()
    val f  = font(t, "ebgaramond", "smallcaps")
    val rf = f.renderFont.asInstanceOf[t.RenderFont]
    val g  = glyphs(t, f, "aA")
    g(0) should not equal t.glyphIndex(rf, 'a')
    g(1) shouldBe t.glyphIndex(rf, 'A')
  }

  // ─── \allsmallcaps with c2sc ───────────────────────────────────────────────

  // The ink height of a glyph: a small capital stands at about the x-height, well under a full capital.
  private def inkHeight(t: Typesetter, f: Font, g: Int): Double =
    t.glyphExtents(f.renderFont.asInstanceOf[t.RenderFont], g).height

  private def assertSmallCapitals(t: Typesetter, face: String, style: Seq[String]): Unit =
    val f  = font(t, face, (style :+ "allsmallcaps")*)
    val rf = f.renderFont.asInstanceOf[t.RenderFont]
    val g  = glyphs(t, f, "TLB")
    g should not be null
    for (c, i) <- "TLB".zipWithIndex do
      g(i) should not equal t.glyphIndex(rf, c.toInt)
      g(i) should not equal t.glyphIndex(rf, c.toLower.toInt)
      inkHeight(t, f, g(i)) should be < (0.85 * inkHeight(t, f, t.glyphIndex(rf, c.toInt)))
      inkHeight(t, f, g(i)) shouldBe inkHeight(t, f, glyphs(t, f, c.toLower.toString)(0)) +- 0.3

  "\\allsmallcaps sets capitals as small-capital glyphs, not the capital glyphs" in {
    val t  = typesetter()
    val f  = font(t, "ebgaramond", "allsmallcaps")
    val rf = f.renderFont.asInstanceOf[t.RenderFont]
    val g  = glyphs(t, f, "ASID")
    for (c, i) <- "ASID".zipWithIndex do
      g(i) should not equal t.glyphIndex(rf, c.toInt)
      g(i) should not equal t.glyphIndex(rf, c.toLower.toInt)
    assertSmallCapitals(t, "ebgaramond", Nil)
  }

  "mixed-case input: every letter becomes a small capital whatever its case" in {
    val t  = typesetter()
    val f  = font(t, "ebgaramond", "allsmallcaps")
    val rf = f.renderFont.asInstanceOf[t.RenderFont]
    val g  = glyphs(t, f, "TlB")
    g.length shouldBe 3
    for (c, i) <- "TlB".zipWithIndex do
      g(i) should not equal t.glyphIndex(rf, c.toInt)
      inkHeight(t, f, g(i)) should be < (0.85 * inkHeight(t, f, t.glyphIndex(rf, 'T')))
  }

  "digits and punctuation set exactly as \\smallcaps sets them, whatever surrounds them" in {
    val t   = typesetter()
    val all = font(t, "ebgaramond", "allsmallcaps")
    val sc  = font(t, "ebgaramond", "smallcaps")
    glyphs(t, all, "A1,(2)").drop(1).toSeq shouldBe glyphs(t, sc, "A1,(2)").drop(1).toSeq
    glyphs(t, all, "A .;-").drop(1).toSeq shouldBe glyphs(t, sc, "A .;-").drop(1).toSeq
    glyphs(t, all, "1234567890").toSeq shouldBe glyphs(t, sc, "1234567890").toSeq
  }

  "\\allsmallcaps inside \\bold sets small capitals when the bold face has c2sc" in {
    val t = typesetter()
    font(t, "ebgaramond", "bold", "allsmallcaps").style should contain("bold")
    assertSmallCapitals(t, "ebgaramond", Seq("bold"))
    smallcapsWarnings("\\font ebgaramond 10 regular\n\\bold{\\allsmallcaps{TLB}}\n") shouldBe Nil
  }

  "\\allsmallcaps inside \\italic sets small capitals when the italic face has c2sc" in {
    val t = typesetter()
    assertSmallCapitals(t, "ebgaramond", Seq("italic"))
    smallcapsWarnings("\\font ebgaramond 10 regular\n\\italic{\\allsmallcaps{TLB}}\n") shouldBe Nil
  }

  "\\allsmallcaps is cleared by \\nosmallcaps, \\upshape and \\normalfont" in {
    val t = typesetter()
    t.setStyle("allsmallcaps")
    t.currentFont.style should contain("allsmallcaps")
    t.nosmallcaps()
    t.currentFont.style should not contain "allsmallcaps"
    t.allsmallcaps()
    t.removeStyle("smallcaps", "allsmallcaps")
    t.currentFont.allSmallcaps shouldBe false
  }

  "\\smallcaps replaces \\allsmallcaps and the reverse: they share the caps axis" in {
    val t = typesetter()
    t.allsmallcaps()
    t.smallcaps()
    t.currentFont.allSmallcaps shouldBe false
    t.currentFont.style should contain("smallcaps")
    t.allsmallcaps()
    t.currentFont.style should not contain "smallcaps"
  }

  // ─── \allsmallcaps in a real small-caps cut ────────────────────────────────

  "in a small-caps cut the capitals are set from the cut's lowercase slots" in {
    val t       = typesetter()
    val f       = font(t, "lmroman", "allsmallcaps")
    f.syntheticSmallcaps shouldBe false
    val plain   = font(t, "lmroman", "smallcaps")
    def w(fnt: Font, s: String) = new CharBox(t, s, fnt, t.currentColor).width
    w(f, "ASID") shouldBe w(plain, "asid") +- 1e-9
    w(f, "ASID") should be < w(plain, "ASID")
    w(f, "TlB") shouldBe w(plain, "tlb") +- 1e-9
    new CharBox(t, "ASID", f, t.currentColor).text shouldBe "ASID"
  }

  "in Alegreya SC the capitals are likewise lowercased into the cut" in {
    val t = typesetter()
    val f = font(t, "alegreya", "allsmallcaps")
    f.syntheticSmallcaps shouldBe false
    val plain = font(t, "alegreya", "smallcaps")
    def w(fnt: Font, s: String) = new CharBox(t, s, fnt, t.currentColor).width
    w(f, "ASID") shouldBe w(plain, "asid") +- 1e-9
    w(f, "A1,") shouldBe w(plain, "a1,") +- 1e-9
  }

  "in a cut, \\smallcaps alone still sets capitals as full capitals" in {
    val t = typesetter()
    val f = font(t, "lmroman", "smallcaps")
    def w(s: String) = new CharBox(t, s, f, t.currentColor).width
    w("ASID") should be > w("asid")
  }

  // ─── smcp without c2sc ─────────────────────────────────────────────────────

  // Every bundled face with smcp also has c2sc, so the face without it is simulated by a typesetter that reports
  // no c2sc.
  private class NoC2sc extends Graphics2DTypesetter(dpi = 72):
    override def hasCapsToSmallcaps(shaper: Gsub): Boolean = false

  private def noC2scTypesetter(): NoC2sc =
    val t = new NoC2sc
    t.init(300, 200)
    t.loadBundledCatalogue()
    t

  "a face with smcp but no c2sc lowercases capitals through smcp" in {
    val t = noC2scTypesetter()
    val f = font(t, "ebgaramond", "allsmallcaps")
    glyphs(t, f, "TlB").toSeq shouldBe glyphs(t, font(t, "ebgaramond", "smallcaps"), "tlb").toSeq
    glyphs(t, f, "A1,").toSeq shouldBe glyphs(t, font(t, "ebgaramond", "smallcaps"), "a1,").toSeq
  }

  "a face with smcp but no c2sc warns once, naming the font, and still sets small capitals" in {
    val t      = noC2scTypesetter()
    val warned = ListBuffer.empty[String]
    t.warningSink = warned += _
    val f = font(t, "ebgaramond", "allsmallcaps")
    glyphs(t, f, "TLB") should not be null
    glyphs(t, f, "ASID") should not be null
    warned.size shouldBe 1
    warned.head should startWith("No c2sc feature in font ebgaramond: \\allsmallcaps lowercases capitals")
  }

  // ─── the index key ─────────────────────────────────────────────────────────

  "an index key takes the source letters: \\allsmallcaps{TLB} keys as TLB" in {
    IndexBuilder.plain("\\allsmallcaps{TLB}") shouldBe "TLB"
    IndexBuilder.plain("\\smallcaps{TLB}") shouldBe "TLB"
    IndexBuilder.parse("\\allsmallcaps{TLB}").levels.map(_.key) shouldBe IndexBuilder.parse("TLB").levels.map(_.key)
  }
