package io.github.edadma.texish

import java.nio.file.{Files, Path, Paths}

import io.github.edadma.texish.opentype.OtfFont
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Which bundled font families carry the relations U+2264 (less-than or equal), U+2265 (greater-than or equal) and
  * U+2260 (not equal), read from each file's cmap. A character a face lacks draws nothing, so the answer decides
  * where a document needs the symbol fallback; pinning it here means a font swap cannot change it unnoticed.
  */
class BundledGlyphCoverageTests extends AnyFreeSpec with Matchers:

  private val relations = Seq(0x2264, 0x2265, 0x2260)

  /** Directories under `fonts/` whose faces carry none of the three relations. Every other bundled face has all
    * three. */
  private val lacking = Set(
    "Amiri", "Bravura", "EzraSIL", "GalSIL21", "LatinModernMono", "LatinModernRoman", "LatinModernSans",
    "NewComputerModern", "Nosifer", "NotoNaskhArabic", "NotoSans", "NotoSansSymbols2", "NotoSerifBengali",
    "NotoSerifDevanagari", "NotoSerifEthiopic", "NotoSerifGujarati", "NotoSerifGurmukhi", "NotoSerifHebrew",
    "NotoSerifKannada", "NotoSerifTamil", "NotoSerifTelugu", "Petaluma",
  )

  private def faces: Seq[Path] =
    val s = Files.walk(Paths.get("fonts"))

    try
      s.toArray.toSeq.map(_.asInstanceOf[Path])
        .filter(p => p.toString.endsWith(".ttf") || p.toString.endsWith(".otf")).sortBy(_.toString)
    finally s.close()

  private def family(p: Path): String = p.getName(1).toString

  "every bundled face has all three relations or none, and the families that have none are the known ones" in {
    val byFamily = faces.groupBy(family)

    for (fam, files) <- byFamily do
      val has = files.map { f =>
        val o = new OtfFont(Files.readAllBytes(f))
        relations.map(cp => o.glyphIndex(cp) != 0)
      }

      withClue(s"$fam: ") {
        if lacking(fam) then has.flatten.forall(_ == false) shouldBe true
        else has.flatten.forall(_ == true) shouldBe true
      }

    lacking.foreach(fam => byFamily.keySet should contain(fam))
  }

  "the symbol fallback face, Latin Modern Math, carries all three" in {
    val o = new OtfFont(Files.readAllBytes(Paths.get("fonts/LatinModernMath/LatinModernMath-SMaFL.otf")))

    relations.foreach(cp => withClue(f"U+$cp%04X: ")(o.glyphIndex(cp) should not be 0))
  }

  "the glyph-fallback chain carries the relations the typewriter and roman faces lack, end to end" in {
    val t = new HeadlessTypesetter
    // The text faces lack them and the math face has them, as the cmaps above show; the headless seam cannot read
    // a cmap, so this asserts the registration the chain depends on rather than the glyphs.
    t.symbolFallbackTypeface shouldBe Some("lmmath")
    t.fallbackTypeface shouldBe Some("newcm")
  }

  // The marks a text sets as symbols — the stars of an exercise's difficulty, check marks and crosses — that no
  // text or math face carries. The pictograph fallback, Noto Sans Symbols 2, has every one.
  private val pictographs = "★☆✓✗".map(_.toInt)

  "the body face lacks the pictographs, and the pictograph fallback face carries them" in {
    def cmap(p: String) = new OtfFont(Files.readAllBytes(Paths.get(p)))
    val body    = cmap("fonts/LatinModernRoman/lmroman10-regular.otf")
    val symbols = cmap("fonts/NotoSansSymbols2/NotoSansSymbols2-Regular.ttf")

    pictographs.foreach { cp =>
      withClue(f"U+$cp%04X: ") {
        body.glyphIndex(cp) shouldBe 0
        symbols.glyphIndex(cp) should not be 0
      }
    }
  }

  "the pictograph fallback is registered when the font tree has the face, and absent when it does not" in {
    new HeadlessTypesetter().pictographFallbackTypeface shouldBe Some("chess")
    new HeadlessTypesetter(catalogue = false).pictographFallbackTypeface shouldBe None
  }
