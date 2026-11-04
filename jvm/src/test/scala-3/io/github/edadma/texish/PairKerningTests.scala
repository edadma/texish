package io.github.edadma.texish

import java.awt.image.BufferedImage
import java.io.ByteArrayOutputStream
import java.nio.file.{Files, Paths}

import io.github.edadma.texish.opentype.{OtfFont, PairKerning}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Pair kerning: the font's own kerns between adjacent glyphs of a text run, in the measured width and in the
  * drawing. The reference figures are pdfTeX's, setting the same face (Latin Modern, `ec-lmr10`) at 10pt:
  * `\hbox{AV}` is 13.88887pt where A and V are 7.5pt each, a kern of −1.11113pt. */
class PairKerningTests extends AnyFreeSpec with Matchers:

  // ─── the table reader ──────────────────────────────────────────────────────

  private val lm   = new OtfFont(Files.readAllBytes(Paths.get("fonts/LatinModernRoman/lmroman10-regular.otf")))
  private val lmPk = PairKerning.from(lm.tableBytes("GPOS"), lm.tableBytes("kern"), lm.unitsPerEm).get

  private def g(c: Char): Int = lm.glyphIndex(c.toInt)

  "Latin Modern's GPOS kern feature gives A–V the font's kern of −111 units" in {
    lmPk.unitsPerEm shouldBe 1000
    lmPk.pair(g('A'), g('V')).first shouldBe -111
    lmPk.pair(g('V'), g('A')).first shouldBe -111
  }

  "a pair the font does not kern is zero" in {
    lmPk.pair(g('H'), g('H')).first shouldBe 0
    lmPk.adjustments(Array(g('H'), g('I'), g('H'))) shouldBe null
  }

  "adjustments place each kern after the first glyph of its pair" in {
    val adj = lmPk.adjustments(Array(g('A'), g('V'), g('H')))
    adj.toSeq shouldBe Seq(-111, 0, 0)
  }

  // A minimal GPOS: script `latn` whose default language system turns on one `kern` feature over the given
  // lookups, each a list of pair-adjustment subtables (raw bytes, laid out after one another).
  private def gpos(lookups: Seq[Seq[Array[Byte]]], featureTag: String = "kern"): Array[Byte] =
    val out                     = new ByteArrayOutputStream
    def u16(v: Int): Unit       = { out.write((v >> 8) & 0xff); out.write(v & 0xff) }
    def tag(s: String): Unit    = s.foreach(c => out.write(c.toInt))
    // header 10 | ScriptList 12 | Script 4 | LangSys 8 | FeatureList 8 | Feature 4+2n
    val scriptList  = 10
    val script      = scriptList + 8
    val langSys     = script + 4
    val featureList = langSys + 8
    val feature     = featureList + 8
    val lookupList  = feature + 4 + 2 * lookups.length
    u16(1); u16(0); u16(scriptList); u16(featureList); u16(lookupList)
    u16(1); tag("latn"); u16(script - scriptList)
    u16(langSys - script); u16(0)
    u16(0); u16(0xffff); u16(1); u16(0)
    u16(1); tag(featureTag); u16(feature - featureList)
    u16(0); u16(lookups.length); lookups.indices.foreach(u16)
    // LookupList, then each Lookup followed by its subtables
    u16(lookups.length)
    var at      = lookupList + 2 + 2 * lookups.length
    val lookOff = lookups.map { subs =>
      val o = at
      at += 6 + 2 * subs.length + subs.map(_.length).sum
      o
    }
    lookOff.foreach(o => u16(o - lookupList))
    for subs <- lookups do
      u16(2); u16(0); u16(subs.length)
      var so = 6 + 2 * subs.length
      for s <- subs do { u16(so); so += s.length }
      subs.foreach(s => out.write(s))
    out.toByteArray

  private def bytes(vs: Int*): Array[Byte] = vs.flatMap(v => Seq(((v >> 8) & 0xff).toByte, (v & 0xff).toByte)).toArray

  // PairPos format 1 over glyph `first`, valueFormat1 = XAdvance: one PairSet of (second, value) records.
  private def glyphPairs(first: Int, pairs: (Int, Int)*): Array[Byte] =
    val coverageOff = 12
    val setOff      = coverageOff + 6
    bytes(1, coverageOff, 0x0004, 0, 1, setOff) ++ bytes(1, 1, first) ++
      bytes(pairs.length) ++ bytes(pairs.flatMap((s, v) => Seq(s, v))*)

  // PairPos format 2 over glyph `first` (class 1 in ClassDef1), with second glyphs `seconds` in class 1 of
  // ClassDef2, kerned by `value`; every other pair through this subtable is zero.
  private def classPairs(first: Int, seconds: Seq[Int], value: Int): Array[Byte] =
    val head        = 16 + 4 * 2 // header + 2×2 class matrix of XAdvance
    val coverageOff = head
    val class1Off   = coverageOff + 6
    val class2Off   = class1Off + 10
    bytes(2, coverageOff, 0x0004, 0, class1Off, class2Off, 2, 2) ++ bytes(0, 0, 0, value) ++
      bytes(1, 1, first) ++ bytes(2, 1, first, first, 1) ++
      bytes(2, seconds.length) ++ bytes(seconds.flatMap(s => Seq(s, s, 1))*)

  "a class-pair subtable kerns every second glyph of the class by the matrix value" in {
    val pk = PairKerning.from(Some(gpos(Seq(Seq(classPairs(5, Seq(7, 9), -80))))), None, 1000).get
    pk.pair(5, 7).first shouldBe -80
    pk.pair(5, 9).first shouldBe -80
    pk.pair(5, 8).first shouldBe 0 // class 0 of the second glyph
    pk.pair(6, 7).first shouldBe 0 // first glyph not covered
  }

  "within a lookup the first subtable that applies wins: a glyph-pair exception before a class kern" in {
    val pk =
      PairKerning.from(Some(gpos(Seq(Seq(glyphPairs(5, 7 -> -20), classPairs(5, Seq(7, 9), -80))))), None, 1000).get
    pk.pair(5, 7).first shouldBe -20 // the exception
    pk.pair(5, 9).first shouldBe -80 // not listed in the first subtable, so the class subtable applies
  }

  "separate lookups add up" in {
    val pk = PairKerning.from(Some(gpos(Seq(Seq(glyphPairs(5, 7 -> -20)), Seq(glyphPairs(5, 7 -> -5))))), None, 1000)
    pk.get.pair(5, 7).first shouldBe -25
  }

  "lookups that only another feature names are not kerning" in {
    PairKerning.from(Some(gpos(Seq(Seq(glyphPairs(5, 7 -> -20))), featureTag = "cpsp")), None, 1000) shouldBe None
  }

  // A Microsoft-layout `kern` table: version 0 with one horizontal format-0 subtable of the given pairs.
  private def kernTable(pairs: (Int, Int, Int)*): Array[Byte] =
    val sub = bytes(pairs.length, 0, 0, 0) ++ bytes(pairs.flatMap((l, r, v) => Seq(l, r, v))*)
    bytes(0, 1) ++ bytes(0, 6 + sub.length, 0x0001) ++ sub

  "a face with no GPOS kern feature falls back to its legacy kern table" in {
    val pk = PairKerning.from(None, Some(kernTable((3, 4, -60))), 2048).get
    pk.unitsPerEm shouldBe 2048
    pk.pair(3, 4).first shouldBe -60
    pk.pair(4, 3).first shouldBe 0
  }

  "a GPOS kern feature is preferred to the legacy kern table" in {
    val pk = PairKerning.from(Some(gpos(Seq(Seq(glyphPairs(3, 4 -> -10))))), Some(kernTable((3, 4, -60))), 1000)
    pk.get.pair(3, 4).first shouldBe -10
  }

  "a font with neither kerns nothing" in {
    PairKerning.from(None, None, 1000) shouldBe None
  }

  // ─── the text run (Graphics2D backend) ─────────────────────────────────────

  private def typesetter(): Graphics2DTypesetter =
    val t = new Graphics2DTypesetter(dpi = 72)
    t.init(200, 100)
    t

  "a run's width includes the font's kern: AV is A + V − 1.11113pt, as pdfTeX sets it" in {
    val t  = typesetter()
    val av = new CharBox(t, "AV").width
    av shouldBe (new CharBox(t, "A").width + new CharBox(t, "V").width - 1.111) +- 0.01
    av shouldBe 13.88887 +- 0.01
  }

  "the reference words measure what pdfTeX measures in the same face" in {
    val t = typesetter()
    new CharBox(t, "AVAVAV").width shouldBe 39.44435 +- 0.02
    new CharBox(t, "Tomorrow").width shouldBe 44.4992 +- 0.02
    new CharBox(t, "WAVE").width shouldBe 29.86122 +- 0.02
    new CharBox(t, "Yo.").width shouldBe 14.44441 +- 0.02
  }

  "a run with no kerned pair measures exactly its advances" in {
    val t = typesetter()
    new CharBox(t, "HIH").width shouldBe (new CharBox(t, "H").width * 2 + new CharBox(t, "I").width) +- 1e-9
  }

  "a real small-caps cut kerns like any other face: Latin Modern's caps AV" in {
    val t  = typesetter()
    val sc = t.makeFont("lmroman", 10, Set("smallcaps"))
    sc.syntheticSmallcaps shouldBe false
    def w(s: String) = new CharBox(t, s, sc, t.currentColor).width
    w("AV") should be < (w("A") + w("V") - 1.0)
  }

  "synthesized small capitals are kerned after substitution, by the font's kerns for the glyphs as substituted" in {
    // EB Garamond has no small-caps file, so its small capitals come from `smcp` on the roman. Capitals pass
    // through the feature unchanged and keep their kerns; the small-capital glyphs carry none of their own in
    // this face (checked against the font's GPOS with fontTools), so "av" sets at its bare advances.
    val t = typesetter()
    t.loadBundledCatalogue()
    val sc = t.makeFont("ebgaramond", 10, Set("smallcaps"))
    sc.syntheticSmallcaps shouldBe true
    val rf = sc.renderFont.asInstanceOf[t.RenderFont]
    val pk = t.pairKerning(rf).get
    pk.pair(t.glyphIndex(rf, 'A'.toInt), t.glyphIndex(rf, 'V'.toInt)).first shouldBe -140
    def w(s: String) = new CharBox(t, s, sc, t.currentColor).width
    w("AV") shouldBe (w("A") + w("V") - 1.4) +- 1e-6
    w("av") shouldBe (w("a") + w("v")) +- 1e-6
  }

  "nothing kerns across a change of font: an italic V after a roman A keeps both full advances" in {
    val t      = typesetter()
    val roman  = t.currentFont
    val italic = t.makeFont("lmroman", roman.size, Set("italic"))
    val a      = new CharBox(t, "A", roman, t.currentColor)
    val v      = new CharBox(t, "V", italic, t.currentColor)
    val hb     = new HBoxBuilder(t)
    hb add a
    hb add v
    hb.result.width shouldBe (a.width + v.width) +- 1e-9
  }

  "nothing kerns across a space" in {
    val t  = typesetter()
    val hb = new HBoxBuilder(t)
    hb add new CharBox(t, "A")
    hb add new CharBox(t, " ")
    hb add new CharBox(t, "V")
    val glue = t.getGlue("spaceskip").width
    hb.result.width shouldBe (new CharBox(t, "A").width + glue + new CharBox(t, "V").width) +- 1e-9
  }

  "a word split at a hyphenation point sets, unbroken, exactly as the whole word" in {
    val t     = typesetter()
    val whole = new CharBox(t, "AVAV")
    val left  = whole.newCharBoxBefore("AV", "AV")
    left.trailingKern shouldBe -1.111 +- 0.01 // V–A, the pair the break point falls inside
    (left.width + whole.newCharBox("AV").width) shouldBe whole.width +- 1e-9
    // Pdftex: Tomor- 31.97165, Tomor 28.63832: the hyphen kerns nothing against r here, but is set in the run.
    whole.newCharBox("Tomor-").width shouldBe 31.97165 +- 0.02
  }

  // A horizontal list built the way a paragraph builds one, with its boxes readable.
  private class Collecting(t0: Typesetter) extends HBoxBuilder(t0):
    def contents: Seq[Box] = boxes.toSeq

  private def texts(line: Seq[Box]): Seq[String] = line.collect { case c: CharBox => c.text }

  "an automatic hyphenation point inside a kerned pair, not taken, keeps the pair's kern" in {
    // en-us hyphenates "provable" as prov-able, between v and a, which Latin Modern kerns by −0.0556em.
    val t = typesetter()
    Hyphenation.enableEmbedded("en-us") shouldBe true
    t.language = Some("en-us")
    val whole = t.charBox("provable")
    val items = KnuthPlass.buildItems(Seq(whole), 50, Some("en-us"))
    val pieces = items.collect { case KnuthPlass.Item.BoxItem(b: CharBox, _) => b }
    pieces.map(_.text) shouldBe Seq("prov", "able")
    pieces.head.trailingKern shouldBe -0.556 +- 0.01
    val Some(lines) = KnuthPlass.breakParagraph(Seq(whole), 200, t): @unchecked
    lines.length shouldBe 1
    lines.head.map(_.width).sum shouldBe whole.width +- 1e-9
  }

  "an explicit \\- inside a kerned pair, not taken, sets the pair exactly as if it were not there" in {
    val t  = typesetter()
    val hb = new Collecting(t)
    hb add new CharBox(t, "A")
    hb add new DiscretionaryBox(Seq(new CharBox(t, "-")), Nil, Nil)
    hb add new CharBox(t, "V")
    val av = new CharBox(t, "AV").width
    hb.result.width shouldBe av +- 1e-9 // in a box, where nothing breaks
    val Some(lines) = KnuthPlass.breakParagraph(hb.contents, 200, t): @unchecked
    lines.length shouldBe 1
    lines.head.map(_.width).sum shouldBe av +- 1e-9 // in a paragraph, where the break was not taken
  }

  "a no-break text in a discretionary kerns with the letters on both sides" in {
    val t  = typesetter()
    val hb = new Collecting(t)
    hb add new CharBox(t, "A")
    hb add new DiscretionaryBox(Seq(new CharBox(t, "-")), Nil, Seq(new CharBox(t, "V")))
    hb add new CharBox(t, "A")
    hb.result.width shouldBe new CharBox(t, "AVA").width +- 1e-9
  }

  "an explicit \\- that IS taken ends the line with the hyphen set against the letter, and drops the pair's kern" in {
    val t  = typesetter()
    val hb = new Collecting(t)
    hb add Glue(0, 1000, 0) // stretch, so a short first line is feasible
    hb add new CharBox(t, "A")
    hb add new DiscretionaryBox(Seq(new CharBox(t, "-")), Nil, Nil)
    hb add new CharBox(t, "V")
    // "A-" fits a 12pt measure; "AV" (13.89pt) does not, so the break must be taken.
    val Some(lines) = KnuthPlass.breakParagraph(hb.contents, 12, t): @unchecked
    lines.length shouldBe 2
    texts(lines(0)) shouldBe Seq("A-")
    lines(0).collect { case h: HSpaceBox => h } shouldBe empty // the A–V kern belongs to the unbroken form
    texts(lines(1)) shouldBe Seq("V")
  }

  "the breaker's pieces of a word add up to the whole word, and each hyphen costs the kerned difference" in {
    import KnuthPlass.Item.*
    val t = typesetter()
    Hyphenation.enableEmbedded("en-us") shouldBe true
    val word  = "AVAVAVAVhyphenation"
    val whole = t.charBox(word)
    val items = KnuthPlass.buildItems(Seq(whole), 50, Some("en-us"))
    val boxes = items.collect { case BoxItem(b: CharBox, _) => b }
    boxes.length should be > 1
    boxes.map(_.text).mkString shouldBe word
    boxes.map(_.width).sum shouldBe whole.width +- 1e-9
    // Every flagged penalty follows its piece, and breaking there sets that piece with its hyphen.
    items.sliding(2).foreach {
      case Seq(BoxItem(b: CharBox, _), PenaltyItem(_, true, w, _)) =>
        (b.width + w) shouldBe whole.newCharBox(b.text + "-").width +- 1e-9
      case _ =>
    }
  }

  "the drawn ink ends where the kerned width says, not where the unkerned advances would" in {
    val t   = new Graphics2DTypesetter(dpi = 72)
    t.init(200, 40)
    val img = t.createPageTarget.asInstanceOf[BufferedImage]
    val box = new CharBox(t, "AVAVAVAVAV")
    box.draw(t, 10, 30)
    var right = -1
    for x <- 0 until img.getWidth; y <- 0 until img.getHeight do
      val p = img.getRGB(x, y)
      if (p & 0xffffff) != 0xffffff && ((p >>> 24) & 0xff) != 0 then right = right max x
    // V's right side bearing is tiny; nine kerns of −1.11pt put the unkerned ink ten points further right.
    right.toDouble shouldBe (10 + box.width) +- 2.0
  }
