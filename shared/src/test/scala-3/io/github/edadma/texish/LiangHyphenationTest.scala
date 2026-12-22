package io.github.edadma.texish

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LiangHyphenationTest extends AnyFlatSpec with Matchers:

  // Load English patterns for real-word tests, from the bundled pattern tree — a file path rather than a
  // resource, since getResourceAsStream does not work on Native.
  lazy val englishHyphenator: LiangHyphenation =
    LiangHyphenation.fromFile("hyphenation/hyph-en-us.tex")

  "parsePattern" should "parse simple patterns" in {
    LiangHyphenation.parsePattern("hy3ph") shouldBe ("hyph", IndexedSeq(0, 0, 3, 0, 0))
  }

  it should "parse patterns with leading digit" in {
    LiangHyphenation.parsePattern("1ba") shouldBe ("ba", IndexedSeq(1, 0, 0))
  }

  it should "parse patterns with trailing digit" in {
    LiangHyphenation.parsePattern("ab2") shouldBe ("ab", IndexedSeq(0, 0, 2))
  }

  it should "parse patterns with multiple digits" in {
    LiangHyphenation.parsePattern("a1b2c3") shouldBe ("abc", IndexedSeq(0, 1, 2, 3))
  }

  it should "parse patterns with dot markers" in {
    LiangHyphenation.parsePattern(".ab4") shouldBe (".ab", IndexedSeq(0, 0, 0, 4))
  }

  "parsePatterns" should "parse TeX format with \\patterns block" in {
    val content = """
      |\patterns{
      |hy3ph
      |4tion
      |}
      |""".stripMargin
    val patterns = LiangHyphenation.parsePatterns(content)
    patterns should contain key "hyph"
    patterns should contain key "tion"
  }

  it should "parse plain whitespace-separated patterns" in {
    val patterns = LiangHyphenation.parsePatterns("hy3ph 4tion ab2c")
    patterns.size shouldBe 3
  }

  it should "ignore comments" in {
    val patterns = LiangHyphenation.parsePatterns("hy3ph %comment\n4tion")
    patterns.size shouldBe 2
  }

  "hyphenate" should "find hyphenation points" in {
    val h = LiangHyphenation.fromPatterns("hy3ph", "he2n", "hen4a", "4na.", "1na")
    val points = h.hyphenate("hyphenation")
    points should not be empty
  }

  it should "return empty for short words" in {
    val h = LiangHyphenation.fromPatterns("hy3ph")
    h.hyphenate("hi") shouldBe empty
    h.hyphenate("the") shouldBe empty
  }

  it should "be case insensitive" in {
    val h = LiangHyphenation.fromPatterns("hy3ph")
    h.hyphenate("HYPHEN") shouldBe h.hyphenate("hyphen")
  }

  it should "respect minLeft constraint" in {
    val h = LiangHyphenation.fromPatterns("1a")
    // With minLeft=2, first break must be after at least 2 chars
    val points = h.hyphenate("aaa")
    points.forall(_ >= 1) shouldBe true // index 1 means break after 2 chars
  }

  "apply" should "return None when no hyphenation points" in {
    val h = LiangHyphenation.fromPatterns("xyz9")
    h("hello") shouldBe None
  }

  it should "return iterator of break pairs" in {
    val h = LiangHyphenation.fromPatterns("el1lo")
    h("hello") match
      case Some(iter) =>
        val pairs = iter.toList
        pairs should not be empty
        pairs.foreach { case (before, after) =>
          before should endWith("-")
          (before.init + after) shouldBe "hello"
        }
      case None => fail("Expected hyphenation points")
  }

  // The Hyphenation object is a shared, append-only pattern cache with a pure lookup that takes the language
  // explicitly. There is no global "active language" — selection is per-document on the Typesetter — so these
  // tests never mutate state another suite can observe, and need no clear()/reset between them.

  "Hyphenation cache lookup" should "return None when no language is selected" in {
    Hyphenation(None, "test") shouldBe None
  }

  it should "return None for a language whose patterns are not loaded" in {
    Hyphenation(Some("no-such-lang"), "hello") shouldBe None
  }

  it should "hyphenate through patterns loaded under the default name" in {
    Hyphenation.setHyphenator(LiangHyphenation.fromPatterns("el1lo"))
    Hyphenation.isLoaded("default") shouldBe true
    Hyphenation(Some("default"), "hello") should not be None
  }

  it should "load patterns from a string under a named language" in {
    Hyphenation.loadPatternsFromString("strlang", "el1lo hy3ph")
    Hyphenation.isLoaded("strlang") shouldBe true
    Hyphenation(Some("strlang"), "hello") should not be None
  }

  it should "hold several languages at once and look each up by name" in {
    Hyphenation.loadPatternsFromString("en-test", "el1lo")
    Hyphenation.loadPatternsFromString("xx-test", "ol1la")
    Hyphenation.languages should contain allOf ("en-test", "xx-test")
    Hyphenation(Some("en-test"), "hello") should not be None
    Hyphenation(Some("xx-test"), "holla") should not be None
    // selecting by name keeps the languages independent: en-test's patterns do not break "holla"
    Hyphenation(Some("en-test"), "holla") shouldBe None
  }

  it should "load the build-time embedded en-US patterns via enableEmbedded" in {
    Hyphenation.enableEmbedded("en-us") shouldBe true
    // a famously long word the embedded patterns break in several places
    Hyphenation(Some("en-us"), "pneumonoultramicroscopicsilicovolcanoconiosis") should not be None
  }

  it should "bundle en-us, es, fr, it, and pt patterns" in {
    Hyphenation.embeddedLanguages should contain allOf ("en-us", "es", "fr", "it", "pt")
    Hyphenation.enableEmbedded("xx-nope") shouldBe false // an unbundled tag reports failure, not an error
  }

  it should "hyphenate Italian words once the embedded it patterns are loaded" in {
    Hyphenation.enableEmbedded("it") shouldBe true
    val points = Hyphenation(Some("it"), "parola").map(_.toList)
    points should not be None
    points.get should not be empty
    all(points.get.map((before, after) => before.stripSuffix("-") + after)) shouldBe "parola"
  }

  it should "hyphenate Spanish words once the embedded es patterns are loaded" in {
    Hyphenation.enableEmbedded("es") shouldBe true
    // the bundled es patterns find at least one break in an ordinary multi-syllable Spanish word, and
    // every break splits the whole word (the prefix carries the trailing hyphen, as for English)
    val points = Hyphenation(Some("es"), "palabra").map(_.toList)
    points should not be None
    points.get should not be empty
    all(points.get.map((before, after) => before.stripSuffix("-") + after)) shouldBe "palabra"
  }

  it should "hyphenate Portuguese words once the embedded pt patterns are loaded" in {
    Hyphenation.enableEmbedded("pt") shouldBe true
    val points = Hyphenation(Some("pt"), "palavra").map(_.toList)
    points should not be None
    points.get should not be empty
    all(points.get.map((before, after) => before.stripSuffix("-") + after)) shouldBe "palavra"
  }

  it should "select a hyphenation language per document, not globally" in {
    Hyphenation.enableEmbedded("fr")
    val withLang = new HeadlessTypesetter
    withLang.language = Some("fr")
    val without = new HeadlessTypesetter
    without.language = None
    val fresh = new HeadlessTypesetter
    // each document hyphenates in the language it selected, or not at all once it turned hyphenation off, and a
    // fresh document is in the default language, no matter what any other document or concurrently-running suite
    // has loaded or selected
    Hyphenation(withLang.language, "pneumonoultramicroscopicsilicovolcanoconiosis") should not be None
    Hyphenation(without.language, "pneumonoultramicroscopicsilicovolcanoconiosis") shouldBe None
    fresh.language shouldBe Some("en-us")
  }

  // Real English word hyphenation tests
  // Format: word -> expected syllables (hyphenation points are between syllables)
  //
  // Values verified against hyph-en-us.tex — its patterns *and* the minima its header states, which for
  // English are two letters before a break and three after. Several of these words have a pattern break the
  // language does not allow: "comput-er" and "universi-ty" would strand two letters, so English does not set
  // them, and neither does TeX.
  val expectedHyphenations: List[(String, List[String])] = List(
    "algorithm"      -> List("al", "go", "rithm"),
    "computer"       -> List("com", "puter"),
    "programming"    -> List("pro", "gram", "ming"),
    "extraordinary"  -> List("ex", "tra", "or", "di", "nary"),
    "information"    -> List("in", "for", "ma", "tion"),
    "development"    -> List("de", "vel", "op", "ment"),
    "international"  -> List("in", "ter", "na", "tional"),
    "organization"   -> List("or", "ga", "ni", "za", "tion"),
    "university"     -> List("uni", "ver", "sity"),
    "communication"  -> List("com", "mu", "ni", "ca", "tion"),
    "understanding"  -> List("un", "der", "stand", "ing"),
    "representative" -> List("rep", "re", "sen", "ta", "tive"),
    "possibility"    -> List("pos", "si", "bil", "ity"),
    "responsibility" -> List("re", "spon", "si", "bil", "ity"),
    "mathematics"    -> List("math", "e", "mat", "ics"),
    "bibliography"   -> List("bib", "li", "og", "ra", "phy"),
  )

  def syllablesToBreakPoints(syllables: List[String]): IndexedSeq[Int] =
    syllables.init.scanLeft(-1)((pos, syl) => pos + syl.length).tail.toIndexedSeq

  "English hyphenation" should "correctly hyphenate words" in {
    expectedHyphenations.foreach { case (word, expectedSyllables) =>
      val expectedPoints = syllablesToBreakPoints(expectedSyllables)
      val actualPoints = englishHyphenator.hyphenate(word)
      withClue(s"'$word' (expected ${expectedSyllables.mkString("-")} -> points $expectedPoints): ") {
        actualPoints shouldBe expectedPoints
      }
    }
  }

  it should "not hyphenate short words" in {
    val shortWords = List("the", "and", "is", "to", "a", "in", "it", "of")
    shortWords.foreach { word =>
      withClue(s"'$word' should have no hyphenation points: ") {
        englishHyphenator.hyphenate(word) shouldBe empty
      }
    }
  }

  it should "ignore surrounding punctuation, so a short core does not hyphenate" in {
    // The bracket and period are not part of the word; once stripped the core "Rom"/"Cor" is too short to break.
    // Without stripping these broke as "(R-om." and "Cor-." against a scripture reference.
    englishHyphenator.hyphenate("(Rom.") shouldBe empty
    englishHyphenator.hyphenate("Cor.") shouldBe empty
    englishHyphenator.hyphenate("(15:3") shouldBe empty
  }

  it should "hyphenate the letters of a word wrapped in punctuation, offset to the original" in {
    // "computer" breaks at the same letters whether or not it carries a leading bracket and trailing period;
    // every point shifts right by the one stripped leading character.
    val bare = englishHyphenator.hyphenate("computer")
    bare should not be empty
    englishHyphenator.hyphenate("(computer).") shouldBe bare.map(_ + 1)
  }

  it should "produce valid break pairs that reconstruct the word" in {
    expectedHyphenations.foreach { case (word, _) =>
      englishHyphenator(word) match
        case Some(iter) =>
          iter.foreach { case (before, after) =>
            withClue(s"Break pair for '$word': ") {
              before should endWith("-")
              (before.stripSuffix("-") + after) shouldBe word
            }
          }
        case None => fail(s"Expected hyphenation points for '$word'")
    }
  }

  /** `word` cut at every point offered, joined by `|`. */
  private def cut(h: LiangHyphenation, word: String): String =
    h.hyphenate(word).reverse.foldLeft(word)((w, i) => w.substring(0, i + 1) + "|" + w.substring(i + 1))

  private val apostrophes = Seq("'", "\u2019", "\u02bc")

  "an English apostrophe" should "end the word, so a contraction's tail is not a syllable" in {
    for
      a    <- apostrophes
      word <- Seq("didn't", "doesn't", "couldn't", "wouldn't", "shouldn't", "haven't", "isn't",
        "they're", "we've", "couldn't've", "o'clock", "rock'n'roll")
    do
      val w = word.replace("'", a)
      cut(englishHyphenator, w) shouldBe w
  }

  it should "leave a possessive the breaks of its noun, and the minima to the noun alone" in {
    for a <- apostrophes do
      cut(englishHyphenator, s"Appian${a}s") shouldBe cut(englishHyphenator, "Appian") + s"${a}s"
      cut(englishHyphenator, s"computer${a}s") shouldBe cut(englishHyphenator, "computer") + s"${a}s"
      cut(englishHyphenator, s"(computer${a}s)") shouldBe "(" + cut(englishHyphenator, "computer") + s"${a}s)"
      cut(englishHyphenator, "computer") should include("|")
  }

  it should "not stop an exception from being found, the word's own or its noun's" in {
    val h = LiangHyphenation.fromString("\\patterns{1zz}\n\\hyphenation{ta-bles would-n't}")
    for a <- apostrophes do
      cut(h, s"tables${a}s") shouldBe s"ta|bles${a}s"
      cut(h, s"wouldn${a}t") shouldBe s"would|n${a}t"
  }

  "a dash, a slash or a digit" should "end the word too, each part breaking as it would alone" in {
    val computer = cut(englishHyphenator, "computer")
    for c <- Seq("\u2014", "\u2013", "/", "2", "\u2026", ".") do
      withClue(s"$c: ") {
        cut(englishHyphenator, s"computer${c}computer") shouldBe computer + c + computer
        cut(englishHyphenator, s"didn${c}t") shouldBe s"didn${c}t"
        cut(englishHyphenator, s"computer${c}no") shouldBe computer + c + "no"
      }
  }

  "a run holding several words" should "break each by its own letters, however long the run" in {
    // The text of a cross-reference reaches the breaker as one run, its spaces in it.
    val run = "\u201cHans Peter Luhn (1896\u20131964)\u201d"
    cut(englishHyphenator, "Hans") shouldBe "Hans"
    cut(englishHyphenator, run) shouldBe run.replace("Peter", cut(englishHyphenator, "Peter"))
    cut(englishHyphenator, "the computer is on") shouldBe "the " + cut(englishHyphenator, "computer") + " is on"
  }

  "a language with the apostrophe in its patterns" should "keep it as a letter, typewriter's or typeset" in {
    for
      (file, words) <- Seq(
        "fr" -> Seq("l'inattendu", "l'informatique", "d'inaction", "aujourd'hui"),
        "it" -> Seq("dell'universo", "quest'argomento"),
        "uk" -> Seq("комп'ютер", "об'єднання"),
      )
      h = LiangHyphenation.fromFile(s"hyphenation/hyph-$file.tex")
      w <- words
    do
      val straight = cut(h, w)
      withClue(s"$file $straight: ") {
        straight should include("|")
        straight should not include "|'"
        for a <- apostrophes do cut(h, w.replace("'", a)) shouldBe straight.replace("'", a)
      }
    val fr = LiangHyphenation.fromFile("hyphenation/hyph-fr.tex")
    cut(fr, "l\u2019inattendu") should startWith("l\u2019in|")
  }

  "a mark or a joiner" should "not end the word it is in" in {
    val hi = LiangHyphenation.fromFile("hyphenation/hyph-hi.tex")
    cut(hi, "\u0935\u093f\u0926\u094d\u092f\u093e\u0932\u092f") should include("|")
    val h = LiangHyphenation.fromPatterns("n1t")
    cut(h, "aan\u0301t\u200dbb") shouldBe "aan\u0301t\u200dbb"
    cut(h, "aa\u0301nt\u200dbb") shouldBe "aa\u0301n|t\u200dbb"
  }
