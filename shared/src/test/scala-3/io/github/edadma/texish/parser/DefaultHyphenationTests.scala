package io.github.edadma.texish.parser

import io.github.edadma.path.Path
import io.github.edadma.texish.{Builder, CharBox, HBox, HSpaceBox, HeadlessTypesetter, Hyphenation}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream

/** A document hyphenates US English until it says otherwise, as a TeX format does; `\usehyphenation{none}`
  * (or `\language{none}`) turns hyphenation off, and naming a language switches to it. Checked on the
  * fixed-metric stub, where every character is 6 wide, by setting a narrow paragraph of one repeated word and
  * reading where its lines end.
  */
class DefaultHyphenationTests extends AnyFreeSpec with Matchers:

  private def run(
      src: String,
      hsize: Double = 200,
      tolerance: Double = 0,
      dir: Option[Path] = None,
  ): (HeadlessTypesetter, List[HBox]) =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9) // one page, so the set lines stay on the page list
    t.set("hsize", hsize)
    if tolerance > 0 then t.set("tolerance", tolerance)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    dir.foreach(d => proc.setBaseDir(d.toPlatformString))
    Console.withOut(new ByteArrayOutputStream) {
      proc.process(src)
      t.paragraph()
    }
    (t, t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h }.toList)

  private def text(line: HBox): String = line.boxes.collect { case c: CharBox => c.text }.mkString

  // The line's last word: the characters set after its last interword space, the right margin excluded.
  private def lastWord(line: HBox): String =
    line.boxes.reverse
      .dropWhile(!_.isInstanceOf[CharBox])
      .takeWhile(!_.isInstanceOf[HSpaceBox])
      .reverse
      .collect { case c: CharBox => c.text }
      .mkString

  // The part of the word before each line-ending hyphen: the hyphenation points the breaker actually took.
  private def breaks(lines: List[HBox]): List[String] =
    lines.map(lastWord).filter(_.endsWith("-")).map(_.stripSuffix("-"))

  // The prefixes of `word` at which `lang` allows a break.
  private def points(lang: String, word: String): Set[String] =
    Hyphenation.enable(lang) shouldBe true
    Hyphenation(Some(lang), word).map(_.map(_._1.stripSuffix("-")).toSet).getOrElse(Set.empty)

  private def para(word: String, n: Int = 12): String = "\\noindent " + Seq.fill(n)(word).mkString(" ") + "\n"

  "a document that names no language is in en-us" in {
    val (t, _) = run("")
    t.language shouldBe Some("en-us")
  }

  "a document that names no language hyphenates English at the en-us points" in {
    val (_, lines) = run(para("hyphenation"))
    val taken      = breaks(lines)
    taken should not be empty
    taken.toSet.subsetOf(points("en-us", "hyphenation")) shouldBe true
  }

  "\\usehyphenation{none} turns hyphenation off" in {
    val (t, lines) = run("\\usehyphenation{none}" + para("hyphenation"))
    t.language shouldBe None
    lines.map(text).filter(_.endsWith("-")) shouldBe empty
  }

  "\\language{none} turns hyphenation off too" in {
    val (t, lines) = run("\\language{none}" + para("hyphenation"))
    t.language shouldBe None
    lines.map(text).filter(_.endsWith("-")) shouldBe empty
  }

  "\\usehyphenation{fr} replaces en-us, breaking where French does" in {
    // "photographie" is pho-to-gra-phie in French; English patterns read it pho-tog-ra-phie.
    val word = "photographie"
    val fr   = points("fr", word)
    val en   = points("en-us", word)
    fr should not equal en

    val (t, lines) = run("\\usehyphenation{fr}" + para(word))
    t.language shouldBe Some("fr")
    val taken = breaks(lines)
    taken should not be empty
    taken.toSet.subsetOf(fr) shouldBe true
    taken.exists(p => !en(p)) shouldBe true
  }

  "\\language{en-us} after none turns hyphenation back on" in {
    val (t, lines) = run("\\usehyphenation{none}\\language{en-us}" + para("hyphenation"))
    t.language shouldBe Some("en-us")
    breaks(lines) should not be empty
  }

  "\\usehyphenation{de-1996} after none loads a language from the file tier" in {
    // Two 14-letter words and a space do not fit a 25-character measure, so the lines must break inside words.
    val (t, lines) = run("\\usehyphenation{none}\\usehyphenation{de-1996}" + para("Silbentrennung"), hsize = 150)
    t.language shouldBe Some("de-1996")
    val taken = breaks(lines)
    withClue(lines.map(text)) { taken should not be empty }
    taken.toSet.subsetOf(points("de-1996", "Silbentrennung")) shouldBe true
  }

  private def words(n: Int): String = Seq.fill(n)("hyphenation").mkString(" ")

  // Every text run set in the paragraph.
  private def runs(lines: List[HBox]): List[CharBox] = lines.flatMap(_.boxes.collect { case c: CharBox => c })

  "a monospace word is not hyphenated, as in TeX" in {
    // TeX's typewriter fonts carry \hyphenchar -1, so their words are never broken by the patterns.
    val (_, lines) = run("\\noindent\\mono{" + words(12) + "}\n")
    lines.length should be > 1
    runs(lines).forall(_.monospace) shouldBe true
    runs(lines).map(_.text).toSet shouldBe Set("hyphenation")
  }

  "a word in {\\ttfamily …} is not hyphenated either" in {
    val (_, lines) = run("\\noindent{\\ttfamily " + words(12) + "}\n")
    lines.length should be > 1
    runs(lines).forall(_.monospace) shouldBe true
    runs(lines).map(_.text).toSet shouldBe Set("hyphenation")
  }

  "a monospace word inside a paragraph that hyphenates is left whole while the roman words break" in {
    val src            = "\\noindent " + Seq.fill(8)("hyphenation \\mono{hyphenation}").mkString(" ") + "\n"
    val (_, lines)     = run(src)
    val (mono, roman)  = runs(lines).partition(_.monospace)
    mono.map(_.text).toSet shouldBe Set("hyphenation")
    roman.exists(_.text.endsWith("-")) shouldBe true
  }

  "a roman word after a monospace span still hyphenates" in {
    val (_, lines) = run("\\noindent\\mono{hyphenation hyphenation} " + words(12) + "\n")
    val taken      = breaks(lines)
    taken should not be empty
    taken.toSet.subsetOf(points("en-us", "hyphenation")) shouldBe true
    runs(lines).filter(_.monospace).map(_.text).toSet shouldBe Set("hyphenation")
  }

  "\\softhyphen in a monospace word still breaks, drawing no hyphen, as TeX's \\- does with \\hyphenchar -1" in {
    val (_, lines) =
      // A monospace space is rigid, so no measure makes the soft-hyphen break merely the better choice; a measure
      // narrower than the whole word (11 × 6) but wider than "hyphen" (6 × 6) makes it the only one that fits.
      run("\\noindent\\mono{" + Seq.fill(12)("hyphen\\softhyphen{}ation").mkString(" ") + "}\n", hsize = 40,
        tolerance = 10000)
    // An unbroken word is set whole; a broken one ends its line with no hyphen.
    runs(lines).map(_.text).toSet.subsetOf(Set("hyphenation", "hyphen", "ation")) shouldBe true
    lines.map(lastWord).exists(_ == "hyphen") shouldBe true
  }

  "an explicit \\usehyphenation{en-us} reads a pattern file beside the document, even after the default loaded" in {
    // The file breaks "hyphenation" only as hyphe-nation, which the real en-us patterns never do. The first paragraph
    // is set before the command, so the default patterns are already bound when it runs.
    val dir  = Path.createTempDirectory("texish-hyph-")
    val file = dir / "hyph-en-us.tex"
    file.writeText("\\patterns{}\n\\hyphenation{hyphe-nation}\n")
    try
      val (t, lines) = run(para("hyphenation") + "\n\\usehyphenation{en-us}\n" + para("hyphenation"), dir = Some(dir))
      t.language shouldBe Some("en-us")
      val taken = breaks(lines).toSet
      taken should contain("hyphe")
      (taken - "hyphe").subsetOf(points("en-us", "hyphenation")) shouldBe true
      (taken - "hyphe") should not be empty

      // Another document, with no such file beside it, still gets the real patterns.
      val (_, other) = run(para("hyphenation"))
      breaks(other) should not contain "hyphe"
    finally
      try file.delete() catch { case _: Exception => () }
      try dir.delete() catch { case _: Exception => () }
  }

  "an explicit hyphen in a roman word is a break opportunity" in {
    // Two 12-character compounds and a space do not fit a 20-character measure; "self-evident self-" does.
    val (_, lines) = run("\\usehyphenation{none}" + para("self-evident"), hsize = 120, tolerance = 10000)
    lines.map(lastWord).exists(_ == "self-") shouldBe true
  }

  "an explicit hyphen in a monospace word is not a break, as TeX's \\hyphenchar -1 has it" in {
    val (_, lines) =
      run("\\noindent\\mono{" + Seq.fill(12)("self-evident").mkString(" ") + "}\n", hsize = 120, tolerance = 10000)
    runs(lines).map(_.text).toSet shouldBe Set("self-evident")
  }

  "an explicit discretionary still breaks with hyphenation off, as in TeX" in {
    // With no patterns TeX still breaks at `\-`; only the pattern-made points go.
    // Two 11-letter words and a space do not fit a 20-character measure; "hyphenation hyphen-" does. With only
    // one break inside each word no line is tight, so the tolerance is raised to keep the optimal breaker (the
    // greedy fallback does not break at discretionaries).
    val (_, lines) = run("\\usehyphenation{none}" + para("hyphen\\softhyphen{}ation"), hsize = 120, tolerance = 10000)
    val taken = breaks(lines)
    withClue(lines.map(text)) { taken should not be empty }
    taken.toSet shouldBe Set("hyphen")
  }
