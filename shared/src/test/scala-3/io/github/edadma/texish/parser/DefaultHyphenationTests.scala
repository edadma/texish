package io.github.edadma.texish.parser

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

  private def run(src: String, hsize: Double = 200, tolerance: Double = 0): (HeadlessTypesetter, List[HBox]) =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9) // one page, so the set lines stay on the page list
    t.set("hsize", hsize)
    if tolerance > 0 then t.set("tolerance", tolerance)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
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

  "a monospace word is hyphenated like any other" in {
    // No font is exempt from hyphenation: \mono sets its words in the document's language, as it did whenever a
    // language was named.
    val (_, lines) = run("\\noindent\\mono{" + Seq.fill(12)("hyphenation").mkString(" ") + "}\n")
    breaks(lines) should not be empty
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
