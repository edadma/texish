package io.github.edadma.texish

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import IndexBuilder.*

/** The index gathering behind `\indexlist`: makeindex's entry syntax, the order terms file in, and how a term's
  * pages are listed — merged into ranges, encapsulated, cross-referenced.
  */
class IndexBuilderTests extends AnyFreeSpec with Matchers:

  // entries as (raw text, folio), printed in the order given
  private def index(entries: (String, String)*): Vector[(Int, String, String)] =
    lines(entries.zipWithIndex.map { case ((raw, folio), i) => (raw, Ref(Encap.Page(""), folio, "", i)) })
      .map(l => (l.level, l.display, l.pages))

  private def pagesOf(entries: (String, String)*): String = index(entries*).head._3

  "parsing" - {
    "a bare term sorts and prints as itself" in {
      parse("kerning") shouldBe Parsed(Vector(Level("kerning", "kerning")), Encap.Page(""))
    }

    "markup in a term prints but does not sort" in {
      parse("\\ttfamily ADD") shouldBe Parsed(Vector(Level("ADD", "\\ttfamily ADD")), Encap.Page(""))
    }

    "an @ splits the sort key from the printed text" in {
      parse("add@\\ttfamily ADD").levels shouldBe Vector(Level("add", "\\ttfamily ADD"))
    }

    "a ! introduces a subentry, and another a sub-subentry" in {
      parse("a!b@\\bold{B}!c").levels shouldBe Vector(Level("a", "a"), Level("b", "\\bold{B}"), Level("c", "c"))
    }

    "the encapsulators" in {
      parse("x|bold").encap shouldBe Encap.Page("bold")
      parse("x|(").encap shouldBe Encap.Open("")
      parse("x|(bold").encap shouldBe Encap.Open("bold")
      parse("x|)").encap shouldBe Encap.Close
      parse("x|see{y}").encap shouldBe Encap.CrossRef("see", "y")
      parse("x|seealso{\\ttfamily y}").encap shouldBe Encap.CrossRef("seealso", "\\ttfamily y")
    }

    "a quote makes the next character literal" in {
      parse("a\"!b\"@c\"|d").levels shouldBe Vector(Level("a!b@c|d", "a!b@c|d"))
      parse("say \"\"hi\"\"").levels.head.display shouldBe "say \"hi\""
    }

    "a special character inside braces is text" in {
      parse("{a!b}|bold") shouldBe Parsed(Vector(Level("a!b", "{a!b}")), Encap.Page("bold"))
    }

    "a control symbol keeps its character in the sort key" in {
      plain("100\\% pure") shouldBe "100% pure"
    }

    "a key that is all markup sorts by its source" in {
      plain("\\alpha") shouldBe "\\alpha"
    }
  }

  "ordering" - {
    "an empty index has no lines" in {
      index() shouldBe empty
    }

    "one entry is one line" in {
      index("kerning" -> "3") shouldBe Vector((1, "kerning", "3"))
    }

    "symbols, then numbers in numeric order, then words, case folded" in {
      index("Zebra" -> "1", "apple" -> "1", "10 bits" -> "1", "9 bits" -> "1", "$x" -> "1").map(_._2) shouldBe
        Vector("$x", "9 bits", "10 bits", "apple", "Zebra")
    }

    "a marked-up term files with its plain spelling" in {
      index("\\ttfamily ADD" -> "1", "abacus" -> "1", "AND" -> "1").map(_._2) shouldBe
        Vector("abacus", "\\ttfamily ADD", "AND")
    }

    "letter groups" in {
      lines(Seq("apple", "Avocado", "banana", "7up", "#tag").zipWithIndex.map((r, i) => (r, Ref(Encap.Page(""), "1", "", i))))
        .map(_.group) shouldBe Vector(Some("Symbols"), Some("Numbers"), Some("A"), Some("A"), Some("B"))
    }

    "subentries follow their term, in order, and only main entries carry a group" in {
      val ls = lines(Seq("reg!zero", "reg!general", "reg").zipWithIndex.map((r, i) => (r, Ref(Encap.Page(""), s"${i + 1}", "", i))))
      ls.map(l => (l.level, l.display, l.pages, l.group.isDefined)) shouldBe Vector(
        (1, "reg", "3", true),
        (2, "general", "2", false),
        (2, "zero", "1", false),
      )
    }

    "a subentry whose term was never marked by itself lists the term with no pages" in {
      index("registers!general" -> "4") shouldBe Vector((1, "registers", ""), (2, "general", "4"))
    }
  }

  "page lists" - {
    "pages in printed order, each once" in {
      pagesOf("k" -> "3", "k" -> "7", "k" -> "7", "k" -> "5") shouldBe "3, 7, 5"
    }

    "consecutive pages merge into a range" in {
      pagesOf("k" -> "4-1", "k" -> "4-2", "k" -> "4-3") shouldBe s"4-1${RangeDash}4-3"
    }

    "two consecutive pages are a range too" in {
      pagesOf("k" -> "12", "k" -> "13") shouldBe s"12${RangeDash}13"
    }

    "a run does not merge across a section boundary" in {
      pagesOf("k" -> "4-9", "k" -> "5-1", "k" -> "5-2") shouldBe s"4-9, 5-1${RangeDash}5-2"
    }

    "roman folios merge, and stop at the change to arabic" in {
      pagesOf("k" -> "ii", "k" -> "iii", "k" -> "iv", "k" -> "1") shouldBe s"ii${RangeDash}iv, 1"
    }

    "a gap breaks the run" in {
      pagesOf("k" -> "1", "k" -> "2", "k" -> "4") shouldBe s"1${RangeDash}2, 4"
    }

    "a principal page is set in bold, and a plain reference to it is dropped" in {
      pagesOf("k" -> "2", "k|bold" -> "5", "k" -> "5") shouldBe "2, \\bold{5}"
    }

    "a bold page does not merge with plain neighbours" in {
      pagesOf("k" -> "1", "k|bold" -> "2", "k" -> "3") shouldBe "1, \\bold{2}, 3"
    }

    "an explicit range spans its pages and absorbs the references printed inside it" in {
      pagesOf("k|(" -> "3", "k" -> "4", "k|)" -> "7", "k" -> "9") shouldBe s"3${RangeDash}7, 9"
    }

    "an explicit range may cross a section boundary" in {
      pagesOf("k|(" -> "4-9", "k|)" -> "5-2") shouldBe s"4-9${RangeDash}5-2"
    }

    "an explicit range opened and closed on one page is that page" in {
      pagesOf("k|(" -> "6", "k|)" -> "6") shouldBe "6"
    }

    "an encapsulated explicit range sets the whole range through the command" in {
      pagesOf("k|(bold" -> "3", "k|)" -> "5") shouldBe s"\\bold{3${RangeDash}5}"
    }

    "a range never closed is the page it opened on, and a close never opened is its own page" in {
      pagesOf("k|(" -> "3") shouldBe "3"
      pagesOf("k|)" -> "8") shouldBe "8"
    }

    "a see-only entry has a cross-reference and no page" in {
      pagesOf("jump|see{branch}" -> "4") shouldBe "\\see{branch}"
    }

    "a cross-reference marked twice is listed once, after the pages" in {
      pagesOf("k|seealso{x}" -> "1", "k" -> "2", "k|seealso{x}" -> "9") shouldBe "2, \\seealso{x}"
    }
  }

  "spellings of one key" - {
    "every spelling of a key is one entry, whatever markup it carries" in {
      index("ADD" -> "1", "\\ttfamily ADD" -> "2", "{ADD}" -> "3") shouldBe Vector((1, "\\ttfamily ADD", "1–3"))
    }

    "a plain term prints as itself" in {
      index("ADD" -> "1", "ADD" -> "2") shouldBe Vector((1, "ADD", "1–2"))
    }

    "with several marked spellings, the earliest one prints" in {
      index("\\ttfamily ADD" -> "1", "\\bold{ADD}" -> "2").map(_._2) shouldBe Vector("\\ttfamily ADD")
      index("ADD" -> "1", "\\bold{ADD}" -> "2", "\\ttfamily ADD" -> "3").map(_._2) shouldBe Vector("\\bold{ADD}")
    }

    "an explicit key merges with a plain term of that key" in {
      index("add" -> "1", "add@\\ttfamily ADD" -> "2").map(l => (l._2, l._3)) shouldBe Vector(("\\ttfamily ADD", "1–2"))
    }

    "keys that differ in case stay separate" in {
      index("ADD" -> "1", "add" -> "2").length shouldBe 2
    }

    "spellings merge at a subentry level too" in {
      index("regs!general" -> "1", "regs!\\bold{general}" -> "2").map(l => (l._1, l._2)) shouldBe
        Vector((1, "regs"), (2, "\\bold{general}"))
    }
  }
