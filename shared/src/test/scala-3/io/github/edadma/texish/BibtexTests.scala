package io.github.edadma.texish

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The `.bib` reader behind `\readbibtex`: entries, abbreviations, decoding of TeX markup, and BibTeX's name parts. */
class BibtexTests extends AnyFreeSpec with Matchers:

  private val db =
    """% a comment outside any entry
      |@string{mitp = "MIT Press"}
      |@comment{ignored @book{x, title = {no}} }
      |@Book{sicp,
      |  Author    = {Abelson, Harold and Sussman, Gerald Jay},
      |  title     = "Structure and {I}nterpretation of Computer Programs",
      |  publisher = mitp # {, Cambridge},
      |  year      = 1985,
      |  month     = oct,
      |}
      |@article(hoare69,
      |  author = {C. A. R. Hoare},
      |  title  = {An Axiomatic Basis},
      |  pages  = {576--580},
      |  url    = {https://example.org/a--b~c},
      |)
      |@phdthesis{t, author = {G{\"o}del, Kurt and Jos{\'e} van der Berg and Steele, Jr., Guy L. and others},
      |  title = {\emph{On} na\"ive \c{c}a~va --- or `` not''}, school = {Universit\"at Wien}}
      |@misc{w3c, author = {{World Wide Web Consortium}}, title = {\TeX{} and \LaTeX\ news}}
      |""".stripMargin

  "entries come back in file order with types and keys" in {
    val es = Bibtex.parse(db)
    es.map(_.key) shouldBe Vector("sicp", "hoare69", "t", "w3c")
    es.map(_.entryType) shouldBe Vector("book", "article", "phdthesis", "misc")
    Bibtex.kindOf("phdthesis") shouldBe "thesis"
    Bibtex.kindOf("online") shouldBe "web"
  }

  "values: braces, quotes, numbers, @string abbreviations, # and the month names" in {
    val f = Bibtex.parse(db).head.fields
    f("title") shouldBe "Structure and Interpretation of Computer Programs"
    f("publisher") shouldBe "MIT Press, Cambridge"
    f("year") shouldBe "1985"
    f("month") shouldBe "October"
    f("author") shouldBe "Abelson, Harold and Sussman, Gerald Jay"
  }

  "TeX markup is decoded to text; a URL is kept as written" in {
    val es = Bibtex.parse(db)
    es(1).fields("pages") shouldBe "576–580"
    es(1).fields("url") shouldBe "https://example.org/a--b~c"
    es(2).fields("title") shouldBe "On naïve ça va — or “ not”"
    es(2).fields("school") shouldBe "Universität Wien"
    es(3).fields("title") shouldBe "TeX and LaTeX news"
  }

  "names split into first, von, last and jr in all three forms" in {
    val es = Bibtex.parse(db)
    es.head.names("author") shouldBe Vector(
      Bibtex.Name("Harold", "", "Abelson", ""),
      Bibtex.Name("Gerald Jay", "", "Sussman", ""),
    )
    es(1).names("author") shouldBe Vector(Bibtex.Name("C. A. R.", "", "Hoare", ""))
    es(2).names("author") shouldBe Vector(
      Bibtex.Name("Kurt", "", "Gödel", ""),
      Bibtex.Name("José", "van der", "Berg", ""),
      Bibtex.Name("Guy L.", "", "Steele", "Jr."),
      Bibtex.Name("", "", "others", ""),
    )
    es(3).names("author") shouldBe Vector(Bibtex.Name("", "", "World Wide Web Consortium", ""))
  }

  "a key defined twice keeps the first and warns" in {
    val warnings = ArrayBuffer[String]()
    val es       = Bibtex.parse("@misc{a, title={One}}\n@misc{a, title={Two}}", warnings += _)
    es.map(_.fields("title")) shouldBe Vector("One")
    warnings.head should include("'a' is defined twice")
  }

  "a malformed entry is an error naming its line" in {
    val e = intercept[Bibtex.ParseError](Bibtex.parse("@misc{ok, title={x}}\n\n@book{bad, title = {unclosed}\n"))
    e.getMessage should include("never closed")
    e.line shouldBe 3
    intercept[Bibtex.ParseError](Bibtex.parse("@book{k, publisher = nosuch}")).getMessage should include(
      "undefined abbreviation 'nosuch'",
    )
  }
