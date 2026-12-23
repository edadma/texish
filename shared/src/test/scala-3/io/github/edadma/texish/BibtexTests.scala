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

  "an address inside prose is kept as written, and the prose around it is decoded" in {
    Bibtex.decode("See \\url{https://e.org/~x/a--b_c%20d#e&f} on p.~3--4") shouldBe
      "See https://e.org/~x/a--b_c%20d#e&f on p.\u00a03–4"
    Bibtex.decode("\\url{https://e.org/~x}") shouldBe "https://e.org/~x"
    Bibtex.decode("{\\url {https://e.org/~x}}, 2001") shouldBe "https://e.org/~x, 2001"
    Bibtex.decode("\\url{a{~b}c}~d") shouldBe "a{~b}c\u00a0d"
    Bibtex.decode("\\nolinkurl{~a}, \\path{~/b--c}, \\url{}") shouldBe "~a, ~/b--c,"
    Bibtex.decode("\\emph{a~b}") shouldBe "a\u00a0b"
  }

  "a \\url with no argument, or one that is not closed, loses no text" in {
    Bibtex.decode("a \\url") shouldBe "a"
    Bibtex.decode("\\url x~y") shouldBe "x\u00a0y"
    Bibtex.decode("\\url{x~y") shouldBe "x~y"
  }

  "a ~ to be seen in prose is written \\textasciitilde or \\~{}" in {
    Bibtex.decode("e.org/{\\textasciitilde}x and e.org/\\~{}x, ma\\~{n}ana") shouldBe "e.org/~x and e.org/~x, mañana"
  }

  "a name of nothing but commas is no name, and the others in its list are kept" in {
    def names(v: String) = Bibtex.parse(s"@misc{k, author = {$v}}").head.names("author")
    for v <- Seq(",", ",,", " , ", ", ,", "", ", and ,") do withClue(s"'$v': ") { names(v) shouldBe Vector() }
    names("Ann Aye and , and Bo Bee").map(_.last) shouldBe Vector("Aye", "Bee")
    names(", Ann") shouldBe Vector(Bibtex.Name("Ann", "", "", ""))
    names("Aye,") shouldBe Vector(Bibtex.Name("", "", "Aye", ""))
    names("{,}") shouldBe Vector()
    names("{Barnes, Inc.} and ,") shouldBe Vector(Bibtex.Name("", "", "Barnes, Inc.", ""))
    Bibtex.parseName(",") shouldBe Bibtex.Name("", "", "", "")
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
