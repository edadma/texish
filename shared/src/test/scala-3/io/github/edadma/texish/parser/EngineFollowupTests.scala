package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}

/** Five typesetting defects found setting a programming textbook, each fixed where it arises: a blank line after a
  * list starts an indented paragraph as in LaTeX (`\endparenv`); a tie holds even when the word before it is wider than
  * the measure; `\vrule` in vertical mode begins a paragraph instead of vanishing; a tie in a `.bib` field reaches the
  * page as a tie; and a section's running-head mark — and its contents entry — travel with its heading across a page
  * break, while `\clearwrap` leaves a legal break at the foot of a wrapped figure before it.
  */
class EngineFollowupTests extends AnyFreeSpec with Matchers:

  /** Records every box handed to the typesetter (with the mode it went into), every string and filled rectangle drawn,
    * and the strings of each shipped sheet. */
  private class Recording extends HeadlessTypesetter:
    val added  = ArrayBuffer[(Box, Mode)]()
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    val drawn  = ArrayBuffer[(String, Double, Double)]()
    val rects  = ArrayBuffer[(Double, Double, Double, Double)]()
    override infix def add(box: Box): Typesetter =
      added += ((box, mode))
      super.add(box)
    override def drawString(text: String, x: Double, y: Double): Unit =
      sheets.last += text
      drawn += ((text, x, y))
    override def fillRect(x: Double, y: Double, width: Double, height: Double): Unit = rects += ((x, y, width, height))
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]
    val warnings = ArrayBuffer[String]()
    warningSink = msg => warnings += msg

    def at(s: String): (String, Double, Double) = drawn.find(_._1 == s).getOrElse(fail(s"'$s' was not drawn"))
    def x(s: String): Double                    = at(s)._2
    def y(s: String): Double                    = at(s)._3
    def margin: Double                          = getNumber("hoffset")
    def indented: Double                        = margin + getNumber("parindent")

    /** The strings of each sheet shipped, in order. */
    def sheetText: Seq[Seq[String]] = sheets.init.map(_.toSeq).toSeq

  /** Run a document once. */
  private def run(body: String, prelude: String = ""): Recording =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(prelude + body + "\n"))
    t.end()
    t

  /** Run a document to a fixed point, as references and a bibliography need. */
  private def runPasses(src: String): Recording =
    var last: Recording = null
    Console.withOut(new java.io.ByteArrayOutputStream) {
      Console.withErr(new java.io.ByteArrayOutputStream) {
        Passes.untilStable() { () => new Recording } { case t: Recording =>
          val handler = new TypesetterHandler(t)
          val proc    = new Processor(handler)
          registerTypesettingPrimitives(proc, handler)
          proc.process(src + "\n")
          t.end()
          last = t
        }
      }
    }
    last

  private val long = "word " * 30

  "a blank line after a list" - {
    def doc(body: String) = run(body, "\\use{document}\n")

    "makes the text after an itemize a new paragraph, indented" in {
      val t = doc(s"\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\n\nAFTER $long")
      t.x("AFTER") shouldBe t.indented +- 1e-6
    }

    "and text carried straight on still continues the paragraph, flush (control)" in {
      val t = doc(s"\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\nAFTER $long")
      t.x("AFTER") shouldBe t.margin +- 1e-6
    }

    "works the same after an enumerate and a description" in {
      doc(s"\\begin{enumerate}\n\\item ITEMA\n\\end{enumerate}\n\nAFTER $long").x("AFTER") shouldBe
        doc("").indented +- 1e-6
      val d = doc(s"\\begin{description}\n\\item[T] ITEMA\n\\end{description}\n\nAFTER $long")
      d.x("AFTER") shouldBe d.indented +- 1e-6
      doc(s"\\begin{enumerate}\n\\item ITEMA\n\\end{enumerate}\nAFTER $long").x("AFTER") shouldBe doc("").margin +- 1e-6
    }

    "is still seen past a line that sets nothing, as LaTeX's would be" in {
      val t = doc(s"\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\n\\label{lst}\n\nAFTER $long")
      t.x("AFTER") shouldBe t.indented +- 1e-6
    }

    "after a nested list, indents within the item it sat in" in {
      val t = doc(
        s"\\begin{itemize}\n\\item OUTER\n\\begin{itemize}\n\\item INNER\n\\end{itemize}\n\nMORE $long\n\\end{itemize}\n",
      )
      t.x("MORE") shouldBe (t.x("OUTER") + t.getNumber("parindent")) +- 1e-6
    }

    "leaves a heading's next paragraph flush" in {
      val t = doc(s"\\section{Head}\n\nBODY $long\n\nNEXT $long")
      t.x("BODY") shouldBe t.margin +- 1e-6
      t.x("NEXT") shouldBe t.indented +- 1e-6
    }

    "and a heading straight after the list is not indented by it" in {
      val t = doc(s"\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\n\n\\section{Head}\n\nBODY $long")
      t.x("BODY") shouldBe t.margin +- 1e-6
    }

    "and a heading on the very next line keeps its own paragraph flush after a blank line" in {
      // the heading opens and closes a paragraph within its line; the watch must end there, not indent BODY
      val t = doc(s"\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\n\\section{Head}\n\nBODY $long")
      t.x("BODY") shouldBe t.margin +- 1e-6
    }

    "and an explicit \\noindent after the list is honoured across a blank line" in {
      val t = doc(s"\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\n\\noindent\n\nAFTER $long")
      t.x("AFTER") shouldBe t.margin +- 1e-6
    }

    "\\endparenv is the engine's mechanism, usable without the package" in {
      val direct = run(s"BEFORE $long\n\\endparenv\nAFTER $long")
      direct.x("AFTER") shouldBe direct.margin +- 1e-6
      val blank = run(s"BEFORE $long\n\\endparenv\n\nAFTER $long")
      blank.x("AFTER") shouldBe blank.indented +- 1e-6
    }

    "a listing still ends the same way" in {
      val direct = run(s"\\begin{code}\nx = 1\n\\end{code}\nAFTER $long")
      direct.x("AFTER") shouldBe direct.margin +- 1e-6
      val blank = run(s"\\begin{code}\nx = 1\n\\end{code}\n\nAFTER $long")
      blank.x("AFTER") shouldBe blank.indented +- 1e-6
    }
  }

  "a tie" - {
    "does not break after a word wider than the measure: the line overflows instead, with a warning" in {
      val t = run("\\noindent Figure~1\n", "\\set hsize {20}\n")
      t.y("1") shouldBe t.y("Figure")
      t.warnings.exists(_.contains("overfull")) shouldBe true
    }

    "where a plain space between the same words does break (control)" in {
      val t = run("\\noindent Figure 1\n", "\\set hsize {20}\n")
      t.y("1") should be > t.y("Figure")
    }

    "holds with the paragraph indent in front of it too" in {
      val t = run("Figure~1\n", "\\set hsize {20}\n")
      t.y("1") shouldBe t.y("Figure")
    }

    "holds in a run of several ties, and the line ends at the next real space" in {
      val t = run("\\noindent Section~2.1~here then\n", "\\set hsize {20}\n")
      Seq("2.1", "here").map(t.y).distinct shouldBe Seq(t.y("Section"))
      t.y("then") should be > t.y("Section")
    }

    "keeps a word joined to the overfull one without a space on its line" in {
      val t = run("\\noindent Figure\\bold{s} next\n", "\\set hsize {20}\n")
      t.y("s") shouldBe t.y("Figure")
      t.y("next") should be > t.y("Figure")
    }

    "before an overfull word holds as before" in {
      val t = run("\\noindent ab~Figure\n", "\\set hsize {20}\n")
      t.y("Figure") shouldBe t.y("ab")
    }
  }

  "\\vrule in vertical mode" - {
    "begins a paragraph and is drawn" in {
      val t = run("\\vrule width:3pt height:10pt\n\nX\n")
      t.rects.exists((_, _, w, h) => (w - 3).abs < 1e-6 && (h - 10).abs < 1e-6) shouldBe true
      t.added.collect { case (_: VRule, m) => m }.toSeq match
        case Seq(_: ParagraphMode) =>
        case other                 => fail(s"the rule went into $other, not a paragraph")
    }

    "honours the indent state: indented in running text, flush after \\noindent" in {
      // the first paragraph of a document is never indented, so each case follows one
      val t = run("A\n\n\\vrule width:3pt height:10pt\n\n")
      t.rects.head._1 shouldBe t.indented +- 1e-6
      val f = run("A\n\n\\noindent\\par\n\\vrule width:3pt height:10pt\n\n")
      f.rects.head._1 shouldBe f.margin +- 1e-6
    }

    "keeps the paragraph's text on its line" in {
      val t = run("\\noindent\\par\n\\vrule width:3pt height:10pt AFTER\n")
      t.x("AFTER") shouldBe (t.margin + 3) +- 1e-6 // straight after the rule, the space ended its parameters
    }

    "draws the rule in a float body, as in a figure with a caption" in {
      val t = run("\\figure[h]{\\vrule width:60pt height:20pt \\caption{A picture.}}\nend", "\\use{document}\n")
      t.rects.exists((_, _, w, h) => (w - 60).abs < 1e-6 && (h - 20).abs < 1e-6) shouldBe true
    }

    "inside a paragraph sits inline as before (control)" in {
      val t = run("\\noindent before\\vrule width:3pt height:9pt after\n")
      t.y("after") shouldBe t.y("before")
      t.added.collect { case (_: VRule, m) => m }.forall(_.isInstanceOf[ParagraphMode]) shouldBe true
    }

    "\\hrule in vertical mode still joins the vertical list (control)" in {
      val t = run("\\hrule\n\n")
      t.added.collect { case (_: RuleBox, m) => m }.toSeq match
        case Seq(_: VerticalMode) =>
        case other                => fail(s"the rule went into $other")
    }
  }

  "a tie in a .bib field" - {
    val bib =
      """@book{fel, author = {Felleisen, Matthias}, title = {TITLEA~TITLEB and More},
        |  publisher = {MIT Press}, year = 2018}
        |""".stripMargin

    lazy val bibFile: String =
      val f: Path = Files.createTempFile("texish-tie", ".bib")
      Files.write(f, bib.getBytes("UTF-8"))
      f.toFile.deleteOnExit()
      f.toString

    "is decoded as a no-break space, not a plain one" in {
      Bibtex.decode("Felleisen~et~al.") shouldBe "Felleisen\u00A0et\u00A0al."
      Bibtex.decode("Felleisen~et~al.") should not include " "
    }

    "in a name stays inside the name part it joins" in {
      val e = Bibtex.Entry("k", "book", scala.collection.immutable.VectorMap("author" -> "Donald~E. Knuth"), 1)
      e.names("author") shouldBe Vector(Bibtex.Name("Donald E.", "", "Knuth", ""))
    }

    "is set by \\bibput as a tie: a no-break space between its words" in {
      val t = runPasses(
        s"\\use{document}\n\\use{bibliography}\n\\bibliographydata{$bibFile}\n\\bibliographystyle{authoryear}\n" +
          "\\set e {\\mapget bibdb {fel}}\\noindent[\\bibput{\\e.title}]\n",
      )
      val inPara = t.added.collect { case (b, _: ParagraphMode) => b }.toSeq
      val from   = inPara.indexWhere { case c: CharBox => c.text.contains("TITLEA"); case _ => false }
      from should be >= 0
      inPara(from + 1) match
        case g: Glue => g.nobreak shouldBe true
        case other   => fail(s"after TITLEA came $other, not a tie")
      t.drawn.map(_._1).exists(_.contains("~")) shouldBe false
      t.drawn.map(_._1).exists(_.contains("\u00A0")) shouldBe false
    }

    "keeps the words on one line when the measure is narrow" in {
      val t = runPasses(
        s"\\use{document}\n\\use{bibliography}\n\\bibliographydata{$bibFile}\n\\bibliographystyle{authoryear}\n" +
          "\\set hsize {40}\\set e {\\mapget bibdb {fel}}\\noindent\\bibput{\\e.title}\n",
      )
      t.y("TITLEB") shouldBe t.y("TITLEA")
      t.y("More") should be > t.y("TITLEA")
    }
  }

  "a section's mark" - {
    // A small page, and a \vskip of every height that moves the heading across the foot of the second page. Alphasec
    // heads the first page only, so the second is headed by whatever mark lands on it: Alphasec's own carried over, or
    // a Betasec mark stranded there without its heading. The page before the heading's must still be headed
    // Alphasec, and the heading's page Betasec.
    def sheets(k: Int): Seq[Seq[String]] =
      run(
        s"\\section*{Alphasec}\n\nfiller text\n\n\\eject\nmore text\n\n\\vskip ${k}pt\n\\section*{Betasec}\n\nbody text\n",
        "\\use{document}\n\\set vsize {200}\n\\def headline {HEAD\\the\\firstsubmark}\n",
      ).sheetText

    "is on the heading's page, never left on the page before it" in {
      val seen = (100 to 220).map { k =>
        val s       = sheets(k)
        val heading = s.indexWhere(_.contains("Betasec"))
        withClue(s"vskip ${k}pt: ") {
          heading should be >= 1
          s(heading) should contain("HEADBetasec")
          s.take(heading).flatten should not contain "HEADBetasec"
        }
        heading
      }
      seen.toSet should contain allOf (1, 2) // the sweep really moved the heading onto the next page
    }

    "and a numbered heading's contents entry gives the page the heading is on" in {
      // the same sweep, with the contents listed after the body so it moves no page; each entry is one string
      (100 to 220 by 3).foreach { k =>
        val s = runPasses(
          s"\\use{document}\n\\set vsize {200}\n\\def tocformat lvl num ttl pg {\\hbox{\\cat{TOC}{\\cat{\\ttl}{\\pg}}}}\n" +
            s"\\section{Alphasec}\n\nfiller text\n\n\\eject\nmore text\n\n\\vskip ${k}pt\n\\section{Betasec}\n\nbody text\n\n" +
            "\\tableofcontents\n",
        ).sheetText
        val heading = s.indexWhere(_.contains("Betasec"))
        withClue(s"vskip ${k}pt: ") {
          s.flatten should contain(s"TOCBetasec${heading + 1}")
        }
      }
    }

    "and a wrapped figure before the heading may still end the page at its foot" in {
      // With the mark after the heading, the page can no longer break between the two; the break that remains is the
      // one \clearwrap leaves at the figure's foot. Without it, a wrap at the foot of a page had no legal break after
      // it at all and was carried whole onto the next page, leaving a gap where it fit.
      // every height here leaves room for the figure on the first page but none for the heading after it
      (100 to 115).foreach { k =>
        val s = run(
          s"BEFORE text\n\n\\vskip ${k}pt\n\\wrapbox{l}{100}{\\picture width:100 height:60 {}}\nWRAPTEXT short\n\n\\section*{Nextsec}\n\nbody\n",
          "\\use{document}\n\\set vsize {200}\n",
        ).sheetText
        withClue(s"vskip ${k}pt: ") {
          s.indexWhere(_.contains("WRAPTEXT")) shouldBe 0
          s.indexWhere(_.contains("Nextsec")) shouldBe s.indexWhere(_.contains("body"))
        }
      }
    }

    "and the heading still ends up with the text after it (control)" in {
      (100 to 220).foreach { k =>
        val s = sheets(k)
        s.indexWhere(_.contains("Betasec")) shouldBe s.indexWhere(_.contains("body"))
      }
    }
  }
