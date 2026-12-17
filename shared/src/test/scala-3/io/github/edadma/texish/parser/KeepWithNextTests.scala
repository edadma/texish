package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Two page breaks found setting a programming textbook, each between things that belong together.
  *
  * A heading followed by `\label` or `\index` was left alone at the foot of a page. The heading's `\nobreak` makes the
  * space under it a non-break, but the label is a non-discardable item, so the paragraph's space after the label was
  * a legal break again (TeX's rule). The breakers now look through marks and anchors when they ask whether a space
  * follows material ([[Breakpoint]]), so the space after a label is a break only where the space before it would be.
  *
  * "(Solution on page N.)", written after its exercise, began the next page while the exercise ended this one: it is
  * a paragraph of its own below the exercise's space (two spaces, when the exercise ends in a listing). The solutions
  * package now puts a no-break above all of that space (`\addpenalty`), and the page builder leaves a space that
  * overflows waiting for the next box, as TeX's does, so the space has not yet been broken at when the note arrives.
  *
  * And the note after an exercise ending in a listing opened flush, where after one ending in text it is indented:
  * the listing's "text straight after me continues flush" state outlived the `\end{exercise}`. An environment's end
  * now closes it (`TypesetterHandler.closeBlockWatch`).
  */
class KeepWithNextTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    val drawn  = ArrayBuffer[(String, Double, Double)]()
    override def drawString(text: String, x: Double, y: Double): Unit =
      sheets.last += text
      drawn += ((text, x, y))
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]

    private def at(s: String) = drawn.find(_._1.contains(s)).getOrElse(throw new NoSuchElementException(s))

    /** Where the first string drawn that contains `s` starts, and its baseline. */
    def x(s: String): Double = at(s)._2
    def y(s: String): Double = at(s)._3

    /** The text of each sheet shipped, in order. */
    def sheetText: Seq[String] = sheets.init.map(_.mkString(" ")).toSeq

  private def run(src: String): Recording =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(src + "\n"))
    t.end()
    t

  /** Process a document and return the page builder's list, left unshipped for inspection. */
  private def pageList(src: String): List[Box] =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(src))
    t.mode.asInstanceOf[Builder].list

  /** The page a string is first drawn on, or -1. */
  private def pageOf(sheets: Seq[String], s: String): Int = sheets.indexWhere(_.contains(s))

  /** Whether a page could end anywhere between the line drawing `from` and the line drawing `to`, by the rule the
    * page builder uses.
    */
  private def breakBetween(items: List[Box], from: String, to: String): Boolean =
    def draws(b: Box, s: String): Boolean = b match
      case h: HBox => h.boxes.exists(c => draws(c, s))
      case c: CharBox => c.text.contains(s)
      case _ => false
    val v = items.toVector
    val a = v.indexWhere(draws(_, from))
    val b = v.indexWhere(draws(_, to))
    withClue(s"'$from' at $a, '$to' at $b: ") { a should be >= 0; b should be > a }
    (a + 1 until b).exists { i =>
      v(i) match
        case p: Penalty => p.penalty < Penalty.Inhibit
        case g: Glue    => !g.nobreak && Breakpoint.followsMaterial(v, i)
        case _          => false
    }

  "a heading followed by a label" - {
    // A small page, and a \vskip of every height that moves the heading across the foot of the second page.
    def sheets(k: Int, after: String, heading: String = "\\section{Betasec}"): Seq[String] =
      run(
        "\\use{document}\n\\set vsize {200}\n" +
          s"\\section*{Alphasec}\n\nfiller text\n\n\\eject\nmore text\n\n\\vskip ${k}pt\n$heading$after\n\nbody text\n",
      ).sheetText

    def keeps(after: String, heading: String = "\\section{Betasec}"): Unit =
      val seen = (100 to 220).map { k =>
        val s = sheets(k, after, heading)
        withClue(s"vskip ${k}pt: ") {
          pageOf(s, "Betasec") should be >= 1
          pageOf(s, "Betasec") shouldBe pageOf(s, "body")
        }
        pageOf(s, "Betasec")
      }
      seen.toSet should contain allOf (1, 2) // the sweep really moved the heading onto the next page

    "is never left alone at the foot of a page" in keeps("\\label{sec:b}")

    "nor with a label on the next line" in keeps("\n\\label{sec:b}")

    "nor with an index entry, or several labels and entries" in {
      keeps("\\index{betas}")
      keeps("\\label{sec:b}\\index{betas}\\label{sec:c}\\index{gammas}")
    }

    "at every level, starred or not" in {
      keeps("\\label{x}", "\\section*{Betasec}")
      keeps("\\label{x}", "\\subsection{Betasec}")
      keeps("\\label{x}", "\\subsection*{Betasec}")
      keeps("\\label{x}", "\\subsubsection{Betasec}")
      keeps("\\label{x}", "\\subsubsection*{Betasec}")
    }

    "and with nothing after it, as before (control)" in keeps("")

    "and the book's headings hold the same way" in {
      for heading <- Seq("\\chapter{Gamma}", "\\chapter*{Gamma}", "\\section{Delta}", "\\section*{Delta}") do
        val items = pageList(
          s"\\use{book}\n\\mainmatter\n$heading\\label{h}\\index{h}\n\nBODY text\n\nMORE text\n\n",
        )
        withClue(s"$heading: ") {
          breakBetween(items, if heading.contains("chapter") then "Gamma" else "Delta", "BODY") shouldBe false
        }
      // and a numbered chapter's number line stays with its title
      breakBetween(pageList("\\use{book}\n\\mainmatter\n\\chapter{Gamma}\n\nBODY text\n\n"), "Chapter", "Gamma") shouldBe false
    }

    "and an epigraph under a chapter stays with the heading and the text" in {
      val items = pageList(
        "\\use{book}\n\\mainmatter\n\\chapter{Gamma}\n\\epigraph{QUOTED words}{SOURCE name}\n\nBODY text\n\nMORE text\n\n",
      )
      breakBetween(items, "Gamma", "QUOTED") shouldBe false
      breakBetween(items, "QUOTED", "SOURCE") shouldBe false
      breakBetween(items, "SOURCE", "BODY") shouldBe false
      breakBetween(items, "BODY", "MORE") shouldBe true // and the text runs on as usual (control)
    }
  }

  "a label after a line of text still leaves the break below that line (control)" in {
    // looking through a label must not take away a break the label merely follows
    val items = pageList("\\use{document}\nFIRST paragraph\n\n\\label{x}\nSECOND paragraph\n\n")
    breakBetween(items, "FIRST", "SECOND") shouldBe true
  }

  "a solution's note written after its exercise" - {
    val preamble =
      "\\use{book}\n\\use{theorem}\n\\use{solutions}\n\\global\\set solutionmarkers {1}\n" +
        "\\newtheorem{exercise}{Exercise}[section]\n\\set vsize {200}\n\\mainmatter\n\\chapter*{Alpha}\n\n"

    def sheets(k: Int, ending: String = ""): Seq[String] =
      run(
        preamble + s"filler text\n\n\\eject\nmore text\n\n\\vskip ${k}pt\n" +
          s"\\begin{exercise}\nDo EXLAST now.\n$ending\\end{exercise}\n\\begin{solution}\nAnswer.\n\\end{solution}\n\nAFTER text.\n",
      ).sheetText

    def stays(ending: String, last: String): Unit =
      // every point, so the sweep passes through the heights where each space below the exercise overflows
      val seen = (100 to 240).map { k =>
        val s = sheets(k, ending)
        withClue(s"vskip ${k}pt: ") {
          pageOf(s, last) should be >= 1
          pageOf(s, "Solution") shouldBe pageOf(s, last)
        }
        pageOf(s, last)
      }
      seen.toSet should contain allOf (1, 2)

    "stays on the page of the exercise's last line" in stays("", "EXLAST")

    "and of a listing the exercise ends with, whose own space below comes first" in {
      // with codebelow set, the space under the listing and the exercise's space below are two spaces in a row
      stays("\\set codebelow {4pt}\n\\code{val LASTCODE = 1}\n", "LASTCODE")
      stays("\\code{val LASTCODE = 1}\n", "LASTCODE")
    }

    "keeps the space between the exercise and the note as it was" in {
      // the note set by hand where the package sets it, with nothing moved, is the measure
      def gap(after: String): Double =
        val t = run(preamble + "\\begin{exercise}\nDo EXLAST now.\n\\end{exercise}\n" + after + "\n\nNEXT text\n")
        t.y("(Solution") - t.y("EXLAST")
      val byHand = gap("\\label{q}\\space{\\itshape (Solution on page~1.)}")
      gap("\\begin{solution}\nAnswer.\n\\end{solution}") shouldBe byHand +- 1e-6
    }

    "and with markers off nothing is moved (control)" in {
      val items = pageList(
        preamble + "\\global\\set solutionmarkers {0}\n" +
          "\\begin{exercise}\nDo EXLAST now.\n\\end{exercise}\n\\begin{solution}\nAnswer.\n\\end{solution}\n\nNEXT text\n\n",
      )
      breakBetween(items, "EXLAST", "NEXT") shouldBe true
    }

    "and written inside the exercise it still runs on from the last line (control)" in {
      val s = run(
        preamble + "\\begin{exercise}\nDo EXLAST now.\n\\begin{solution}\nAnswer.\n\\end{solution}\n\\end{exercise}\n",
      ).sheetText
      s.exists(p => p.contains("now.") && p.contains("Solution")) shouldBe true
      val items = pageList(
        preamble + "\\begin{exercise}\nDo EXLAST now.\n\\begin{solution}\nAnswer.\n\\end{solution}\n\\end{exercise}\n\nNEXT text\n\n",
      )
      // one line holds both the last word and the note: no vertical item comes between them
      items.exists {
        case h: HBox =>
          def has(b: Box, s: String): Boolean = b match
            case h: HBox    => h.boxes.exists(has(_, s))
            case c: CharBox => c.text.contains(s)
            case _          => false
          has(h, "EXLAST") && has(h, "Solution")
        case _ => false
      } shouldBe true
    }
  }

  "an exercise ending in a listing" - {
    // A listing leaves the indent off so text written straight after it carries its paragraph on, flush. That must
    // not reach past the \end of the environment the listing ends: the note after the exercise, or a paragraph,
    // opens as it does after an exercise ending in text.
    val preamble =
      "\\use{book}\n\\use{theorem}\n\\use{solutions}\n\\global\\set solutionmarkers {1}\n" +
        "\\newtheorem{exercise}{Exercise}[section]\n\\mainmatter\n\\chapter*{Alpha}\n\n"

    def noteX(ending: String): Double =
      run(preamble + s"\\begin{exercise}\nDo EXLAST now.\n$ending\\end{exercise}\n\\begin{solution}\nAnswer.\n\\end{solution}\n\n")
        .x("(Solution")

    "sets the solution note where one after text is set" in {
      val afterText = noteX("")
      noteX("\\code{val x = 1}\n") shouldBe afterText +- 1e-6
      noteX("\\begin{code}\nval x = 1\n\\end{code}\n") shouldBe afterText +- 1e-6
      noteX("\\begin{verbatim}\nval x = 1\n\\end{verbatim}\n") shouldBe afterText +- 1e-6
    }

    "and the same for a paragraph after the exercise" in {
      def nextX(ending: String): Double =
        run(preamble + s"\\begin{exercise}\nDo EXLAST now.\n$ending\\end{exercise}\nNEXT text here.\n").x("NEXT")
      nextX("\\code{val x = 1}\n") shouldBe nextX("") +- 1e-6
    }

    "while text straight after a listing inside the exercise still runs on flush (control)" in {
      val t = run(preamble + "\\begin{exercise}\nDo EXLAST now.\n\\code{val x = 1}\nMORE text.\n\\end{exercise}\n")
      t.x("MORE") shouldBe t.getNumber("hoffset") +- 1e-6
    }

    "and text straight after a list still runs on flush (control)" in {
      val t = run(preamble + "\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\nAFTER text.\n")
      t.x("AFTER") shouldBe t.getNumber("hoffset") +- 1e-6
    }
  }

  "\\pageroom read while a space overflows the page ships no page (control for the waiting space)" in {
    // \pageroom is read inside a value (\set r {\pageroom}); were the waiting space's break taken there, the page would
    // ship mid-evaluation and lose its head and foot. Every page must still carry both.
    (150 to 200 by 2).foreach { k =>
      val s = run(
        "\\use{document}\n\\set vsize {200}\n\\def headline {HEADL}\n\\def footline {FOOTL}\n" +
          s"first text\n\n\\vskip ${k}pt\n\\set r {\\pageroom}\nsecond text\n",
      ).sheetText
      withClue(s"vskip ${k}pt: ") {
        s.length should be >= 1
        s.foreach { p => p should include("HEADL"); p should include("FOOTL") }
      }
    }
  }

  "\\addpenalty" - {
    "goes above the whole run of space at the foot of the list, and the labels among it" in {
      val items = pageList("A line\n\n\\vskip 7pt\\label{q}\\vskip 5pt\\addpenalty{10000}").toVector
      val p     = items.indexWhere { case p: Penalty => p.penalty == Penalty.Inhibit; case _ => false }
      p should be > 0
      items(p - 1) shouldBe a[HBox] // straight after the line
      items.drop(p + 1).map(_.getClass.getSimpleName) shouldBe Vector("Glue", "LabelBox", "Glue")
    }

    "goes at the end when no space trails" in {
      pageList("A line\n\n\\addpenalty{-50}").last match
        case p: Penalty => p.penalty shouldBe -50
        case other      => fail(s"last item is $other")
    }

    "does nothing inside a paragraph" in {
      pageList("A line \\addpenalty{10000} more\n\n").exists(_.isInstanceOf[Penalty]) shouldBe false
    }
  }
