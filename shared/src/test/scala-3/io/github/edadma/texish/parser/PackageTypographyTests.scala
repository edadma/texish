package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer

/** Typesetting details the packages get right the way LaTeX does, checked from drawn positions: a title too long
  * for the measure breaks onto centred lines instead of overhanging; a list is spaced off the text around it, its
  * items' run-over lines hang, a description term hangs out to the enclosing margin and text carried on after the
  * list starts flush; a caption is centred when it fits and a justified paragraph when it does not; and the words a
  * package writes before a number or name ("et al.", "page 4", "Exercise 1.2") are tied so a line never ends
  * between them.
  */
class PackageTypographyTests extends AnyFreeSpec with Matchers:

  class RecordingTypesetter extends HeadlessTypesetter:
    val drawn = new ArrayBuffer[(String, Double, Double)]
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += ((text, x, y))

  /** Run a document to a fixed point and return the last pass's typesetter. */
  private def run(src: String): RecordingTypesetter =
    var last: RecordingTypesetter = null

    Console.withOut(new java.io.ByteArrayOutputStream) {
      Console.withErr(new java.io.ByteArrayOutputStream) {
        Passes.untilStable() { () => new RecordingTypesetter } { case t: RecordingTypesetter =>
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

  extension (t: RecordingTypesetter)
    def at(s: String): (String, Double, Double)          = t.drawn.find(_._1 == s).getOrElse(fail(s"'$s' was not drawn"))
    def x(s: String): Double                             = at(s)._2
    def y(s: String): Double                             = at(s)._3
    def margin: Double                                   = t.getNumber("hoffset")

  "title" - {
    "a book title wider than the measure breaks onto centred lines within the margins" in {
      // the headless metrics give every character 6 units at any size, so the title must outrun hsize / 6 characters
      val t = run(
        "\\use{book}\n\\title{A Course in Computer Programming for Everyone Who Wants One and Has a Little Time to Spare}\n\\author{A. N. Author}\n\\maketitle\n",
      )
      val words = Seq("A", "Course", "in", "Computer", "Programming", "for", "Everyone", "Who", "Wants", "One", "Spare")
      words.map(t.y).distinct.size should be > 1 // broken, not one overhanging line
      words.map(t.x).min should be > t.margin     // within the left margin, and in from it: centred, not flush
    }

    "a title that fits is set exactly as before, on one centred line" in {
      val t = run("\\use{book}\n\\title{Short}\n\\maketitle\n")
      val hsize = t.getNumber("hsize")
      val w     = t.drawn.find(_._1 == "Short").get
      (w._2 - t.margin) should be > 0.0
      (w._2 - t.margin) should be < hsize / 2
    }

    "document's \\maketitle breaks a long title too" in {
      val t = run(
        "\\use{document}\n\\set hsize {150}\n\\title{A Rather Long Title That Will Not Fit}\n\\maketitle\nbody\n",
      )
      Seq("A", "Rather", "Long", "Title", "That", "Will", "Not", "Fit").map(t.y).distinct.size should be > 1
    }
  }

  "lists" - {
    val long = "word " * 30

    "a paragraph before a list keeps its own margin, and the list is spaced off it" in {
      val t = run(
        s"\\use{document}\nBEFORE $long\n\\begin{itemize}\n\\item ITEMA $long\n\\item ITEMB short\n\\end{itemize}\nAFTER $long\n",
      )
      val bls = t.getGlue("baselineskip").naturalSize
      val beforeLines = t.drawn.filter(d => d._3 < t.y("ITEMA")).map(_._3).distinct
      t.drawn.filter(d => d._3 == beforeLines.max).map(_._2).min shouldBe t.margin // not pulled to the list margin
      (t.y("ITEMA") - beforeLines.max) should be >= bls + 4 // topsep above
      // listitemsep between the items: more than one baseline from the last line of ITEMA to ITEMB
      val itemALast = t.drawn.filter(d => d._3 < t.y("ITEMB") && d._3 >= t.y("ITEMA")).map(_._3).max
      (t.y("ITEMB") - itemALast) should be >= bls + 2
      (t.y("AFTER") - t.y("ITEMB")) should be >= bls + 4 // topsep below
    }

    "an item's run-over lines hang under its text, and text carried on after the list starts flush" in {
      val t = run(s"\\use{document}\n\\begin{itemize}\n\\item ITEMA $long\n\\end{itemize}\nAFTER $long\n")
      val textX    = t.x("ITEMA")
      val runovers = t.drawn.filter(d => d._3 > t.y("ITEMA") && d._3 < t.y("AFTER")).groupBy(_._3).values.map(_.map(_._2).min)
      runovers should not be empty
      runovers.forall(x => (x - textX).abs < 1e-6) shouldBe true
      t.x("AFTER") shouldBe t.margin // no indent: the paragraph the list interrupted carries on
    }

    "a description term hangs out to the enclosing margin and its run-over lines are indented" in {
      val t = run(s"\\use{document}\n\\begin{description}\n\\item[TERM] DEF $long\n\\end{description}\n")
      val indent = t.getNumber("listindent")
      t.x("TERM") shouldBe t.margin +- 1e-6
      val runovers = t.drawn.filter(_._3 > t.y("DEF")).filter(_._3 < t.getNumber("voffset") + t.getNumber("vsize"))
      runovers.map(_._2).min shouldBe (t.margin + indent) +- 1e-6
    }

    "afterlistindent 1 indents the text after a list" in {
      val t = run(s"\\use{document}\n\\set afterlistindent {1}\n\\begin{itemize}\n\\item ITEMA\n\\end{itemize}\nAFTER $long\n")
      t.x("AFTER") shouldBe (t.margin + t.getNumber("parindent")) +- 1e-6
    }

    "the spacing is settable" in {
      val t = run(
        "\\use{document}\n\\set listitemsep {0}\n\\begin{itemize}\n\\item ITEMA\n\\item ITEMB\n\\end{itemize}\n",
      )
      (t.y("ITEMB") - t.y("ITEMA")) shouldBe t.getGlue("baselineskip").naturalSize +- 1e-6
    }
  }

  "captions" - {
    "a caption that fits is centred, even in a float that is not \\centering" in {
      val t = run("\\use{document}\n\\figure[h]{\\vrule width:60pt height:20pt \\caption{Short.}}\nend\n")
      t.x("Figure") should be > t.margin + 50
    }

    "a caption too long for one line is a justified paragraph from the margin, even under \\centering" in {
      val cap = "LONGA " + ("caption " * 25) + "LONGZ"
      val t   = run(s"\\use{document}\n\\figure[h]{\\centering\\vrule width:60pt height:20pt \\caption{$cap}}\nend\n")
      t.x("Figure") shouldBe t.margin +- 1e-6
      val lines = t.drawn.filter(d => d._3 >= t.y("Figure") && d._3 <= t.y("LONGZ")).groupBy(_._3).toSeq.sortBy(_._1)
      lines.size should be > 1
      lines.forall(l => (l._2.map(_._2).min - t.margin).abs < 1e-6) shouldBe true // flush, not centred
    }

    "a caption inside a line still sets in place" in {
      val t = run("\\use{document}\n\\figure[h]{\\centerline{\\caption{Inline.}}}\nend\n")
      t.x("Figure") should be > t.margin
    }
  }

  "ties" - {
    val bib =
      """@book{htdp, author = {Felleisen, Matthias and Findler, Robert Bruce and Flatt, Matthew},
        |  title = {How to Design Programs}, publisher = {MIT Press}, year = 2018,
        |  annotation = {ANNOTATION text that runs on.}}
        |""".stripMargin

    lazy val bibFile: String =
      val f: Path = Files.createTempFile("texish-ties", ".bib")
      Files.write(f, bib.getBytes("UTF-8"))
      f.toFile.deleteOnExit()
      f.toString

    /** The last word of every line, over a sweep of measures: a tie is proved by no line ever ending at it, and the
      * same words typed with plain spaces (a control with the same widths) ending a line at some measure shows the
      * sweep can see such a break.
      */
    def lineEnds(src: Int => String): Seq[String] =
      (80 to 240 by 4).flatMap { h =>
        run(src(h)).drawn.groupBy(_._3).values.map(_.maxBy(_._2)._1)
      }

    val filler = "Some words go here before the names and the years, with more of them after to fill it out."

    "\"et al.\" is tied to the name and within itself, and an author-year citation's year to the name" in {
      val ends = lineEnds(h =>
        s"\\use{document}\n\\use{bibliography}\n\\bibliographydata{$bibFile}\n\\set hsize {$h}\n" +
          s"\\noindent $filler Xelleisen zt zl. (2018) and then (Xelleisen zt zl. 2018) $filler\n\n" +
          s"\\noindent $filler \\citet{htdp} and then \\citep{htdp} $filler\n",
      )
      ends.filter(Set("Xelleisen", "(Xelleisen", "zt", "zl.")) should not be empty // the control does break there
      ends.filter(Set("Felleisen", "(Felleisen", "et", "al.")) shouldBe empty
    }

    "an annotation is set apart from its entry: further in and smaller" in {
      val t = run(
        s"\\use{document}\n\\use{bibliography}\n\\bibliographydata{$bibFile}\n\\nocite{htdp}\n\\printbibliography[annotations]\n",
      )
      t.x("ANNOTATION") shouldBe (t.margin + t.getNumber("bibhang") + t.getNumber("bibannotationindent")) +- 1e-6
    }

    "the glossary's \"First used on page N\" keeps the word and the number together" in {
      val defn = "A program that translates a program into another language before it runs, at some length."
      val ends = lineEnds(h =>
        s"\\use{book}\n\\use{glossary}\n\\geometry twoside:off\n\\glossaryentry {compiler} {$defn}\n\\mainmatter\n" +
          s"\\chapter*{A}\n\\set hsize {$h}\n\\gls{compiler}\n\n\\noindent $defn First used on pagx 1. $defn First used on pagx 1.\n" +
          "\\backmatter\n\\set hsize {" + h + "}\n\\printglossary\n",
      )
      ends should contain("pagx") // the control does break there
      ends should not contain "page"
    }
  }
