package io.github.edadma.texish.parser

import java.nio.charset.StandardCharsets
import java.nio.file.Files

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Listing defects found proofreading a programming textbook's first chapter, each fixed where it arises:
  *
  *   - a listing read from a file is set byte for byte — `\verbatimfile` never strips the indentation common to its
  *     lines, and `\codefile` strips it only from an excerpt (`region:`, `lines:`), as LaTeX's `\verbatiminput` and
  *     `\lstinputlisting` keep every space;
  *   - a tilde in `\mono{…}` is a tie, as `~` is everywhere (and as in LaTeX's `\texttt`); `\~` is the tilde;
  *   - `codekeeplines` / `verbatimkeeplines` keep a short listing whole, on the page and inside a breaking box;
  *   - `codeminlines` counts non-blank lines, so a blank line after a lone `import` cannot stand in for a second line.
  */
class ListingExactTests extends AnyFreeSpec with Matchers:

  /** Records every box handed to the typesetter and the strings of each shipped sheet. */
  private class Recording extends HeadlessTypesetter:
    val added  = ArrayBuffer[Box]()
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)
    override def drawString(text: String, x: Double, y: Double): Unit = sheets.last += text
    override def ejectPageTarget(): Unit                               = sheets += new ArrayBuffer[String]
    val warnings = ArrayBuffer[String]()
    warningSink = msg => warnings += msg

    /** The strings of each sheet shipped, in order. */
    def sheetText: Seq[Seq[String]] = sheets.init.map(_.toSeq).toSeq

    /** The text of each listing line added, in order. */
    def lineTexts: Seq[String] =
      added.collect { case h: HBox => h.boxes.collect { case c: CharBox => c.text }.mkString }.toSeq

    def penalties: Seq[Int] = added.collect { case p: Penalty => p.penalty }.toSeq

  private def texts(box: Box): Seq[String] = box match
    case v: VerticalBox  => v.boxes.toSeq.flatMap(texts)
    case h: HBox         => h.boxes.toSeq.flatMap(texts)
    case c: CharBox      => Seq(c.text)
    case _               => Nil

  /** Process `src` in a fresh document whose directory holds the given (name -> content) files. */
  private def run(src: String, files: (String, String)*): Recording =
    val dir = Files.createTempDirectory("texish-listing-exact-")
    files.foreach((name, content) => Files.write(dir.resolve(name), content.getBytes(StandardCharsets.UTF_8)))
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.setBaseDir(dir.toString)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(src + "\n"))
    t.end()
    t

  "a listing read from a file keeps every leading space" - {
    // every line of a spreadsheet grid starts with spaces: the common indentation is part of the output
    val grid = "     |A    B\n    1|\n    2|\n"

    "\\verbatimfile sets program output byte for byte" in {
      run("\\verbatimfile{grid.out}", "grid.out" -> grid).lineTexts shouldBe Seq("     |A    B", "    1|", "    2|")
    }

    "\\verbatimfile keeps the indentation of an excerpt too" in {
      run("\\verbatimfile lines:2-3 {grid.out}", "grid.out" -> grid).lineTexts shouldBe Seq("    1|", "    2|")
    }

    "\\codefile keeps a whole file that is indented throughout" in {
      run("\\codefile{a.txt}", "a.txt" -> "  x = 1\n    y = 2\n").lineTexts shouldBe Seq("  x = 1", "    y = 2")
    }

    "the control: the verbatim environment, which never stripped, sets the same text the same way" in {
      run("\\begin{verbatim}\n     |A    B\n    1|\n    2|\n\\end{verbatim}").lineTexts shouldBe
        Seq("     |A    B", "    1|", "    2|")
    }

    "the deliberate case stays: a \\codefile region or line range cut from inside a function sits at the margin" in {
      val src = "def f() =\n  // tag::body[]\n  val x = 1\n    x\n  // end::body[]\n"
      run("\\codefile region:body {a.txt}", "a.txt" -> src).lineTexts shouldBe Seq("val x = 1", "  x")
      run("\\codefile lines:3-4 {a.txt}", "a.txt" -> src).lineTexts shouldBe Seq("val x = 1", "  x")
    }
  }

  "a tilde in \\mono" - {
    def monoText(body: String): String =
      run("\\noindent " + body + "\\par").added.toSeq.flatMap(texts).mkString

    "\\~ is the tilde, in \\mono as anywhere" in {
      monoText("\\mono{\\~/bin}") shouldBe "~/bin"
    }

    "the control: a bare ~ is a tie, as in LaTeX's \\texttt, and prints no tilde" in {
      monoText("\\mono{a~b}") should not include "~"
    }
  }

  "keeplines keeps a short listing whole" - {
    def lines(n: Int, tag: String) = (1 to n).map(i => s"$tag$i").mkString("\n")

    "every break inside a listing of at most codekeeplines lines is forbidden" in {
      run(s"\\set codekeeplines 4\n\\set codelinepenalty 100\n\\code{${lines(4, "a")}}").penalties shouldBe
        Seq.fill(3)(Penalty.Inhibit)
    }

    "the control: a longer listing breaks as before, and with the setting off nothing changes" in {
      run(s"\\set codekeeplines 4\n\\set codelinepenalty 100\n\\code{${lines(5, "a")}}").penalties shouldBe
        Seq.fill(4)(100)
      run(s"\\code{${lines(4, "a")}}").penalties shouldBe empty
    }

    "verbatim listings have their own setting, which \\verbatimfile and the environment share" in {
      run(s"\\set verbatimkeeplines 4\n\\begin{verbatim}\n${lines(3, "v")}\n\\end{verbatim}").penalties shouldBe
        Seq.fill(2)(Penalty.Inhibit)
      run("\\set verbatimkeeplines 4\n\\verbatimfile{p.out}", "p.out" -> lines(3, "v")).penalties shouldBe
        Seq.fill(2)(Penalty.Inhibit)
      run(s"\\set codekeeplines 4\n\\begin{verbatim}\n${lines(3, "v")}\n\\end{verbatim}").penalties shouldBe empty
    }

    // a page of about eight lines: five lines of filler, then a six-line listing that does not fit below them
    val page   = "\\set vsize 100\n\\set codeleading 12\n\\set verbatimleading 12\n"
    val filler = s"\\code{${lines(5, "f")}}\n"
    def sheetsOf(t: Recording, tag: String): Seq[Int] =
      t.sheetText.zipWithIndex.collect { case (s, i) if s.exists(_.startsWith(tag)) => i }

    "on the page: the listing moves whole to the next page instead of splitting" in {
      val split = run(page + filler + s"\\code{${lines(6, "L")}}")
      sheetsOf(split, "L") shouldBe Seq(0, 1) // the control: without the setting it splits
      val kept = run(page + "\\set codekeeplines 7\n" + filler + s"\\code{${lines(6, "L")}}")
      sheetsOf(kept, "L") shouldBe Seq(1)
      kept.warnings.filter(_.contains("overfull")) shouldBe empty
    }

    "the space around a listing is a breakpoint, so kept listings between one-line paragraphs still paginate" in {
      // A solutions page: a run-in line, a kept listing, a line, a kept output listing, over and over. The page may
      // break only around the listings; with `above`/`below` space that could not be broken at, it could not break
      // at all, and pages came out overfull with text set over the folio.
      val block = (k: Int) => s"Exercise $k says:\n\\code{${lines(6, s"c${k}x")}}\nand prints:\n\\code{${lines(3, s"o${k}x")}}\n\n"
      val src   = "\\set vsize 200\n\\set codeleading 12\n\\set codeabove 4\n\\set codebelow 4\n\\set codekeeplines 10\n" +
        (1 to 12).map(block).mkString
      val t = run(src)
      t.warnings.filter(_.contains("overfull")) shouldBe empty
      t.sheetText.length should be > 3
      for k <- 1 to 12; tag <- Seq(s"c${k}x", s"o${k}x") do withClue(tag)(sheetsOf(t, tag).length shouldBe 1)
    }

    "but not at the space above it: the line that introduces a listing goes with it" in {
      // six lines of filler, then an introducing line and a kept listing: there is room for the line, not the listing
      val src = "\\set vsize 100\n\\set codeleading 12\n\\set codeabove 4\n\\set codebelow 4\n\\set codekeeplines 10\n" +
        s"\\code{${lines(6, "f")}}\nIntro:\n\\code{${lines(4, "L")}}\nAfter.\n"
      val t = run(src)
      sheetsOf(t, "L") shouldBe Seq(1)
      sheetsOf(t, "Intro:") shouldBe Seq(1)
      t.warnings.filter(_.contains("overfull")) shouldBe empty
    }

    "inside a box that breaks across pages: \\vsplit does not cut the listing" in {
      // a taller page, so the box's first piece has room for several lines below the filler
      val box =
        "\\use{box}\n\\set boxminpiece 12pt\n\\set vsize 160\n\\set verbatimleading 12\n" + filler +
          s"\\begin{framed}\nSome words.\n\\begin{verbatim}\n${lines(9, "V")}\n\\end{verbatim}\n\\end{framed}\n"
      val split = run(box)
      sheetsOf(split, "V") shouldBe Seq(0, 1) // the control: the box cuts the verbatim
      val kept = run("\\set verbatimkeeplines 10\n" + box)
      sheetsOf(kept, "V") shouldBe Seq(1)
      kept.sheetText.head should contain("Some") // the box still breaks, before the listing
      kept.warnings.filter(_.contains("overfull")) shouldBe empty
    }

    "inside a box, the introducing line stays with a kept listing, and a box that cannot be cut moves whole" in {
      // with verbatimabove the only breaks in this body are after the listing: none fits the rest of the first page,
      // so the box starts on the next page rather than running past the foot of this one
      val box =
        "\\use{box}\n\\set boxminpiece 12pt\n\\set vsize 160\n\\set verbatimleading 12\n\\set verbatimabove 4\n" +
          "\\set verbatimbelow 4\n\\set verbatimkeeplines 10\n" + filler +
          s"\\begin{framed}\nSome words.\n\\begin{verbatim}\n${lines(9, "V")}\n\\end{verbatim}\nMore words.\n\\end{framed}\n"
      val t = run(box)
      sheetsOf(t, "V") shouldBe Seq(1)
      sheetsOf(t, "Some") shouldBe Seq(1)
      t.warnings.filter(_.contains("overfull")) shouldBe empty
    }
  }

  "a diagram edge label wider than the gap between its nodes" - {
    // \message writes to System.err, so that stream is what is captured
    def stderrOf(gap: Int): String =
      val buf  = new java.io.ByteArrayOutputStream
      val prev = System.err
      System.setErr(new java.io.PrintStream(buf, true, "UTF-8"))
      try
        run(
          s"\\use{diagram}\n\\picture width:300 height:60 {\n\\node{a}{at 40 30}{in}\n\\node{b}{right a $gap}{out}\n" +
            "\\edge[a rather long label]{a}{b}\n}\n",
        )
      finally System.setErr(prev)
      buf.toString("UTF-8")

    "is reported, with both widths, since it runs over the nodes' outlines" in {
      val err = stderrOf(20)
      err should include("diagram: the edge label 'a rather long label'")
      err should include("the gap between its nodes is 20pt")
    }

    "the control: a label that fits says nothing" in {
      stderrOf(200) should not include "diagram: the edge label"
    }
  }

  "codeminlines counts non-blank lines" - {
    // the shape of a program that imports a module: an import, a blank line, then the program
    val program = "\\code{import avin.io\n\nmain()\n  a\n  b\n  c}"

    "a break after an import and a blank line is forbidden, however large the blank-line bonus" in {
      // breaks before: the blank, main(), a, b, c
      run("\\set codeminlines 2\n\\set codelinepenalty 100\n\\set codeblankpenalty -100\n" + program).penalties shouldBe
        Seq(Penalty.Inhibit, Penalty.Inhibit, 100, 100, Penalty.Inhibit)
    }

    "the control: a listing with no blank line is governed exactly as before" in {
      run("\\set codeminlines 2\n\\code{a\nb\nc\nd\ne}").penalties shouldBe Seq(Penalty.Inhibit, Penalty.Inhibit)
    }

    "on the page, the import is not left alone at the foot" in {
      // a page that has room for exactly the import and the blank line after six lines of filler
      val page   = "\\set vsize 100\n\\set codeleading 12\n\\set raggedbottom 1\n\\topskip 10pt plus 60pt\n"
      val filler = s"\\code{${(1 to 6).map(i => s"f$i").mkString("\n")}}\n"
      val tuning = "\\set codelinepenalty 100\n\\set codeblankpenalty -100\n\\set codeminlines 2\n"
      val t      = run(page + tuning + filler + program)
      val first  = t.sheetText.indexWhere(_.exists(_.startsWith("import")))
      t.sheetText(first) should contain("main()")
      t.warnings.filter(_.contains("overfull")) shouldBe empty
    }
  }
