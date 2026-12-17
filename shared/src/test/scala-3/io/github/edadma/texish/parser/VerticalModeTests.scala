package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Horizontal and vertical commands in the wrong mode, matched to TeX. Horizontal material met between paragraphs —
  * `\discretionary`, `\softhyphen`, `\unhbox`, `\quad`/`\qquad`, `\href`/`\url`, the leaders — begins a paragraph
  * with the running indent state, where it used to land on the vertical list (and some of it vanished). Vertical
  * material met inside a paragraph — `\hrule`, `\unvbox`, `\halign` — ends the paragraph first, where it used to be
  * set in the line. And the alignment and quotation environments open with `\par` and close with `\endparenv`, as
  * LaTeX's do, so text carried straight on after them continues flush and a blank line indents.
  */
class VerticalModeTests extends AnyFreeSpec with Matchers:

  /** Records every box handed to the typesetter (with the mode it went into), and every string drawn. */
  private class Recording extends HeadlessTypesetter:
    val added = ArrayBuffer[(Box, Mode)]()
    val drawn = ArrayBuffer[(String, Double, Double)]()
    override infix def add(box: Box): Typesetter =
      added += ((box, mode))
      super.add(box)
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += ((text, x, y))

    def at(s: String): (String, Double, Double) = drawn.find(_._1 == s).getOrElse(fail(s"'$s' was not drawn"))
    def x(s: String): Double                    = at(s)._2
    def y(s: String): Double                    = at(s)._3
    def margin: Double                          = getNumber("hoffset")
    def indented: Double                        = margin + getNumber("parindent")
    def em: Double                              = currentFont.size

    /** The modes the boxes picked out by `pf` went into. */
    def modesOf(pf: PartialFunction[Box, Unit]): Seq[Mode] = added.collect { case (b, m) if pf.isDefinedAt(b) => m }.toSeq

  private def run(body: String, prelude: String = ""): Recording =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(prelude + body + "\n"))
    t.end()
    t

  private def allInParagraphs(modes: Seq[Mode]): Unit =
    modes should not be empty
    all(modes) shouldBe a[ParagraphMode]

  private val long = "word " * 30

  // The first paragraph of a document is never indented, so each indent check follows a paragraph "A".
  "horizontal commands in vertical mode begin a paragraph" - {
    "\\discretionary: its no-break text is set, in a paragraph, indented" in {
      val t = run("A\n\n\\discretionary{PRE}{POST}{NOBR} after\n")
      allInParagraphs(t.modesOf { case _: DiscretionaryBox => })
      t.x("NOBR") shouldBe t.indented +- 1e-6
      t.y("after") shouldBe t.y("NOBR")
    }

    "\\discretionary after \\noindent starts flush" in {
      val t = run("A\n\n\\noindent\\par\n\\discretionary{PRE}{POST}{NOBR}\n")
      t.x("NOBR") shouldBe t.margin +- 1e-6
    }

    "\\softhyphen" in {
      val t = run("A\n\n\\softhyphen after\n")
      allInParagraphs(t.modesOf { case _: DiscretionaryBox => })
      t.x("after") shouldBe t.indented +- 1e-6
    }

    "\\unhbox: the box's content is set in a paragraph, not stranded on the vertical list" in {
      val t = run("\\setbox b \\hbox{INNER}\nA\n\n\\unhbox b\n")
      // set once into the \hbox when the register is filled, then spliced by \unhbox — into a paragraph
      val modes = t.modesOf { case c: CharBox if c.text == "INNER" => }
      modes.exists(_.isInstanceOf[ParagraphMode]) shouldBe true
      modes.exists(_.isInstanceOf[VerticalMode]) shouldBe false
      t.x("INNER") shouldBe t.indented +- 1e-6
    }

    "\\quad and \\qquad: the space opens the paragraph's first line" in {
      val q = run("A\n\n\\quad X\n")
      q.x("X") shouldBe (q.indented + q.em) +- 1e-6
      val qq = run("A\n\n\\qquad X\n")
      qq.x("X") shouldBe (qq.indented + 2 * qq.em) +- 1e-6
      allInParagraphs(q.modesOf { case h: HSpaceBox if (h.width - q.em).abs < 1e-6 => })
    }

    "\\hskip did so already (control)" in {
      val t = run("A\n\n\\hskip 10pt X\n")
      t.x("X") shouldBe (t.indented + 10) +- 1e-6
    }

    "\\href: the link and the text after it share a line" in {
      val t = run("A\n\n\\href{https://example.com/}{LINK} after\n")
      allInParagraphs(t.modesOf { case _: LinkBox => })
      t.x("LINK") shouldBe t.indented +- 1e-6
      t.y("after") shouldBe t.y("LINK")
    }

    "\\url" in {
      val t = run("A\n\n\\url{https://example.com/} after\n")
      allInParagraphs(t.modesOf { case _: LinkBox => })
      t.y("after") shouldBe t.y("https://example.com/")
    }

    "\\href inside a paragraph sits inline as before (control)" in {
      val t = run("\\noindent before \\href{https://example.com/}{LINK} after\n")
      Seq("LINK", "after").map(t.y).distinct shouldBe Seq(t.y("before"))
    }

    "\\hrulefill, \\dotfill and \\leaders" in {
      allInParagraphs(run("\\hrulefill\n").modesOf { case _: LeaderGlue => })
      allInParagraphs(run("\\dotfill\n").modesOf { case _: LeaderGlue => })
      allInParagraphs(run("\\leaders \\hbox{.} {20pt}\n").modesOf { case _: LeaderGlue => })
    }

    "while \\, \\; \\! \\: and the phantoms stay on the vertical list, as in LaTeX (control)" in {
      for cmd <- Seq("\\,", "\\;", "\\!", "\\:", "\\phantom{X}", "\\hphantom{X}", "\\smash{X}") do
        withClue(cmd) { run(s"$cmd\n").paragraphsStarted shouldBe 0 }
    }
  }

  "vertical commands inside a paragraph end it first" - {
    "\\hrule goes on the vertical list below the paragraph" in {
      val t = run("\\noindent before \\hrule after\n")
      t.modesOf { case _: RuleBox => } match
        case Seq(_: VerticalMode) =>
        case other                => fail(s"the rule went into $other")
      t.y("after") should be > t.y("before")
    }

    "\\hrule between paragraphs joins the vertical list as before (control)" in {
      run("A\n\n\\hrule\n\nB\n").modesOf { case _: RuleBox => } match
        case Seq(_: VerticalMode) =>
        case other                => fail(s"the rule went into $other")
    }

    "\\hrule inside an \\hbox stays in the box (control)" in {
      val modes = run("\\hbox{\\hrule width:10pt}\n").modesOf { case _: RuleBox => }
      modes should not be empty
      all(modes) shouldBe a[HBoxBuilder]
    }

    "\\unvbox" in {
      val t = run("\\setbox v \\vbox{\\hbox{VB}}\n\\noindent before \\unvbox v\n")
      all(t.modesOf { case h: HBox if h.boxes.exists { case c: CharBox => c.text == "VB"; case _ => false } => }) shouldBe
        a[VerticalMode]
      t.y("VB") should be > t.y("before")
    }

    "\\halign" in {
      val t = run("\\noindent before \\halign{#\\cr CELL\\cr}\n")
      t.y("CELL") should be > t.y("before")
    }
  }

  "the alignment and quotation environments end like lists" - {
    def doc(body: String) = run(body, "\\use{document}\n")

    for env <- Seq("center", "flushleft", "flushright", "quote", "quotation") do
      s"$env: text carried straight on continues flush" in {
        val t = doc(s"BEFORE $long\n\n\\begin{$env}\nINSIDE\n\\end{$env}\nAFTER $long")
        t.x("AFTER") shouldBe t.margin +- 1e-6
      }

      s"$env: a blank line after it indents" in {
        val t = doc(s"BEFORE $long\n\n\\begin{$env}\nINSIDE\n\\end{$env}\n\nAFTER $long")
        t.x("AFTER") shouldBe t.indented +- 1e-6
      }

      s"$env: a paragraph it interrupts keeps its own shape" in {
        val t = doc(s"\\noindent BEFORE $long\n\\begin{$env}\nINSIDE\n\\end{$env}\n")
        t.x("BEFORE") shouldBe t.margin +- 1e-6
      }
  }
