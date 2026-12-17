package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Typesetting rules found proofreading a book's first fascicle: TeX's space factor (no sentence space after an
  * initial, `\@`, `\frenchspacing`), a spaced em dash kept off the start of a line, listings that prefer to break at a
  * blank line, running-head marks that survive a page shipped inside a group, and one highlighting path for
  * `\code[lang]` and `\codefile`.
  */
class EngineTypographyTests extends AnyFreeSpec with Matchers:

  /** Records every box the typesetter is handed, and every string drawn, sheet by sheet. */
  private class Recording extends HeadlessTypesetter:
    val added  = ArrayBuffer[Box]()
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    val drawn  = ArrayBuffer[(String, Double)]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)
    override def drawString(text: String, x: Double, y: Double): Unit =
      sheets.last += text
      drawn += ((text, x))
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]

    /** The strings of each sheet shipped, in order. */
    def sheetText: Seq[Seq[String]] = sheets.init.map(_.toSeq).toSeq

  private def run(body: String, prelude: String = ""): Recording =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(prelude + body))
    t.end()
    t

  /** The horizontal list of the paragraph the body opens, before it is broken (no `\par`). */
  private def hboxOf(body: String, prelude: String = ""): Seq[Box] =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(prelude + "\\noindent " + body)
    t.mode match
      case b: ParagraphMode => b.list.filterNot(_.isInstanceOf[HSpaceBox])
      case m                => fail(s"not in a paragraph: $m")

  /** The widths of the interword glue in an hbox, in order. */
  private def spaces(body: String, prelude: String = ""): Seq[Double] =
    hboxOf(body, prelude).collect { case g: Glue => g.naturalSize }

  private val t0       = new HeadlessTypesetter
  private val normal   = t0.getGlue("spaceskip").naturalSize
  private val sentence = t0.getGlue("xspaceskip").naturalSize

  "the space factor" - {
    "a period after a lowercase letter ends a sentence" in {
      spaces("It ended. Then") shouldBe Seq(normal, sentence)
    }

    "a period after a capital is an initial, with an ordinary space after it" in {
      spaces("Edward A. Maxedon") shouldBe Seq(normal, normal)
      spaces("J. R. R. Tolkien") shouldBe Seq(normal, normal, normal)
      spaces("the U.S.A. is") shouldBe Seq(normal, normal)
    }

    "a capital set in another font still counts" in {
      spaces("Edward \\bold{A}. Maxedon") shouldBe Seq(normal, normal)
    }

    "closing parentheses and quotes are transparent" in {
      spaces("it ended.) Then") shouldBe Seq(normal, sentence)
      spaces("it ended.'' Then") shouldBe Seq(normal, sentence)
      spaces("(see A.) Then") shouldBe Seq(normal, normal)
    }

    "\\@ before the period ends a sentence after a capital" in {
      spaces("written in C\\@. Then") shouldBe Seq(normal, normal, sentence)
    }

    "\\@ sets nothing visible and keeps the run whole, kerning and all" in {
      val boxes = hboxOf("C\\@.")
      boxes.collect { case c: CharBox => c.text } shouldBe Seq("C.")
      boxes.map(_.width).sum shouldBe hboxOf("C.").map(_.width).sum +- 0.01
    }

    "\\@ after a capital in another font, or after a box, still ends the sentence" in {
      spaces("in \\bold{C}\\@. Then") shouldBe Seq(normal, sentence)
      spaces("in \\hbox{C}\\@. Then") shouldBe Seq(normal, sentence)
    }

    "the \\TeX logo ends with \\@, as LaTeX's does, so a sentence may end with it" in {
      spaces("about \\TeX. Then", "\\use{base}\n") shouldBe Seq(normal, sentence)
    }

    "abbreviations still take an ordinary space" in {
      spaces("Mr. Smith") shouldBe Seq(normal)
    }

    "\\frenchspacing turns sentence spaces off, \\nonfrenchspacing back on, and it is group-local" in {
      spaces("It ended. Then", "\\frenchspacing ") shouldBe Seq(normal, normal)
      spaces("It ended. Then", "\\frenchspacing\\nonfrenchspacing ") shouldBe Seq(normal, sentence)
      spaces("It ended. Then", "{\\frenchspacing}") shouldBe Seq(normal, sentence)
    }
  }

  "a spaced em dash" - {
    def shape(boxes: Seq[Box]): Seq[String] =
      boxes.collect {
        case g: Glue    => if g.nobreak then "tie" else "space"
        case c: CharBox => c.text
      }

    "is tied to the word before it, and the space after it may still break" in {
      shape(hboxOf("word --- word")) shouldBe Seq("word", "tie", "\u2014", "space", "word")
      shape(hboxOf("word \u2014 word")) shouldBe Seq("word", "tie", "\u2014", "space", "word")
    }

    "after a sentence space too" in {
      shape(hboxOf("end. --- word")) shouldBe Seq("end.", "tie", "\u2014", "space", "word")
    }

    "only when emdashtie is on" in {
      shape(hboxOf("word --- word", "\\set emdashtie 0\n")) shouldBe Seq("word", "space", "\u2014", "space", "word")
    }

    "an en dash and an unspaced em dash are left alone" in {
      shape(hboxOf("word -- word")) shouldBe Seq("word", "space", "\u2013", "space", "word")
      shape(hboxOf("word---word")) shouldBe Seq("word\u2014word")
    }

    "never begins a line of a paragraph" in {
      // a narrow measure, where without the tie the breaker would put a dash at the head of a line
      val words = (1 to 30).map(i => if i % 3 == 0 then "aaaa ---" else "bb").mkString(" ")
      def lineHeads(prelude: String) =
        val t    = run(s"$prelude\\set hsize 60\n\\set parindent 0\n$words\n")
        val left = t.drawn.map(_._2).min
        t.drawn.filter(_._2 < left + 0.01).map(_._1).toSeq
      val heads = lineHeads("")
      heads.length should be > 5 // several lines
      heads.exists(_.startsWith("\u2014")) shouldBe false
      // the control: without the tie the same paragraph does begin a line with the dash
      lineHeads("\\set emdashtie 0\n").exists(_.startsWith("\u2014")) shouldBe true
    }
  }

  "listing page breaks" - {
    def penalties(t: Recording): Seq[Int] = t.added.collect { case p: Penalty => p.penalty }.toSeq

    val body = "\\code{a\nb\n\nc\nd}"

    "add nothing by default" in {
      penalties(run(body)) shouldBe empty
    }

    "take codelinepenalty between lines and codeblankpenalty after a blank line" in {
      // breaks before: b (line), the blank (line), c (after a blank), d (line)
      penalties(run(body, "\\set codelinepenalty 100\n\\set codeblankpenalty -50\n")) shouldBe Seq(100, 100, -50, 100)
    }

    "leave codeminlines in charge at either end" in {
      penalties(run(body, "\\set codeminlines 2\n\\set codelinepenalty 100\n\\set codeblankpenalty -50\n")) shouldBe
        Seq(Penalty.Inhibit, 100, -50, Penalty.Inhibit)
    }

    "verbatim listings have their own pair" in {
      penalties(run("\\begin{verbatim}\na\n\nb\n\\end{verbatim}\n", "\\set verbatimblankpenalty -50\n")) shouldBe Seq(-50)
      penalties(run("\\begin{verbatim}\na\n\nb\n\\end{verbatim}\n", "\\set codeblankpenalty -50\n")) shouldBe empty
    }

    "with a stretchable topskip, the page breaks at a nearby blank line instead of mid-function" in {
      // thirty lines of code, blank lines every eight; the page holds a little over twenty
      val code  = (1 to 30).map(i => if i % 8 == 0 then "" else f"line$i%02d").mkString("\n")
      val setup = "\\set vsize 260\n\\topskip 10pt plus 60pt\n\\set raggedbottom 1\n"
      val plain = run(s"\\code{$code}\n", setup).sheetText
      val tuned = run(s"\\code{$code}\n", setup + "\\set codelinepenalty 100\n\\set codeblankpenalty -100\n").sheetText
      // without the penalties the page is filled to the last line that fits, mid-block
      plain.head.last shouldBe "line21"
      // with them, it ends at the blank line after line 15 and the next block opens the next page
      tuned.head.filter(_.trim.nonEmpty).last shouldBe "line15"
      tuned(1).head shouldBe "line17"
    }

    "a rigid topskip pads exactly as before" in {
      val t = run("\\set vsize 260\nabc\n")
      t.added.collectFirst { case g: Glue if g.stretch > 0 && g.nobreak => g } shouldBe None
    }
  }

  "running-head marks" - {
    def book(body: String): Seq[Seq[String]] =
      // a head that names the section stream on every page; it is drawn after the body, so each sheet's last string
      run(body, "\\use{book}\n\\def headline {HEAD\\the\\firstsubmark}\n").sheetText

    val filler = Seq.fill(140)("filler").mkString(" ")

    "a page shipped inside a group does not lose its marks" in {
      // Betasec starts on the first page; the paragraph inside the braces crosses into the next page, which has no
      // section of its own and must still be headed Betasec. Before the fix the page shipped inside the group set its
      // marks locally, the group closing undid them, and the page after read Alphasec.
      val sheets = book(
        s"\\mainmatter\n\\chapter{Chap}\n\\section*{Alphasec}\n$filler\n\n\\section*{Betasec}\n{$filler $filler $filler $filler $filler\\par}\n" +
          s"$filler $filler $filler\n",
      )
      sheets.length should be > 2
      sheets.drop(1).flatMap(_.filter(_.startsWith("HEAD"))) should contain only "HEADBetasec"
    }

    "a float that ships a page from inside its group does not bring back the previous section" in {
      // The fascicle's case: Betasec begins at the foot of a page, and a \table after its first paragraph does not
      // fit there, so adding the float ships the page — inside \table's own group. The pages after must be headed
      // Betasec; before the fix they read the mark in force when the group opened.
      val sheets = book(
        s"\\mainmatter\n\\chapter{Chap}\n\\section*{Alphasec}\n$filler $filler\n\n\\section*{Betasec}\nfiller\n\n" +
          s"\\table[htb]{\\hbox{TABLEBODY}\\vskip 200pt\\caption{A table}}\n\n$filler $filler $filler\n",
      )
      val withTable = sheets.indexWhere(_.contains("TABLEBODY"))
      withTable should be > 0
      sheets.drop(withTable).flatMap(_.filter(_.startsWith("HEAD"))) should contain only "HEADBetasec"
    }
  }

  "\\code[lang] and \\codefile" - {
    "set the same text identically" in {
      val text = "/// doc\ngcd(a: int, b: int) -> int\ngcd(a, 0) = a\n\nmain()\n  println(\"Hello, world!\")"
      val file = java.nio.file.Files.createTempFile("probe", ".avin")
      java.nio.file.Files.write(file, text.getBytes("UTF-8"))
      def runs(t: Recording) = t.added.collect { case h: HBox =>
        h.boxes.collect { case c: CharBox => (c.text, c.font.typeface, c.font.style, c.color) }
      }.toSeq
      val prelude = "\\set codetheme {print}\n"
      val inline  = runs(run(s"\\code[avin]{\n$text\n}\n", prelude))
      val fromFile = runs(run(s"\\codefile{${file.toString}}\n", prelude))
      java.nio.file.Files.delete(file)
      inline.length shouldBe 6
      fromFile shouldBe inline
      // and main() alone, as the book's inline example writes it, is set as it is inside the file
      val alone = runs(run("\\code[avin]{\nmain()\n  println(\"Hello, world!\")\n}\n", prelude))
      alone shouldBe inline.takeRight(2)
    }
  }
