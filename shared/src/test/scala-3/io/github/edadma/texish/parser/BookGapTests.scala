package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Gaps found writing a textbook in texish, fixed in 0.34.9: `//` inside a one-line argument, the escaped specials in
  * math, short `\mono` spans and short titles that must not break, a balanced epigraph, no indent after a display
  * that continues the sentence, floats that no longer leave the foot of a page blank, the listing faces, the code
  * languages of C headers, a picture shape with no stroke named, and package warnings that name their line.
  */
class BookGapTests extends AnyFreeSpec with Matchers:

  /** Records every string drawn with its position, sheet by sheet, and every warning. */
  private class Recording extends HeadlessTypesetter:
    val drawn    = ArrayBuffer[(String, Double, Double)]()
    val sheets   = ArrayBuffer(new ArrayBuffer[String])
    val warnings = ArrayBuffer[String]()
    val pictures = ArrayBuffer[PictureBox]()
    warningSink = msg => warnings += msg
    override def drawString(text: String, x: Double, y: Double): Unit =
      drawn += ((text, x, y))
      sheets.last += text
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]
    override infix def add(box: Box): Typesetter =
      box match
        case pb: PictureBox => pictures += pb
        case _              =>
      super.add(box)

    def sheetText: Seq[Seq[String]] = sheets.init.map(_.toSeq).toSeq
    def at(s: String): (String, Double, Double) = drawn.find(_._1 == s).getOrElse(fail(s"'$s' was not drawn"))

  private def fixture(): (Recording, Processor) =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  private def run(src: String): Recording =
    val (t, proc) = fixture()
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process(src)
      t.end()
    }
    t

  /** The horizontal list of the paragraph the body opens, before it is broken. */
  private def hlist(body: String): Seq[Box] =
    val (t, proc) = fixture()
    proc.process("\\noindent " + body)
    t.mode match
      case p: ParagraphMode => p.list.filterNot(_.isInstanceOf[HSpaceBox]).toSeq
      case m                => fail(s"not in a paragraph: $m")

  private def glues(body: String): Seq[Glue] = hlist(body).collect { case g: Glue => g }

  private def glyphs(b: Box): Int = b match
    case _: GlyphBox    => 1
    case h: HBox        => h.boxes.map(glyphs).sum
    case v: VerticalBox => v.boxes.map(glyphs).sum
    case _              => 0

  private def mathGlyphs(formula: String): Int = hlist(formula).map(glyphs).sum

  private def tokenTexts(src: String): Seq[String] =
    val tk  = Tokenizer(src)
    val out = ArrayBuffer[String]()
    while !tk.atEnd do
      tk.next() match
        case Token.Text(s, _) => out += s
        case _                =>
    out.toSeq

  "a // inside a group that opens and closes on its line is text, not a comment" - {
    "\\mono{a // b}" in {
      val ts = tokenTexts("\\mono{a // b} after")
      ts should contain("//")
      ts should contain("b")
      ts should contain("after")
    }
    "\\mono{//}" in {
      tokenTexts("\\mono{//} after") should (contain("//") and contain("after"))
    }
    "nested groups on one line" in {
      tokenTexts("\\x{\\y{p // q}} after") should (contain("//") and contain("q") and contain("after"))
    }
    "a // outside any group is still a comment" in {
      tokenTexts("x // gone\ny") should (not contain "gone" and contain("y"))
    }
    "a // in a group still open at the end of the line is still a comment" in {
      tokenTexts("\\centerline{// gone\ny}") should (not contain "gone" and contain("y"))
      tokenTexts("{a // gone\n}") should not contain "gone"
    }
    "a // after a group closed on the line is a comment" in {
      tokenTexts("\\def x {1} // gone\ny") should (not contain "gone" and contain("y"))
    }
    "the document after \\mono{//} is set, and the paragraph does not run on" in {
      val t = run("\\mono{a // b} after\n\nnext\n\n")
      t.drawn.map(_._1) should (contain("//") and contain("after") and contain("next"))
    }
  }

  "the escaped specials print in math, as in TeX" - {
    val base = mathGlyphs("$a d$")
    for e <- Seq("\\%", "\\&", "\\#", "\\$", "\\_", "\\{", "\\}") do
      s"$e" in {
        mathGlyphs(s"$$a $e d$$") shouldBe base + 1
      }
    "\\mathbin{\\%}" in {
      mathGlyphs("$a \\mathbin{\\%} d$") shouldBe base + 1
    }
    "a symbol typed directly is set, not dropped" in {
      mathGlyphs("$a × d$") shouldBe base + 1
    }
  }

  "\\_ and the TeX text accents" - {
    "\\_ is an underscore" in {
      run("snake\\_case\n\n").drawn.map(_._1).mkString should include("snake_case")
    }
    "\\^{o} is ô and \\^{} is a caret" in {
      val s = run("r\\^{o}le and \\^{} end\n\n").drawn.map(_._1).mkString(" ")
      s should include("rôle")
      s should include("^")
    }
    "\\'{e}, \\`{a} and \\\"{u}" in {
      run("caf\\'{e} \\`{a} \\\"{u}ber\n\n").drawn.map(_._1).mkString(" ") should (include("café") and include("à") and include("über"))
    }
    "\\^ in math is an error naming the math accents" in {
      val (_, proc) = fixture()
      val ex        = the[TexishException] thrownBy proc.process("$\\^{x}$")
      ex.getMessage should include("\\hat")
    }
  }

  "a short \\mono span does not break inside" - {
    "its spaces are ties" in {
      val gs = glues("\\mono{7 > 6} and more")
      gs.take(2).map(_.nobreak) shouldBe Seq(true, true)
      gs.drop(2).map(_.nobreak).forall(!_) shouldBe true // the spaces around it are ordinary
    }
    "up to 20 characters by default" in {
      glues("\\mono{style & bold != 0}").map(_.nobreak).forall(identity) shouldBe true
    }
    "a longer span may still break at a space" in {
      glues("\\mono{a b c d e f g h i j k l}").exists(!_.nobreak) shouldBe true
    }
    "monobreaklimit sets the limit, and 0 turns it off" in {
      glues("\\set monobreaklimit {0}\\mono{7 > 6}").exists(!_.nobreak) shouldBe true
      glues("\\set monobreaklimit {40}\\mono{a b c d e f g h i j k l}").forall(_.nobreak) shouldBe true
    }
    "shape spans break as before unless shapebreaklimit is set" in {
      glues("\\italic{The Humble Programmer}").exists(!_.nobreak) shouldBe true
      glues("\\set shapebreaklimit {32}\\italic{The Humble Programmer}").forall(_.nobreak) shouldBe true
    }
  }

  "an epigraph" - {
    val book =
      "\\use{book}\n\\geometry paper:7.5x9.25 inner:0.875in outer:0.625in top:0.75in bottom:0.75in twoside:off\n" +
        "\\mainmatter\n\\chapter{Functions}\n"
    val quote =
      "\\epigraph{The purpose of abstracting is not to be vague, but to create a new semantic level in which\n" +
        "one can be absolutely precise.}{Edsger W. Dijkstra, \\italic{The Humble Programmer} (1972)}\nbody\n\n"

    "has a balanced rag: its lines are of about one length, the last no longer than the rest" in {
      val t      = run(book + quote)
      val start  = t.drawn.indexWhere(_._1 == "The")
      val end    = t.drawn.indexWhere(_._1 == "precise.")
      val quoted = t.drawn.slice(start, end + 1)
      val lines  = quoted.groupBy(_._3).toSeq.sortBy(_._1).map(_._2.map(_._1).mkString(" ").length)
      withClue(lines.toString) {
        lines.length should be >= 2
        (lines.max - lines.min) should be <= 12 // before 0.34.9: 39, 26 and 54 characters
      }
    }

    "keeps a short title in its source on one line" in {
      val t = run(book + quote)
      t.at("Humble")._3 shouldBe t.at("Programmer")._3
      t.drawn.filter(_._1 == "The").map(_._3) should contain(t.at("Humble")._3)
    }
  }

  "a display that continues the sentence" - {
    def check(src: String) =
      val t    = run(src)
      val left = t.getNumber("hoffset")
      (t.at("which")._2, t.at("New")._2, left)

    "sets the text straight after it flush, and indents the paragraph after a blank line" in {
      val (which, nw, left) = check("Some text before\n$$ a = b + c $$\nwhich continues.\n\nNew paragraph.\n\n")
      which shouldBe left +- 0.01
      nw should be > left + 1.0
    }
    "a display over two source lines, as the book's Zeller formula is" in {
      val (which, nw, left) =
        check("the weekday is\n$$ h = \\left(q + K\n+ J\\right) \\bmod 7, $$\nwhich is 0 for Saturday.\n\nNew paragraph.\n\n")
      which shouldBe left +- 0.01
      nw should be > left + 1.0
    }
    "a blank line straight after the display starts an indented paragraph" in {
      val (which, _, left) = check("Some text before\n$$ a = b + c $$\n\nwhich starts anew.\n\nNew paragraph.\n\n")
      which should be > left + 1.0
    }
  }

  "a float too tall for the rest of its page" - {
    "waits for the next page, and the text after it fills this one" in {
      val (t, proc) = fixture()
      t.set("raggedbottom", 1.0)
      t.set("vsize", 120.0)
      t.set("hsize", 200.0)
      Console.withOut(new java.io.ByteArrayOutputStream) {
        proc.process(
          "l1\n\nl2\n\n\\topinsert{BIG\n\n\\vskip 80pt} a1\n\na2\n\n\\vfill\\eject\nNEXT\n\n",
        )
        t.end()
      }
      val pages = t.sheetText
      withClue(pages.toString) {
        pages.head should (contain("l1") and contain("a1") and contain("a2"))
        pages.head should not contain "BIG"
        val big = pages.indexWhere(_.contains("BIG"))
        big should be > 0
        pages(big).head shouldBe "BIG"
        // a forced break ships the waiting float first, on a page of its own: it never crosses into what follows
        pages(big) should not contain "NEXT"
        pages.indexWhere(_.contains("NEXT")) should be > big
      }
    }

    "keeps the order of the floats behind it" in {
      val (t, proc) = fixture()
      t.set("raggedbottom", 1.0)
      t.set("vsize", 120.0)
      t.set("hsize", 200.0)
      Console.withOut(new java.io.ByteArrayOutputStream) {
        proc.process("l1\n\nl2\n\n\\topinsert{BIG\n\n\\vskip 80pt} a1 \\topinsert{SMALL} a2\n\n")
        t.end()
      }
      val pages = t.sheetText
      withClue(pages.toString) {
        pages.indexWhere(_.contains("BIG")) should be <= pages.indexWhere(_.contains("SMALL"))
        val both = pages.flatten
        both.indexOf("BIG") should be < both.indexOf("SMALL")
        both.count(_ == "BIG") shouldBe 1
        both.count(_ == "SMALL") shouldBe 1
      }
    }

    "is still placed when the document ends" in {
      val (t, proc) = fixture()
      t.set("raggedbottom", 1.0)
      t.set("vsize", 120.0)
      t.set("hsize", 200.0)
      Console.withOut(new java.io.ByteArrayOutputStream) {
        proc.process("l1\n\nl2\n\nl3\n\nl4\n\n\\topinsert{BIG\n\n\\vskip 80pt} end\n\n")
        t.end()
      }
      t.sheetText.flatten.count(_ == "BIG") shouldBe 1
      t.sheetText.flatten should contain("end")
    }
  }

  "the listing faces" - {
    "verbatimfont sets verbatim and \\verbatimfile in the named face" in {
      val (t, proc) = fixture()
      proc.process("\\set verbatimfont {jetbrains}\n\\begin{verbatim}\nx = 1\n\\end{verbatim}\n")
      t.paragraph()
      def faces(b: Box): Seq[String] = b match
        case c: CharBox     => Seq(c.font.typeface.toString)
        case h: HBox        => h.boxes.toSeq.flatMap(faces)
        case v: VerticalBox => v.boxes.toSeq.flatMap(faces)
        case _              => Nil
      val all = t.mode.asInstanceOf[Builder].list.toSeq.flatMap(faces)
      all should not be empty
      all.forall(_.contains("jetbrains")) shouldBe true
    }
    "a typeface that is not loaded is an error" in {
      val (_, proc) = fixture()
      val ex        = the[TexishException] thrownBy proc.process("\\set codefont {nosuchface}\\code{x}")
      ex.getMessage should include("codefont")
    }
  }

  "\\codefile takes a C header as C" in {
    CodeFile.languageFor("lib/stdio.h") shouldBe "c"
    CodeFile.languageFor("Main.java") shouldBe "java"
    CodeFile.languageFor("hello.c") shouldBe "c"
  }

  "a picture shape with no stroke and no fill named is stroked in the pen colour, as TikZ's \\draw is" in {
    def paints(src: String) =
      val t = run(src)
      t.pictures.head.displayList.collect { case p: PictureOp.Paint => p }
    paints("\\picture width:20pt height:20pt { \\rect{0 0 10 10} }") should matchPattern {
      case Seq(PictureOp.Paint(None, Some(_))) =>
    }
    paints("\\picture width:20pt height:20pt { \\nostroke \\rect{0 0 10 10} }") shouldBe Seq(PictureOp.Paint(None, None))
    paints("\\picture width:20pt height:20pt { \\fill{red} \\rect{0 0 10 10} }") shouldBe Seq(PictureOp.Paint(Some(Color("red")), None))
  }

  "\\warning names the line of the document it was given at" in {
    val t = run("one\n\ntwo\n\\warning{look out}\n\n")
    t.warnings should contain("look out at line 4")
  }
