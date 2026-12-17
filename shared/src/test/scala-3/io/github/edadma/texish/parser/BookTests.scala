package io.github.edadma.texish.parser

import io.github.edadma.texish.HeadlessTypesetter
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The `book` package (packages/book.texish) drawn through the full parser. These check the behaviour that is
  * specific to the book class and most likely to break silently: sections numbered within their chapter (and reset
  * when a new chapter opens), chapters numbered only in the main matter, the running-head mark naming the current
  * chapter, and the folio style switching from lowercase-roman front matter to an arabic main matter that restarts
  * at one. A regression in the package — or in the engine pieces it leans on (the resettable pageno, \counterwithin,
  * the number formatters) — is caught here rather than only in a rendered PDF.
  */
class BookTests extends AnyFreeSpec with Matchers:

  /** Records every string drawn with its position, and which sheet it was drawn on: a sheet's strings are drawn
    * before it is ejected, so each eject closes one entry of `sheets` and opens the next.
    */
  private class RecordingTypesetter extends HeadlessTypesetter:
    val drawn  = new ArrayBuffer[(String, Double, Double)]
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    override def drawString(text: String, x: Double, y: Double): Unit =
      drawn += ((text, x, y))
      sheets.last += text
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]

    /** The strings of each sheet shipped, in order. */
    def sheetText: Seq[Seq[String]] = sheets.init.map(_.toSeq).toSeq

    /** The folios, with their x positions, in page order — everything drawn below the text block. */
    def folios: Seq[(String, Double)] =
      drawn.filter(_._3 > getNumber("voffset") + getNumber("vsize")).map(f => (f._1, f._2)).toSeq

  private def run(body: String): RecordingTypesetter =
    val t       = new RecordingTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(s"\\use{book}\n$body"))
    t.end()
    t

  private def render(body: String): Seq[String] = run(body).drawn.map(_._1).toSeq

  "sections are numbered within their chapter" in {
    val drawn = render("\\mainmatter\n\\chapter{Intro}\n\\section{Background}\n\\subsection{Detail}\nbody")
    drawn should contain("Chapter") // the chapter heading's label word
    drawn should contain("1.1")     // section: chapter.section
    drawn should contain("1.1.1")   // subsection: chapter.section.subsection
  }

  "a new chapter resets the section counter and renumbers from its own number" in {
    val drawn = render(
      "\\mainmatter\n\\chapter{One}\n\\section{A}\n\\chapter{Two}\n\\section{B}\nbody",
    )
    drawn should contain("2.1") // first section of the second chapter, not 1.2
  }

  "front-matter chapters carry no number; main-matter chapters do" in {
    val front = render("\\frontmatter\n\\chapter{Preface}\nbody")
    front should contain("Preface")
    front should not contain "Chapter"

    val main = render("\\mainmatter\n\\chapter{Preface}\nbody")
    main should contain("Chapter")
  }

  "the running head names the current chapter" in {
    val drawn = render(
      "\\mainmatter\n\\chapter{First}\nbody\n\n\\vfill\\eject more",
    )
    // the chapter title is drawn once as the heading and again as the running head on the next page
    drawn.count(_ == "First") should be >= 2
  }

  "front matter uses roman folios; the main matter restarts arabic at one" in {
    // a frontmatter page (roman i) then a mainmatter page (arabic 1, restarted), each forced to ship
    val drawn = render(
      "\\frontmatter\nfront\n\n\\mainmatter\nmain\n\n\\vfill\\eject",
    )
    drawn should contain("i") // first front-matter folio
    drawn should contain("1") // main matter restarts at arabic one
  }

  "the title page carries no folio but still counts as a page" in {
    val drawn = render(
      "\\geometry twoside:off\n\\title{The Title}\n\\frontmatter\n\\maketitle\n\\chapter{Preface}\nbody\n\n\\vfill\\eject",
    )
    drawn should contain("Title") // the title page itself is set
    drawn should not contain "i" // the title page's own folio is not set
    drawn should contain("ii")   // the page after it is the second front-matter page
  }

  "two-sided, a chapter after the title page opens on the next recto, past a blank verso" in {
    val t = run("\\title{The Title}\n\\frontmatter\n\\maketitle\n\\chapter{Preface}\nbody")

    t.sheetText.map(_.contains("Title")) shouldBe Seq(true, false, false) // title, its blank verso, the preface
    t.sheetText(1) shouldBe empty
    t.folios.map(_._1) shouldBe Seq("iii")
  }

  /** A main matter whose first page ends with no division, and a chapter after it. */
  private val chapterAfterOnePage = "\\mainmatter\nfirst\n\n\\chapter{Two}\nbody"

  "a book is two-sided by default: a chapter after one page opens on folio 3, behind a blank leaf" in {
    val t = run(chapterAfterOnePage)

    t.getNumber("twoside") shouldBe 1.0
    t.sheetText.length shouldBe 3
    t.sheetText(1) shouldBe empty                  // the inserted leaf carries neither head nor folio
    t.folios.map(_._1) shouldBe Seq("1", "3")
  }

  "\\geometry twoside:off makes the book one-sided where the default is two-sided" in {
    run(chapterAfterOnePage).folios.map(_._1) shouldBe Seq("1", "3")

    val one = run(s"\\geometry twoside:off\n$chapterAfterOnePage")
    one.getNumber("twoside") shouldBe 0.0
    one.sheetText.length shouldBe 2                // no leaf is wasted one-sided
    one.folios.map(_._1) shouldBe Seq("1", "2")
  }

  "a document's own \\geometry that does not mention twoside keeps the book two-sided" in {
    val t = run(s"\\geometry paper:a5 margin:20mm\n$chapterAfterOnePage")

    t.getNumber("twoside") shouldBe 1.0
    t.folios.map(_._1) shouldBe Seq("1", "3")
  }

  "by default the folio alternates to the outer corner of each page" in {
    val t = run("\\mainmatter\none\n\n\\vfill\\eject\ntwo\n\n\\vfill\\eject\nthree")
    val Seq((r1, x1), (v2, x2), (r3, x3)) = t.folios

    (r1, v2, r3) shouldBe ("1", "2", "3")
    x2 should be < x1 // the verso's folio sits at the left, the rectos' at the right
    x2 should be < x3
    x1 shouldBe x3
  }

  "\\halftitle sets the title alone on a recto with no folio, and leaves its verso blank" in {
    val t = run("\\title{Lone}\n\\author{Someone}\n\\date{Today}\n\\halftitle\nafter")

    t.sheetText.length shouldBe 3
    t.sheetText(0) shouldBe Seq("Lone")            // no author, no date, no head, no folio
    t.sheetText(1) shouldBe empty                  // its verso
    t.sheetText(2) should contain("after")
    t.folios.map(_._1) shouldBe Seq("3")
  }

  "\\copyrightpage sets its text at the foot of the title's verso, with no folio" in {
    val t = run(
      "\\title{Name}\n\\maketitle\n\\copyrightpage{Copyright 2026 Someone.\n\nAll rights reserved.}\n\\chapter{One}\nbody",
    )

    t.sheetText.length shouldBe 3                  // title, copyright page, chapter: no blank leaf between
    t.sheetText(0) should contain("Name")
    t.sheetText(1) should contain allOf ("Copyright", "reserved.")
    t.sheetText(2) should contain("One")
    t.folios.map(_._1) shouldBe Seq("3")       // only the chapter's page carries a folio

    // pushed down to the foot: below the middle of the text block
    val y = t.drawn.find(_._1 == "Copyright").get._3
    y should be > t.getNumber("voffset") + t.getNumber("vsize") / 2
  }

  "\\dedication" - {
    val opening =
      "\\title{Name}\n\\maketitle\n\\copyrightpage{Copyright 2026 Someone.}\n" +
        "\\dedication{To Wanda\n\nand to everyone who ever waited for a long build}\n\\chapter{One}\nbody"

    "is a recto of its own after the copyright page, with no head or folio, and a blank verso after it" in {
      val t = run(opening)
      t.sheetText.length shouldBe 5 // title, copyright, dedication, its blank verso, the chapter
      t.sheetText(1) should contain("Copyright")
      t.sheetText(2) should contain allOf ("Wanda", "build")
      t.sheetText(2) should not contain "Copyright"
      t.sheetText(3) shouldBe empty
      t.sheetText(4) should contain("One")
      t.folios.map(_._1) shouldBe Seq("5") // counted, but only the chapter's page shows its folio
    }

    "leaves its verso blank whatever follows, not only a division that opens a recto itself" in {
      val t = run("\\title{Name}\n\\maketitle\n\\copyrightpage{Copyright.}\n\\dedication{To Wanda}\nafter")
      t.sheetText.length shouldBe 5
      t.sheetText(2) shouldBe Seq("To", "Wanda")
      t.sheetText(3) shouldBe empty
      t.sheetText(4) should contain("after")
    }

    "one-sided, the page after it follows at once" in {
      val t = run(s"\\geometry twoside:off\n$opening")
      t.sheetText.length shouldBe 4
      t.sheetText(3) should contain("One")
      t.folios.map(_._1) shouldBe Seq("4")
    }

    "sets its lines centred, a third of the way down the page" in {
      val t     = run(opening)
      val left  = t.getNumber("hoffset")
      val hsize = t.getNumber("hsize")
      val short = t.drawn.find(_._1 == "To").get
      val long  = t.drawn.find(_._1 == "and").get
      short._2 should be > long._2              // the shorter line starts further in: both are centred
      long._2 should be > left + 1.0            // even the long line is not flush left
      short._2 should be > left + hsize * 0.25
      val top = t.getNumber("voffset")
      short._3 should (be > top + t.getNumber("vsize") * 0.25 and be < top + t.getNumber("vsize") * 0.45)
    }
  }

  "\\copyrightpage's text may start on the line after the brace and still set flush left" in {
    val t = run(
      "\\title{Name}\n\\maketitle\n\\copyrightpage{\nCopyright 2026 Someone.\n\nAll rights reserved.\n}\n\\chapter{One}\nbody",
    )
    val first  = t.drawn.find(_._1 == "Copyright").get._2
    val second = t.drawn.find(_._1 == "All").get._2
    first shouldBe second // the line break after `{` is not an interword space before the first word
  }

  "the opening pages never put two blank pages in a row" in {
    def blankRuns(t: RecordingTypesetter) = t.sheetText.sliding(2).count(_.forall(_.isEmpty))

    val full = run(
      "\\title{Name}\n\\frontmatter\n\\halftitle\n\\maketitle\n\\copyrightpage{Copyright 2026}\n\\contents\n" +
        "\\mainmatter\n\\chapter{One}\nbody",
    )
    // half-title, its blank verso, the title, the copyright page on the title's verso, the contents on the next recto
    full.sheetText(0) shouldBe Seq("Name")
    full.sheetText(1) shouldBe empty
    full.sheetText(2) should contain("Name")
    full.sheetText(3) should contain("Copyright")
    full.sheetText(4) should contain("Contents")
    blankRuns(full) shouldBe 0

    // without a copyright page the title's verso is the one blank leaf before the contents
    val bare = run("\\title{Name}\n\\frontmatter\n\\halftitle\n\\maketitle\n\\contents\n\\mainmatter\n\\chapter{One}\nbody")
    bare.sheetText(3) shouldBe empty
    bare.sheetText(4) should contain("Contents")
    blankRuns(bare) shouldBe 0
  }

  "a subtitle is set under the title on the title page, and on the half-title only when asked" in {
    val t = run("\\title{Name}\n\\subtitle{Sub}\n\\frontmatter\n\\halftitle\n\\maketitle\n\\chapter{One}\nbody")
    t.sheetText(0) shouldBe Seq("Name")       // the half-title leaves it to the title page by default
    t.sheetText(2) shouldBe Seq("Name", "Sub") // the title page: title, then subtitle

    val withSub = run("\\title{Name}\n\\subtitle{Sub}\n\\set halftitlesubtitle {1}\n\\frontmatter\n\\halftitle\n\\maketitle")
    withSub.sheetText(0) shouldBe Seq("Name", "Sub")
  }

  "\\thetitle, \\thesubtitle and \\theauthor give back what was recorded" in {
    render("\\title{Name}\n\\subtitle{Sub}\n\\author{Who}\n\\mainmatter\n\\thetitle\\ \\thesubtitle\\ \\theauthor") should
      contain allOf ("Name", "Sub", "Who")
  }

  "\\shipout ships a page of its own at the page's corner without advancing the folio" in {
    val t = run("\\geometry twoside:off\n\\mainmatter\n\\shipout{S}\nbody\n\n\\vfill\\eject")
    t.sheetText(0) shouldBe Seq("S")
    t.drawn.find(_._1 == "S").get._2 shouldBe 0.0 +- 0.01 // no margin
    t.folios.map(_._1) shouldBe Seq("1")                  // the next page is still page 1
  }

  "\\frontcover fills the trim, has no folio and leaves the half-title on page i" in {
    val t = run(
      "\\title{Name}\n\\geometry paper:5x7\n" +
        "\\frontcover[navy]{\\at anchor:southwest {0 0}{Cover \\thetitle}}\n" +
        "\\frontmatter\n\\halftitle\n\\maketitle\n\\chapter{Preface}\nbody",
    )
    t.sheetText(0) shouldBe Seq("Cover", "Name")
    t.sheetText(1) shouldBe Seq("Name") // the half-title follows at once, on the next leaf
    t.folios.map(_._1) shouldBe Seq("v") // half-title i, blank ii, title iii, blank iv, preface v
  }

  "a cover's bleed insets the trim, and coverwidth is the trim's width" in {
    val t = run(
      "\\geometry paper:5x7\n" +
        "\\frontcover[#14213d][0.5in]{\\at {0 0}{\\the\\coverbleed\\ \\the\\coverwidth\\ \\the\\coverheight}}\n" +
        "\\mainmatter\nbody",
    )
    // the bleed in points, and the trim: the 5x7in paper less a 0.5in bleed on every side
    t.sheetText(0) shouldBe Seq("36", "288", "432")

    val none = run("\\geometry paper:5x7\n\\frontcover{\\at {0 0}{\\the\\coverbleed\\ \\the\\coverwidth}}\n\\mainmatter\nbody")
    none.sheetText(0) shouldBe Seq("0", "360") // with no bleed the trim is the paper
  }

  "\\backcover ships the cover's counterpart after the last page" in {
    val t = run("\\geometry twoside:off\n\\mainmatter\nbody\n\n\\backcover{\\at {50 50}{Back}}")
    t.sheetText.last shouldBe Seq("Back")
    t.sheetText.init.flatten should contain("body")
  }

  "an epigraph is set on a narrower measure to the right, its source flush right after a dash" in {
    val t = run("\\geometry twoside:off\n\\mainmatter\n\\chapter{One}\n\\epigraph{Quoted}{Source}\nbody")
    val left  = t.getNumber("hoffset")
    val hsize = t.getNumber("hsize")
    t.drawn.find(_._1 == "Quoted").get._2 should be >= left + hsize * 0.45 - 0.01 // the measure is 0.55 wide, at the right
    t.drawn.exists(_._1.contains("\u2014")) shouldBe true
    t.drawn.find(_._1 == "Source").get._2 should be > left + hsize * 0.8 // flush right
    t.drawn.find(_._1 == "body").get._2 should be < left + hsize * 0.2  // the text after it is back on the full measure
  }

  "an epigraph's source too long for one line stays on the epigraph's measure" in {
    val t = run(
      "\\geometry twoside:off\n\\mainmatter\n\\chapter{One}\n\\epigraph{Quoted}{Harold Abelson and Gerald Jay " +
        "Sussman, Structure and Interpretation of Computer Programs, 1985}\nbody",
    )
    val left  = t.getNumber("hoffset")
    val hsize = t.getNumber("hsize")
    for w <- Seq("Harold", "Programs") do // the first word of the source and one on its second line
      t.drawn.find(_._1.contains(w)).get._2 should be >= left + hsize * 0.45 - 0.01
  }

  "the paragraph after an epigraph opens flush, as after a heading, and the next one is indented" - {
    def check(src: String, heading: String = "\\mainmatter\n\\chapter{One}") =
      val t    = run(s"\\geometry twoside:off\n$heading\n$src")
      val left = t.getNumber("hoffset")
      t.drawn.find(_._1 == "Firstpara").get._2 shouldBe left +- 0.01
      t.drawn.find(_._1 == "Secondpara").get._2 should be > left + 1.0
      t.drawn.find(_._1 == "Quoted").get._2 should be > left + 1.0 // the epigraph itself is still on its measure

    "with a blank line between them" in check("\\epigraph{Quoted}{Source}\n\nFirstpara\n\nSecondpara")
    "with none" in check("\\epigraph{Quoted}{Source}\nFirstpara\n\nSecondpara")
    "under a starred \\chapter*" in
      check("\\epigraph{Quoted}{Source}\n\nFirstpara\n\nSecondpara", "\\mainmatter\n\\chapter*{Introduction}")
    "under an unnumbered chapter of the front matter" in
      check("\\epigraph{Quoted}{Source}\n\nFirstpara\n\nSecondpara", "\\frontmatter\n\\chapter{Introduction}")
    "and without the epigraph, as before (control)" in {
      val t    = run("\\geometry twoside:off\n\\mainmatter\n\\chapter{One}\n\nFirstpara\n\nSecondpara")
      val left = t.getNumber("hoffset")
      t.drawn.find(_._1 == "Firstpara").get._2 shouldBe left +- 0.01
      t.drawn.find(_._1 == "Secondpara").get._2 should be > left + 1.0
    }
  }

  "an unnumbered \\chapter of the front and back matter is in the contents; a \\chapter* is not" in {
    val t = settledRun(
      "\\geometry twoside:off\n\\frontmatter\n\\contents\n\\chapter{Preface}\nbody\n\n\\chapter*{Hidden}\nbody\n\n" +
        "\\mainmatter\n\\chapter{One}\nbody\n\n\\backmatter\n\\chapter{Solutions}\nbody",
    )
    val toc = t.sheetText(0)
    pageAfter(toc, "Preface") shouldBe "ii"
    pageAfter(toc, "Solutions") shouldBe "2"
    toc.exists(_.contains("Hidden")) shouldBe false
    toc should not contain "Chapter" // no number or label word for the unnumbered ones
  }

  "a book's glossary and index headings file contents lines" in {
    val t = settledRun(
      "\\use{glossary}\n\\geometry twoside:off\n\\glossaryentry {term}{A word.}\n\\frontmatter\n\\contents\n" +
        "\\mainmatter\n\\chapter{One}\nA \\gls{term}.\\index{term}\n\n\\backmatter\n\\printglossary\n\\printindex",
    )
    val toc = t.sheetText(0)
    pageAfter(toc, "Glossary") shouldBe "2"
    pageAfter(toc, "Index") shouldBe "3"
  }

  /** `run`, repeated until the references settle (contents, index and forward page references need a second pass),
    * returning the last pass's typesetter.
    */
  private def settledRun(body: String): RecordingTypesetter =
    io.github.edadma.texish.Passes
      .untilStable() { () => new RecordingTypesetter } { t =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(s"\\use{book}\n$body"))
        t.end()
      }
      .asInstanceOf[RecordingTypesetter]

  /** The first page number drawn after the last string starting with `entry` — past leaders and punctuation. */
  private def pageAfter(strings: Seq[String], entry: String): String =
    val words = strings.flatMap(_.split("[^A-Za-z0-9]+")).filter(_.nonEmpty)
    words.drop(words.lastIndexWhere(_.startsWith(entry)) + 1).head

  "a page reference in the front matter prints the roman folio its page shows" in {
    val t = settledRun(
      "\\geometry twoside:off\n\\frontmatter\n\\chapter*{Preface}\nfirst\n\n\\vfill\\eject\nsecond\\label{pre}\n\n" +
        "\\mainmatter\n\\chapter{One}\nmain\\label{one}\n\nsee \\pageref{pre} and \\pageref{one}",
    )
    t.folios.map(_._1) shouldBe Seq("i", "ii", "1")
    pageAfter(t.sheetText.last, "see") shouldBe "ii" // the preface's label reads ii, not arabic 2
    pageAfter(t.sheetText.last, "and") shouldBe "1"  // the main matter's, arabic
  }

  "an index entry in the front matter lists the roman page" in {
    val t = settledRun(
      "\\geometry twoside:off\n\\frontmatter\n\\chapter*{Preface}\nfirst\n\n\\vfill\\eject\nAlpha\\index{Alpha}\n\n" +
        "\\mainmatter\n\\chapter{One}\nBeta\\index{Beta}\n\n\\backmatter\n\\printindex",
    )
    val text = t.sheetText.last
    pageAfter(text, "Alpha") shouldBe "ii" // the front-matter page, roman, not arabic 2
    pageAfter(text, "Beta") shouldBe "1"
  }

  "contents entries for front-matter divisions carry roman folios" in {
    val t = settledRun(
      "\\geometry twoside:off\n\\frontmatter\n\\contents\n\\chapter*{Preface}\\tocentry{0}{}{Preface}\nbody\n\n" +
        "\\mainmatter\n\\chapter{One}\nbody",
    )
    val toc = t.sheetText(0)
    pageAfter(toc, "Preface") shouldBe "ii"
    toc should contain("1")
  }

  "the title page's empty foot does not outlast it" in {
    val drawn = render("\\title{The Title}\n\\frontmatter\n\\maketitle\nbody\n\n\\vfill\\eject\nmore\n\n\\vfill\\eject")
    drawn should contain("ii")
    drawn should contain("iii")
  }

  "a float in an unnumbered chapter numbers plainly, not as chapter 0; a numbered chapter prefixes its number" in {
    val t = run(
      "\\mainmatter\n\\chapter*{Introduction}\n\\table[h]{x\\caption{Intro}\\label{tbl:i}}\nSee \\ref{tbl:i}.\n\n" +
        "\\chapter{One}\n\\table[h]{y\\caption{First}\\label{tbl:a}}\nSee \\ref{tbl:a}.\n\n" +
        "\\chapter*{Afterword}\n\\figure[h]{z\\caption{Late}}\nend",
    )
    val drawn = t.drawn.map(_._1).toSeq
    drawn should not contain "0.1:"
    drawn.count(_ == "1:") shouldBe 2 // Table 1 in the Introduction, Figure 1 in the Afterword
    drawn should contain("1.1:")
    // A \ref is a link box, so its number and the full stop after it are drawn separately.
    val text = drawn.mkString(" ")
    text should include("See 1.1 .") // the \ref to the chapter's table
    text should include("See 1 .")   // and to the Introduction's
  }

  "a caption written straight after a picture sets beneath it, centred on the measure when it fits" in {
    val t       = run("\\mainmatter\n\\chapter{One}\n\\figure[h]{\\vrule width:60pt height:20pt \\caption{A picture.}}\nend")
    val chapter = t.drawn.find(_._1 == "Chapter").get
    val figure  = t.drawn.find(_._1 == "Figure").get
    val picture = t.drawn.find(_._1 == "picture.").get
    // centred as LaTeX's \@makecaption centres a one-line caption: as far in on the left as the line's end is from
    // the right margin, give or take the width of the last word — and not beside the rule, which is 60pt wide
    (figure._2 - chapter._2) should be > 100.0
    (picture._2 - chapter._2) should be < t.getNumber("hsize") - 100.0
  }

  "a float kept here is held off the text above and below by intextsep" in {
    val t      = run("\\mainmatter\n\\chapter{One}\nbefore\n\n\\table[h]{\\noindent inside}\n\n\\noindent after")
    def y(s: String) = t.drawn.find(_._1 == s).get._3
    val bls    = t.getGlue("baselineskip").naturalSize
    val sep    = t.getGlue("intextsep").naturalSize
    (y("inside") - y("before")) should be >= (bls + sep - 1e-6)
    (y("after") - y("inside")) should be >= (bls + sep - 1e-6)
  }

  "\\addvspace adds space between blocks but nothing inside a line" in {
    val t = run("\\mainmatter\n\\chapter{One}\n\\noindent a\n\n\\addvspace{30}\\noindent b\\hbox{c\\addvspace{30}\\hskip 2pt d}")
    def at(s: String) = t.drawn.find(_._1 == s).get
    (at("b")._3 - at("a")._3) should be >= 30.0
    (at("d")._2 - at("c")._2) should be < 30.0
  }
