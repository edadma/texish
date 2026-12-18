package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, CharBox, DocumentMode, HBox, HeadlessTypesetter, PictureBox, VBox, VerticalBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The `box` package (packages/box.texish) and the two engine primitives it stands on: `\beginvbox`/`\endvbox`, the
  * environment form of `\setbox name \vbox{…}`, and `\pageroom`, the height left on the current page. A box is set
  * into a register at the inner measure and cut with `\vsplit` to fill the rest of the page, each piece drawn as one
  * line of the page — an hbox whose first item is a zero-width hbox holding the frame's picture. These check that a
  * short box never breaks (it moves whole to the next page instead), that a long one breaks into pieces that each
  * fit their page, and that a numbered kind numbers within the chapter, labels and lists itself.
  */
class BoxPackageTests extends AnyFreeSpec with Matchers:

  private class CapturingDocument(t: HeadlessTypesetter) extends DocumentMode(t):
    val shipped = new ArrayBuffer[VBox]
    override infix def add(box: Box): Unit =
      shipped += box.asInstanceOf[VBox]
      page += 1

  private def fixture(): (HeadlessTypesetter, CapturingDocument, Processor) =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val doc = new CapturingDocument(t)
    t.document = doc
    (t, doc, proc)

  private def run(src: String): (HeadlessTypesetter, CapturingDocument) =
    val (t, doc, proc) = fixture()
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process(src)
      t.end()
    }
    (t, doc)

  // A piece of a box: an hbox led by the zero-width hbox that carries the frame's picture.
  private def isPiece(h: HBox): Boolean = h.boxes.headOption match
    case Some(lead: HBox) => lead.boxes.exists(_.isInstanceOf[PictureBox])
    case _                => false

  private def pieces(box: Box): List[HBox] = box match
    case h: HBox if isPiece(h) => List(h)
    case h: HBox               => h.boxes.toList.flatMap(pieces)
    case v: VerticalBox        => v.boxes.toList.flatMap(pieces)
    case _                     => Nil

  private def texts(box: Box): List[String] = box match
    case v: VerticalBox => v.boxes.toList.flatMap(texts)
    case h: HBox        => h.boxes.toList.flatMap(texts)
    case c: CharBox     => List(c.text)
    case _              => Nil

  private val words = "The quick brown fox jumps over the lazy dog. " * 6

  private def paras(n: Int): String = (1 to n).map(i => s"Paragraph $i. $words").mkString("\n\n")

  "\\beginvbox and \\endvbox save the material between them as a vbox at the current measure" in {
    val (t, _, proc) = fixture()
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process("{\\hsize 100pt \\beginvbox b " + words + "\\endvbox \\global\\set w {\\wd b}\\global\\set h {\\ht b}}")
    }
    proc.handler.get("w") shouldBe Value.Dimen(100)
    proc.handler.get("h") match
      case Value.Dimen(h) => h should be > 40.0 // several lines at a 100pt measure
      case v              => fail(s"not a dimension: $v")
  }

  "\\pageroom is the whole text height on an empty page, less once something is on it, and unbounded in a box" in {
    val (t, _, proc) = fixture()
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process(
        "\\vsize 300pt \\set empty {\\pageroom}\nSome text.\n\n\\set after {\\pageroom}\\setbox x \\vbox{\\global\\set inner {\\pageroom}}",
      )
    }
    proc.handler.get("empty") shouldBe Value.Dimen(300)
    proc.handler.get("after") match
      case Value.Dimen(d) => d should (be < 300.0 and be > 250.0)
      case v              => fail(s"not a dimension: $v")
    proc.handler.get("inner") shouldBe Value.Dimen(16383.99998)
  }

  "a short box is one piece, framed, with its body inside" in {
    val (_, doc) = run("\\use{document}\\use{box}\\begin{framed}[][A title]\nShort body.\n\\end{framed}\n\nAfter.\n\n")
    val ps       = doc.shipped.toList.flatMap(pieces)
    ps.length shouldBe 1
    texts(ps.head).mkString should (include("Atitle") or include("A title"))
    texts(ps.head).mkString should include("Short")
  }

  "a short box that does not fit below the text moves whole to the next page rather than breaking" in {
    // fill all but ~40pt of a 200pt page, then a box of some six lines: less than boxminpiece (36pt) of body would
    // fit, so it is not cut; it would fit on an empty page, so it moves there whole
    val (_, doc) = run(
      "\\use{document}\\use{box}\\vsize 200pt\n\n\\hbox{Text.}\\vskip 150pt\n\n\\begin{framed}\n" + words + words +
        "\n\\end{framed}\n\n",
    )
    val perPage = doc.shipped.toList.map(pieces(_).length)
    perPage.sum shouldBe 1
    perPage.head shouldBe 0 // not on the page the text is on
    perPage(1) shouldBe 1
  }

  "a long box breaks across pages, each piece fitting its page, open at the cut" in {
    val (_, doc) = run(
      "\\use{document}\\use{box}\\vsize 200pt\n\nBefore the box.\n\n\\begin{framed}[\\set boxbg {#eeeeee}][Long]\n" +
        paras(8) + "\n\\end{framed}\n\nAfter.\n\n",
    )
    val perPage = doc.shipped.toList.map(pieces)
    val all     = perPage.flatten
    all.length should be > 2
    // at most one piece per page, and each fits the text height
    perPage.foreach(_.length should be <= 1)
    all.foreach(_.height should be <= 200.0 + 1e-6)
    // the first piece shares page 1 with the text before it
    perPage.head.length shouldBe 1
    // the whole body arrives, in order: every paragraph's number appears once
    val text = all.flatMap(texts).mkString(" ")
    (1 to 8).foreach(i => text should include(s"Paragraph"))
    // the title is on the first piece only
    texts(all.head).mkString should include("Long")
    all.tail.foreach(p => texts(p).mkString should not include "Long")
  }

  "boxminlines and boxkeep" - {
    // A box of n one-line list items after a line of text on a 200pt page; how many items each piece holds.
    def itemsPerPiece(n: Int, settings: String): List[Int] =
      val items  = (1 to n).map(i => s"\\item Item$i.").mkString("\n")
      val (_, d) = run(
        "\\use{document}\\use{box}\\vsize 200pt\\set boxminpiece {0pt}\n\nBefore.\n\n" +
          s"\\begin{framed}[$settings]\nIntro.\n\\begin{enumerate}\n$items\n\\end{enumerate}\n\\end{framed}\n\nAfter.\n\n",
      )
      d.shipped.toList.flatMap(pieces).map(p => "Item\\d".r.findAllIn(texts(p).mkString).length)

    // the smallest box that breaks with its last item alone at the head of the next page — the course book's case
    lazy val stranding = (2 to 40).find(n => itemsPerPiece(n, "").lastOption.contains(1)).get

    "by default a break may strand one item" in {
      val ps = itemsPerPiece(stranding, "")
      ps.length shouldBe 2
      ps.last shouldBe 1
    }

    "boxminlines 2 leaves at least two lines of the body on each side of the break" in {
      val ps = itemsPerPiece(stranding, "\\set boxminlines {2}")
      ps.length shouldBe 2
      ps.sum shouldBe stranding
      ps.last should be >= 2
    }

    "boxkeep keeps a box that fits on a page whole, moving it to the next page" in {
      val ps = itemsPerPiece(stranding, "\\set boxkeep {1}")
      ps shouldBe List(stranding)
    }

    "a kind takes them in its settings, for every box of the kind" in {
      val (_, d) = run(
        "\\use{document}\\use{box}\\vsize 200pt\\set boxminpiece {0pt}\n" +
          "\\newboxkind{rule}{Rule}{rules}{\\set boxkeep {1}}\n\nBefore.\n\n\\begin{rule}[One]\n\\begin{enumerate}\n" +
          (1 to stranding).map(i => s"\\item Item$i.").mkString("\n") + "\n\\end{enumerate}\n\\end{rule}\n\n",
      )
      val perPage = d.shipped.toList.map(pieces(_).length)
      perPage.sum shouldBe 1
      perPage.head shouldBe 0
    }

    "boxkeep does not hold back a box taller than a page: it still breaks" in {
      val ps = itemsPerPiece(40, "\\set boxkeep {1}")
      ps.length should be > 1
      ps.sum shouldBe 40
    }
  }

  "a box inside another box does not break (there is no page there)" in {
    val (_, doc) = run(
      "\\use{document}\\use{box}\\vsize 200pt\n\n\\setbox x \\vbox{\\begin{framed}\n" + paras(6) + "\n\\end{framed}}\\box x\n\n",
    )
    doc.shipped.toList.flatMap(pieces).length shouldBe 1
  }

  "a numbered kind numbers within the chapter, labels for \\autoref, and files itself in its list" in {
    val src =
      "\\use{book}\\use{box}\\newboxkind{biography}{Biography}{bio}[chapter]{\\set boxbg {#f6f1e7}}\n" +
        "\\mainmatter\\chapter{One}\n\n\\begin{biography}[Euclid]\n\\label{bio:euclid}\nGeometry.\n\\end{biography}\n\n" +
        "\\chapter{Two}\n\n\\begin{biography}[Al-Khwarizmi]\nAlgebra.\n\\end{biography}\n\n" +
        "\\begin{biography}[Gauss]\n\\label{bio:gauss}\nNumbers.\n\\end{biography}\n\nSee \\autoref{bio:gauss}.\n\n"
    val (t, doc) = run(src)
    t.references.commit()
    t.references.refText("bio:euclid") shouldBe Some("1.1")
    t.references.refText("bio:gauss") shouldBe Some("2.2")
    t.references.refKind("bio:gauss") shouldBe Some("Biography")
    val bio = t.references.list("bio")
    bio.map(_.title) shouldBe Vector("Euclid", "Al-Khwarizmi", "Gauss")
    bio.map(_.number) shouldBe Vector("1.1", "2.1", "2.2")
    bio.foreach(_.page should be > 0)
    // the title line carries the kind, the number and the title
    val titles = doc.shipped.toList.flatMap(pieces).map(p => texts(p).mkString(" "))
    titles.exists(s => s.contains("Biography") && s.contains("2.2") && s.contains("Gauss")) shouldBe true
  }

  "a kind numbered within the chapter has a plain number in an unnumbered chapter, as a figure does" in {
    val src =
      "\\use{book}\\use{box}\\newboxkind{biography}{Biography}{bio}[chapter]{}\n" +
        "\\frontmatter\\chapter{Preface}\n\n\\begin{biography}[Knuth]\n\\label{bio:knuth}\nBooks.\n\\end{biography}\n\n" +
        "\\chapter*{Introduction}\n\n\\begin{biography}[Euclid]\n\\label{bio:euclid}\nGeometry.\n\\end{biography}\n\n" +
        "\\mainmatter\\chapter{One}\n\n\\begin{biography}[Gauss]\n\\label{bio:gauss}\nNumbers.\n\\end{biography}\n\n"
    val (t, doc) = run(src)
    t.references.commit()
    t.references.refText("bio:knuth") shouldBe Some("1")
    t.references.refText("bio:euclid") shouldBe Some("2")
    t.references.refText("bio:gauss") shouldBe Some("1.1")
    t.references.list("bio").map(_.number) shouldBe Vector("1", "2", "1.1")
    val titles = doc.shipped.toList.flatMap(pieces).map(p => texts(p).mkString(" "))
    titles.exists(s => s.contains("0.")) shouldBe false
  }

  "a code listing in a box body is read raw" in {
    val (_, doc) = run("\\use{document}\\use{box}\\begin{framed}\n\\code{f(x) = {x + 1} // \\no}\n\\end{framed}\n\n")
    val text = doc.shipped.toList.flatMap(pieces).flatMap(texts).mkString
    text should include("\\no")
  }

  "a box body's first paragraph starts flush, as after a heading, and the next takes boxparindent" - {
    // Where each word is first drawn, and the body's indent: 15pt, with no space between paragraphs, as a book sets it.
    def xs(box: String): Map[String, Double] =
      class Recording extends HeadlessTypesetter:
        val drawn = ArrayBuffer[(String, Double)]()
        override def drawString(text: String, x: Double, y: Double): Unit = drawn += ((text, x))
      val t       = new Recording
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      Console.withOut(new java.io.ByteArrayOutputStream) {
        proc.process(
          "\\use{book}\\use{box}\\set boxparindent {15pt}\\set boxparskip {0pt}\n" +
            "\\newboxkind{aside}{Aside}{asides}[chapter]{}\n\\mainmatter\n\\chapter{One}\n" +
            s"Before the box.\n\nAn indented paragraph before it.\n\n$box\n\nAfter.\n\n",
        )
        t.end()
      }
      val drawn = t.drawn.toList
      drawn.map(_._1).distinct.map(w => w -> drawn.find(_._1 == w).get._2).toMap.withDefault(w => drawn.find(_._1.startsWith(w)).get._2)

    def check(box: String, title: String) =
      val x = xs(box)
      x("Firstpara") shouldBe x(title) +- 0.01        // flush with the title, or the body's left edge
      x("Secondpara") shouldBe x("Firstpara") + 15.0 +- 0.01

    "under a framed box's title" in
      check("\\begin{framed}[][Title]\nFirstpara of the body.\n\nSecondpara of the body.\n\\end{framed}", "Title")
    "under a numbered kind's title, after a blank line" in
      check("\\begin{aside}[Title]\n\nFirstpara of the body.\n\nSecondpara of the body.\n\\end{aside}", "Aside")
    "at the top of an untitled box" in {
      val x = xs("\\begin{framed}\nFirstpara of the body.\n\nSecondpara of the body.\n\\end{framed}")
      x("Secondpara") shouldBe x("Firstpara") + 15.0 +- 0.01
      x("Firstpara") shouldBe x("Before") + 0.6 + 6.0 +- 0.01 // the margin, the rule and the padding, no indent
    }
  }
