package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The PDF navigation layer: cross-references, contents and index page numbers link to their targets; parts,
  * chapters and sections (and unnumbered chapters, through `\pdfbookmark`) become outline items; `\title` and
  * `\author` set the document information; `\newlabel` declares labels that live in another document, and
  * [[ReferenceTable.labelsFile]] writes them. A recording typesetter stands in for the PDF backend's seams.
  */
class PdfLinkTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val events  = new ArrayBuffer[String]
    val anchors = new ArrayBuffer[String]
    val outline = new ArrayBuffer[(Int, Int, String, String)]
    val info    = scala.collection.mutable.Map[String, String]()
    val drawn   = new ArrayBuffer[String]

    override def beginLink(uri: String): Unit                                       = events += s"uri:$uri"
    override def beginLinkTo(dest: String): Unit                                    = events += s"dest:$dest"
    override def endLink(): Unit                                                    = events += "end"
    override def anchor(name: String, x: Double, y: Double): Unit                   = anchors += name
    override def outlineEntry(seq: Int, level: Int, title: String, dest: String): Unit = outline += ((seq, level, title, dest))
    override def setInfo(key: String, value: String): Unit                          = info(key) = value
    override def drawString(s: String, x: Double, y: Double): Unit =
      if s.nonEmpty then
        drawn += s
        events += s"draw:$s"

  /** The document run to a fixed point; the final pass's typesetter. */
  private def run(src: String, prefix: String = ""): Recording =
    var last: Recording = null
    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new Recording } { case t: Recording =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        t.document = new DocumentMode(t)
        proc.process(prefix + src + "\n")
        t.end()
        last = t
      }
    }
    last

  private def book(src: String): Recording = run(src, "\\use{book}\n\\frontmatter\n\\contents\n\\mainmatter\n")

  /** The drawn text, space-joined; a linked reference draws as a run of its own, so the join's spaces inside its
    * brackets are closed. */
  private def text(t: Recording): String = t.drawn.mkString(" ").replace("[ ", "[").replace(" ]", "]")

  /** The links in the order drawn, each as its target and the text drawn inside it. */
  private def links(t: Recording): Seq[(String, String)] =
    val out  = ArrayBuffer[(String, String)]()
    var open = Option.empty[(String, StringBuilder)]
    for e <- t.events do
      if e.startsWith("dest:") || e.startsWith("uri:") then open = Some((e, new StringBuilder))
      else if e == "end" then
        open.foreach((d, sb) => out += ((d, sb.toString)))
        open = None
      else if e.startsWith("draw:") then open.foreach(_._2 ++= e.drop(5))
    out.toSeq

  "a reference to a label in the document links to the label's destination" in {
    val t = book("\\chapter{Alpha}\\label{ch:a}\nSee \\autoref{ch:a} and \\ref{ch:a} on page \\pageref{ch:a}.\n")
    val ls = links(t)
    ls should contain(("dest:ref:ch:a", "Chapter1")) // the kind word and the number, tied: both inside the one link
    ls should contain(("dest:ref:ch:a", "1"))
    t.anchors should contain("ref:ch:a")
  }

  "a citation links to its bibliography entry" in {
    val t = run(
      "\\use{document}\nAs \\cite{knuth} says.\n\\begin{thebibliography}\n\\bibitem{knuth} D. Knuth.\n\\end{thebibliography}\n",
    )
    links(t) should contain(("dest:ref:knuth", "1"))
  }

  /** One pass of `src` with label `x` declared as "7"; the colours of the characters inside its links. */
  private def linkColours(src: String): Set[Color] =
    val shipped = ArrayBuffer[Box]()
    val t       = new HeadlessTypesetter
    val h       = new TypesetterHandler(t)
    val proc    = new Processor(h)
    registerTypesettingPrimitives(proc, h)
    t.document = new DocumentMode(t):
      override infix def add(box: Box): Unit =
        shipped += box
        super.add(box)
    t.references.declare("x", "7")
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process(src + "\n"))
    t.end()
    def links(b: Box): List[LinkBox] = b match
      case l: LinkBox => List(l)
      case h: HBox    => h.boxes.toList.flatMap(links)
      case v: VBox    => v.boxes.toList.flatMap(links)
      case _          => Nil
    shipped.toList.flatMap(links).flatMap(l => charsOf(l.box)).map(_.color).toSet

  "a reference draws in the surrounding colour unless linkcolor is set" in {
    val plain = linkColours("See \\ref{x}.")
    plain should not be empty
    plain should not contain Color("blue")
    linkColours("\\set linkcolor {red}See \\ref{x}.") shouldBe Set(Color("red"))
  }

  "\\href draws blue by default, and in the surrounding colour when urlcolor is empty" in {
    linkColours("\\href{https://example.org}{site}") shouldBe Set(Color("blue"))
    val plain = linkColours("\\set urlcolor {}\\href{https://example.org}{site}")
    plain should not be empty
    plain should not contain Color("blue")
  }

  private def charsOf(b: Box): List[CharBox] = b match
    case c: CharBox => List(c)
    case l: LinkBox => charsOf(l.box)
    case h: HBox    => h.boxes.toList.flatMap(charsOf)
    case v: VBox    => v.boxes.toList.flatMap(charsOf)
    case _          => Nil

  "a contents page number links to its heading's contents line" in {
    val t  = book("\\chapter{Alpha}\n\\section{One}\ntext\n")
    val ls = links(t)
    ls.map(_._1) should contain allOf ("dest:toc:0", "dest:toc:1")
    t.anchors should contain allOf ("toc:0", "toc:1")
  }

  "index page numbers link to the index marks" in {
    val t = run("\\use{document}\nAn apple\\index{apple} here.\n\\printindex\n")
    links(t) should contain(("dest:idx:0", "1"))
    t.anchors should contain("idx:0")
  }

  "IndexBuilder links each end of a range to its own page" in {
    import IndexBuilder.{Encap, Ref}
    val refs = Seq(Ref(Encap.Page(""), "3", "", 0), Ref(Encap.Page(""), "4", "", 1))
    IndexBuilder.pages(refs, Some(i => s"d$i")) shouldBe "\\hyperlink{d0}{3}–\\hyperlink{d1}{4}"
    IndexBuilder.pages(refs) shouldBe "3–4"
  }

  "parts, chapters and sections become nested outline items; subsections only with outlinedepth 2" in {
    val src = "\\part{Start}\n\\chapter{Alpha}\n\\section{One}\n\\subsection{Deep}\ntext\n"
    val t   = book(src)
    t.outline.sortBy(_._1).map((_, l, ti, _) => (l, ti)) shouldBe Seq((0, "Contents"), (-1, "I Start"), (0, "1 Alpha"), (1, "1.1 One"))
    book("\\set outlinedepth {2}\n" + src).outline.map(_._3) should contain("1.1.1 Deep")
  }

  "an unnumbered chapter is an outline item with no contents line, beside the parts in the back matter" in {
    val t = book("\\part{Start}\n\\chapter{Alpha}\ntext\n\\backmatter\n\\chapter{Index}\ntext\n")
    t.outline.sortBy(_._1).map((_, l, ti, _) => (l, ti)).last shouldBe ((-1, "Index"))
    links(t).map(_._2) should not contain "Index"
  }

  "\\pdfbookmark adds an outline item at its level; \\title and \\author set the document information" in {
    val t = run("\\use{document}\n\\title{My Book}\n\\author{A. Writer}\n\\pdfbookmark level:1 {Extra}\ntext\n")
    t.outline.map(o => (o._2, o._3)) should contain((1, "Extra"))
    t.info("title") shouldBe "My Book"
    t.info("author") shouldBe "A. Writer"
  }

  "\\newlabel declares a label from another document: printed, but not a link" in {
    val decl = "\\newlabel{ch:fn}{3}{Chapter}{Functions and Their Design}{57}\n"
    val t    = book(decl + "\\chapter{Alpha}\nSee [\\autoref{ch:fn}] [\\ref{ch:fn}] [\\nameref{ch:fn}] [\\pageref{ch:fn}].\n")
    val out = text(t)
    out should include("[Chapter 3]")
    out should include("[3]")
    out should include("[Functions and Their Design]")
    out should include("[57]")
    links(t).map(_._1) should not contain "dest:ref:ch:fn"
  }

  "a label the document declares wins over a \\newlabel of the same name" in {
    val t = book("\\newlabel{ch:a}{9}{Chapter}{Old}{}\n\\chapter{Alpha}\\label{ch:a}\nSee [\\autoref{ch:a}] [\\nameref{ch:a}].\n")
    val out = text(t)
    out should include("[Chapter 1]")
    out should include("[Alpha]")
    links(t) should contain(("dest:ref:ch:a", "Chapter1")) // the kind word and number, tied, in one link
  }

  "the labels file holds every label as \\newlabel lines that read back the same" in {
    val t     = book("\\chapter{Alpha}\\label{ch:a}\n\\section{One}\\label{sec:one}\ntext\n")
    val file  = t.references.labelsFile
    file should include("\\newlabel{ch:a}{1}{Chapter}{Alpha}{")
    file should include("\\newlabel{sec:one}{1.1}{Section}{One}{")
    val again = book(file + "\\chapter{Other}\nSee [\\autoref{sec:one}] [\\nameref{ch:a}].\n").drawn.mkString(" ").replace("[ ", "[").replace(" ]", "]")
    again should include("[Section 1.1]")
    again should include("[Alpha]")
  }

  "\\hyperlink and \\hypertarget link to a destination the document names" in {
    val t = run("\\hypertarget{here}{Target} and \\hyperlink{here}{back}\n")
    links(t) should contain(("dest:here", "back"))
    t.anchors should contain("here")
  }
