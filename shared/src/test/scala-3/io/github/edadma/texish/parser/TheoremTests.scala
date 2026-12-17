package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The `theorem` package (packages/theorem.texish) drawn through the full parser: a `\label` inside a theorem-like
  * environment naming the theorem itself (its own number, its head word for `\autoref`, its note for `\nameref`),
  * the three amsthm styles, numbering within a book's section (chapter.section.n), the space around the
  * environments as lengths, the proof environment's end-of-proof box on its last line, and the variables a
  * package hanging off a theorem reads.
  */
class TheoremTests extends AnyFreeSpec with Matchers:

  private class RecordingTypesetter extends HeadlessTypesetter:
    val drawn = new ArrayBuffer[(String, Double, Double)]
    override def drawString(text: String, x: Double, y: Double): Unit =
      drawn += ((text, x, y))

  private class CapturingDocument(t: HeadlessTypesetter) extends DocumentMode(t):
    val shipped = new ArrayBuffer[VBox]
    override infix def add(box: Box): Unit =
      shipped += box.asInstanceOf[VBox]
      super.add(box)

  private case class Run(t: RecordingTypesetter, pages: Seq[Box])

  private def run(cls: String, body: String): Run =
    val t       = new RecordingTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val doc = new CapturingDocument(t)
    t.document = doc
    Console.withOut(new java.io.ByteArrayOutputStream)(
      proc.process(s"\\set raggedbottom {1}\n\\use{$cls}\n\\use{theorem}\n$body\n"),
    )
    t.end()
    Run(t, doc.shipped.toSeq)

  private def text(r: Run, key: String): String = r.t.get(key) match
    case Some(Value.Text(s)) => s
    case Some(v)             => Value.display(v)
    case None                => "<unset>"

  private def chars(b: Box): List[CharBox] = b match
    case c: CharBox => List(c)
    case h: HBox    => h.boxes.toList.flatMap(chars)
    case v: VBox    => v.boxes.toList.flatMap(chars)
    case _          => Nil

  private def styleOf(r: Run, mark: String): Set[String] =
    r.pages.toList.flatMap(chars).collectFirst { case c if c.text.contains(mark) => c.font.style }.get

  private def lines(b: Box): List[HBox] = b match
    case h: HBox => List(h)
    case v: VBox => v.boxes.toList.flatMap(lines)
    case _       => Nil

  private def hasPicture(h: HBox): Boolean = h.boxes.exists {
    case _: PictureBox => true
    case i: HBox       => hasPicture(i)
    case _             => false
  }

  private def yOf(r: Run, s: String): Double = r.t.drawn.find(_._1.contains(s)).get._3

  // ---- 1. \label inside a theorem names the theorem ---------------------------

  "a \\label in an exercise numbered within the chapter refers to the exercise, not the subsection" in {
    val r = run(
      "book",
      """\newtheorem{exercise}{Exercise}[chapter]
        |\mainmatter
        |\chapter{One}
        |\chapter{Two}
        |\section{S}
        |\subsection{SS}
        |\begin{exercise}
        |First.
        |\end{exercise}
        |\begin{exercise}[Reverse]\label{ex:rev}
        |Reverse a list.
        |\end{exercise}
        |\set a {\ref{ex:rev}}\set b {\autoref{ex:rev}}\set c {\nameref{ex:rev}}""".stripMargin,
    )
    text(r, "a") shouldBe "2.2"
    text(r, "b") shouldBe "Exercise 2.2"
    text(r, "c") shouldBe "Reverse"
  }

  "a theorem numbered within the chapter refs as chapter.n, and a sharer uses its numbering" in {
    val r = run(
      "book",
      """\newtheorem{theorem}{Theorem}[chapter]
        |\newtheorem{lemma}[theorem]{Lemma}
        |\mainmatter
        |\chapter{One}
        |\begin{theorem}\label{thm:x}
        |T.
        |\end{theorem}
        |\begin{lemma}\label{lem:y}
        |L.
        |\end{lemma}
        |\set a {\ref{thm:x}}\set b {\autoref{thm:x}}\set c {\autoref{lem:y}}""".stripMargin,
    )
    text(r, "a") shouldBe "1.1"
    text(r, "b") shouldBe "Theorem 1.1"
    text(r, "c") shouldBe "Lemma 1.2"
  }

  "after \\end a \\label refers to the enclosing section again" in {
    val r = run(
      "document",
      """\newtheorem{theorem}{Theorem}
        |\section{S}
        |\begin{theorem}
        |T.
        |\end{theorem}
        |\label{after}
        |\set a {\autoref{after}}""".stripMargin,
    )
    text(r, "a") shouldBe "Section 1"
  }

  // ---- 2. styles ---------------------------------------------------------------

  "\\theoremstyle sets the head and body faces of the \\newtheorem calls after it" in {
    val r = run(
      "document",
      """\newtheorem{theorem}{Theorem}
        |\theoremstyle{definition}
        |\newtheorem{definition}{Definition}
        |\theoremstyle{remark}
        |\newtheorem{remark}{Remark}
        |\begin{theorem}
        |Pbody
        |\end{theorem}
        |\begin{definition}
        |Dbody
        |\end{definition}
        |\begin{remark}
        |Rbody
        |\end{remark}
        |After""".stripMargin,
    )
    styleOf(r, "Theorem") should (contain("bold") and not contain "italic")
    styleOf(r, "Pbody") should (contain("italic") and not contain "bold")
    styleOf(r, "nition") should (contain("bold") and not contain "italic") // "Defi" sets as a ligature
    styleOf(r, "Dbody") should (not contain "italic" and not contain "bold")
    styleOf(r, "Remark") should (contain("italic") and not contain "bold")
    styleOf(r, "Rbody") should (not contain "italic" and not contain "bold")
    styleOf(r, "After") should (not contain "italic" and not contain "bold")
  }

  // ---- 3. numbering within a book's section -----------------------------------

  "an exercise numbered within the section in a book is chapter.section.n and resets per section" in {
    val r = run(
      "book",
      """\newtheorem{exercise}{Exercise}[section]
        |\mainmatter
        |\chapter{A}
        |\section{A1}
        |\begin{exercise}\label{e:a}
        |x
        |\end{exercise}
        |\section{A2}
        |\begin{exercise}\label{e:b}
        |x
        |\end{exercise}
        |\begin{exercise}\label{e:c}
        |x
        |\end{exercise}
        |\chapter{B}
        |\section{B1}
        |\begin{exercise}\label{e:d}
        |x
        |\end{exercise}
        |\set a {\ref{e:a} \ref{e:b} \ref{e:c} \ref{e:d}}""".stripMargin,
    )
    text(r, "a") shouldBe "1.1.1 1.2.1 1.2.2 2.1.1"
    r.t.drawn.map(_._1) should contain("1.2.2.") // the head's number, with its closing period
  }

  // ---- 4. spacing ----------------------------------------------------------------

  "the space above a theorem is the length theorempreskip, 3pt plus 1pt minus 1pt by default" in {
    def gap(setting: String) =
      val r = run(
        "document",
        s"""$setting
           |\\newtheorem{theorem}{Theorem}
           |\\noindent Before
           |\\begin{theorem}
           |T.
           |\\end{theorem}""".stripMargin,
      )
      yOf(r, "Theorem") - yOf(r, "Before")
    val r = run("document", "\\set p {\\the\\theorempreskip}\\set q {\\the\\theorempostskip}")
    text(r, "p") shouldBe "3pt plus 1pt minus 1pt"
    text(r, "q") shouldBe "3pt plus 1pt minus 1pt"
    (gap("\\setlength{theorempreskip}{23pt}") - gap("\\setlength{theorempreskip}{3pt}")).abs shouldBe 20.0 +- 0.01
  }

  "the space below a theorem is the length theorempostskip" in {
    def gap(setting: String) =
      val r = run(
        "document",
        s"""$setting
           |\\newtheorem{theorem}{Theorem}
           |\\begin{theorem}
           |Tbody.
           |\\end{theorem}
           |\\noindent After""".stripMargin,
      )
      yOf(r, "After") - yOf(r, "Tbody")
    (gap("\\setlength{theorempostskip}{23pt}") - gap("\\setlength{theorempostskip}{3pt}")).abs shouldBe 20.0 +- 0.01
  }

  // ---- 5. proof ----------------------------------------------------------------

  "a proof sets an italic head and an upright body, with the end-of-proof box on its last line" in {
    val r = run(
      "document",
      """\begin{proof}
        |Trivially Zlast.
        |\end{proof}
        |After""".stripMargin,
    )
    styleOf(r, "Proof") should contain("italic")
    styleOf(r, "Trivially") should not contain "italic"
    val ls      = r.pages.toList.flatMap(lines)
    val withBox = ls.filter(hasPicture)
    withBox should have size 1
    chars(withBox.head).map(_.text).mkString should include("Zlast")
  }

  "a proof's note replaces the head word, and a proof that set \\qed itself gets no second box" in {
    val r = run(
      "document",
      """\begin{proof}[Sketch of the argument]
        |Done. \qed
        |\end{proof}""".stripMargin,
    )
    r.t.drawn.map(_._1).mkString(" ") should include("Sketch")
    r.t.drawn.map(_._1).mkString(" ") should not include "Proof"
    r.pages.toList.flatMap(lines).count(hasPicture) shouldBe 1
  }

  "endinpar:1 runs an environment's end-code before its last paragraph is broken" in {
    val r = run(
      "document",
      """\newenvironment inpar endinpar:1 {\noindent A} {Zin}
        |\newenvironment outpar {\noindent B} {Zout}
        |\begin{inpar}
        |Lastin
        |\end{inpar}
        |\begin{outpar}
        |Lastout
        |\end{outpar}""".stripMargin,
    )
    yOf(r, "Zin") shouldBe yOf(r, "Lastin")
    yOf(r, "Zout") should not be yOf(r, "Lastout")
  }

  // ---- the theorem's record, for packages that hang off it -----------------------

  "each \\begin records the environment, head word, formatted number and note globally" in {
    val r = run(
      "book",
      """\theoremstyle{definition}
        |\newtheorem{exercise}{Exercise}[section]
        |\mainmatter
        |\chapter{A}
        |\section{A1}
        |\section{A2}
        |\begin{exercise}[Reverse]
        |x
        |\end{exercise}""".stripMargin,
    )
    text(r, "thmenv") shouldBe "exercise"
    text(r, "thmhead") shouldBe "Exercise"
    text(r, "thmnumber") shouldBe "1.2.1"
    text(r, "thmnote") shouldBe "Reverse"
  }
