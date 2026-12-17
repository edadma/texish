package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.Files

import scala.collection.mutable.ArrayBuffer

/** The `solutions` package (packages/solutions.texish) and the two engine primitives it is built from:
  * `\newrawenvironment`, whose body arrives raw in `rawbody`, and `\scantokens`, which reads a text again as input.
  * A solution is written beside its exercise, set nowhere there, and printed by `\printsolutions` at the back under
  * its exercise's number, with page references both ways that resolve across passes.
  */
class SolutionsTests extends AnyFreeSpec with Matchers:

  private class RecordingTypesetter extends HeadlessTypesetter:
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    override def drawString(text: String, x: Double, y: Double): Unit = sheets.last += text
    // math is set glyph by glyph; record each as a marker so a test can see where math was set
    override def drawGlyph(font: RenderFont, glyph: Int, x: Double, y: Double): Unit =
      sheets.last += "<g>"
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]

  /** Run a document to a fixed point, returning each shipped sheet's drawn text with the spaces removed (so a check
    * does not depend on how the drawer splits a line into strings).
    */
  private def run(src: String, baseDir: Option[String] = None): Seq[String] =
    var out = Seq.empty[String]

    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new RecordingTypesetter } { case t: RecordingTypesetter =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        baseDir.foreach(proc.setBaseDir)
        proc.process(src + "\n")
        t.end()
        out = t.sheets.map(_.mkString.replace(" ", "")).toSeq.filter(_.nonEmpty)
      }
    }

    out

  private val preamble =
    "\\use{book}\n\\use{theorem}\n\\use{solutions}\n\\geometry twoside:off\n\\newtheorem{exercise}{Exercise}[section]\n"

  private val book = preamble +
    """\mainmatter
      |\chapter{Alpha}
      |\section{First}
      |\begin{exercise}
      |Do ALPHAONE.
      |\end{exercise}
      |\begin{solution}
      |SOLONE text.
      |\end{solution}
      |\begin{exercise}
      |Do ALPHATWO, which has no solution.
      |\end{exercise}
      |\begin{exercise}
      |Do ALPHATHREE.
      |\begin{solution}
      |SOLTHREE $x^2$ text.
      |\end{solution}
      |\end{exercise}
      |\chapter{Beta}
      |\section{Second}
      |\begin{exercise}
      |Do BETAONE.
      |\end{exercise}
      |\begin{solution}
      |SOLFOUR uses \code{if (x) { print("a\n") } // done}
      |\begin{code}
      |unbalanced { \brace
      |\end{code}
      |\end{solution}
      |\backmatter
      |\chapter{Solutions}
      |\printsolutions
      |""".stripMargin

  "a solution is set only where \\printsolutions is, in order, under its exercise's number" in {
    val pages = run(book)
    val back  = pages.last
    val front = pages.init.mkString

    for s <- Seq("SOLONE", "SOLTHREE", "SOLFOUR") do
      front should not include s
      back should include(s)

    back.indexOf("SOLONE") should be < back.indexOf("SOLTHREE")
    back.indexOf("SOLTHREE") should be < back.indexOf("SOLFOUR")
    back should include("Exercise1.1.1(page1)")
    back should include("Exercise1.1.3(page1)")
    back should include("Exercise2.1.1(page2)")
    back should not include "1.1.2" // the exercise with no solution has none printed
    // the number a solution is filed under is the one the exercise's own head shows (theorem's \thmnumber)
    front should include("Exercise1.1.1.")
    front should include("Exercise1.1.3.")
    front should include("Exercise2.1.1.")
  }

  "solutions are grouped under a heading for each chapter" in {
    val back = run(book).last
    back should include("Chapter1·Alpha")
    back should include("Chapter2·Beta")
    back.indexOf("Chapter1·Alpha") should be < back.indexOf("SOLONE")
    back.indexOf("SOLTHREE") should be < back.indexOf("Chapter2·Beta")
    back.indexOf("Chapter2·Beta") should be < back.indexOf("SOLFOUR")
  }

  "a solution's code listing keeps its braces, backslashes and slashes" in {
    val back = run(book).last
    back should include("""if(x){print("a\n")}//done""")
    back should include("""unbalanced{\brace""")
  }

  "a solution's math is set as math" in {
    val back = run(book).last
    back should include("SOLTHREE<g><g>text.") // x and its superscript 2, set as math glyphs
    run(book).init.mkString should not include "SOLTHREE"
  }

  "with solutionmarkers on, the exercise names its solution's page" in {
    val pages = run(book.replace("\\use{solutions}\n", "\\use{solutions}\n\\global\\set solutionmarkers {1}\n"))
    pages.head should include("(Solutiononpage3.)")
    pages(1) should include("(Solutiononpage3.)")
  }

  "markers are off by default" in {
    run(book).init.mkString should not include "Solutiononpage"
  }

  "\\newrawenvironment hands its body over raw, and \\scantokens reads it back as input" in {
    val pages = run(
      "\\newrawenvironment keep {\\global\\set kept {\\rawbody}}\n" +
        "\\begin{keep}\\code{a{b}\\c} // not a comment\n\\end{keep}\n" +
        "\\if {\\contains{\\kept}{comment}}KEPTRAW\\fi\n" +
        "BEFORE \\scantokens{\\kept} AFTER",
    )
    // the body is kept exactly as written, comment marker and all ...
    pages.mkString should include("KEPTRAW")
    // ... and read back as input, where \code reads its own body raw and a // outside it is a comment again
    pages.mkString should include("""BEFOREa{b}\cAFTER""")
  }

  /** A fresh document directory holding the given (relative path -> content) files. */
  private def docDir(files: (String, String)*): String =
    val dir = Files.createTempDirectory("texish-solutions-")
    files.foreach { (name, content) =>
      val p = dir.resolve(name)
      Files.createDirectories(p.getParent)
      Files.write(p, content.getBytes(StandardCharsets.UTF_8))
    }
    dir.toString

  "a solution written in an included chapter resolves its file paths against that chapter when printed at the back" in {
    val dir = docDir(
      "chapters/c.texish" ->
        """\chapter{Gamma}
          |\section{Third}
          |\begin{exercise}
          |Do GAMMAONE.
          |\end{exercise}
          |\begin{solution}
          |SOLCODE
          |\codefile{../code/x.avin}
          |\verbatimfile{out.txt}
          |\end{solution}
          |""".stripMargin,
      "code/x.avin"      -> "CHAPCODE\n",
      "chapters/out.txt" -> "CHAPOUT\n",
      "out.txt"          -> "DOCOUT\n", // where the printing file would look: must NOT be the one set
    )
    val pages = run(
      preamble + "\\mainmatter\n\\include{chapters/c.texish}\n\\backmatter\n\\chapter{Solutions}\n\\printsolutions\n",
      Some(dir),
    )
    val back = pages.last
    pages.init.mkString should not include "SOLCODE"
    back should include("SOLCODE")
    back should include("CHAPCODE")
    back should include("CHAPOUT")
    back should not include "DOCOUT"
  }

  "\\newrawenvironment leaves the body's directory in \\rawdir, and \\scantokens dir: reads a text as if from there" in {
    val dir = docDir(
      "sub/part.texish" -> "\\begin{keep}\\verbatimfile{here.txt}\\end{keep}\n",
      "sub/here.txt"    -> "SUBFILE\n",
      "here.txt"        -> "TOPFILE\n",
    )
    val src =
      "\\newrawenvironment keep {\\global\\set kept {\\rawbody}\\global\\set keptdir {\\rawdir}}\n" +
        "\\include{sub/part.texish}\n" +
        "\\scantokens{\\kept}\n" +                     // no dir: the text belongs to the file reading it
        "\\scantokens dir:{\\keptdir} {\\kept}\n"      // as if from the file it was written in
    val all = run(src, Some(dir)).mkString
    all.indexOf("TOPFILE") should be >= 0
    all.indexOf("SUBFILE") should be > all.indexOf("TOPFILE")
  }
