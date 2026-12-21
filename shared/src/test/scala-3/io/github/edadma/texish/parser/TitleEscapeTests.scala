package io.github.edadma.texish.parser

import io.github.edadma.texish.{AnchorBox, DocumentMode, HeadlessTypesetter, IndexBuilder, Passes}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream
import scala.collection.mutable.ArrayBuffer

/** An escaped character in a title — `\$`, `\~`, `\{`, `\}`, `\\` — is that character wherever the title is printed
  * again: the contents, which replay it as source, the running head, `\nameref` and the PDF outline. A bare one used
  * to be recorded, so `\section{Costs \$5}` opened math in the contents.
  */
class TitleEscapeTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn   = new ArrayBuffer[(Int, String, Double)]
    val outline = new ArrayBuffer[String]
    var sheets  = 0

    override def drawString(s: String, x: Double, y: Double): Unit = if s.nonEmpty then drawn += ((sheets, s, y))
    override def ejectPageTarget(): Unit                           = sheets += 1
    override def outlineEntry(seq: Int, level: Int, title: String, dest: String): Unit = outline += title

  private def run(src: String): Recording =
    var last: Recording = null
    Console.withOut(new ByteArrayOutputStream) {
      Passes.untilStable() { () => new Recording } { case t: Recording =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        t.document = new DocumentMode(t)
        proc.process(src + "\n")
        t.end()
        last = t
      }
    }
    last

  private def words(t: Recording, page: Int): String = t.drawn.filter(_._1 == page).map(_._2).mkString(" ")
  private def text(t: Recording): String             = t.drawn.map(_._2).mkString(" ")

  private def heads(t: Recording): String =
    t.drawn.filter(_._3 < t.getNumber("voffset")).map(_._2).mkString(" ")

  /** A book whose one chapter has the title: contents on the first page, then the chapter over two pages. */
  private def titled(title: String): Recording =
    run(
      s"\\use{book}\n\\frontmatter\n\\contents\n\\mainmatter\n\\chapter{$title}\\label{k}\nName [\\nameref{k}] end.\n\\eject\nmore\n",
    )

  for (title, printed) <- Seq(
      "Costs \\$5 now"             -> "Costs $5 now",
      "From \\$5 to \\$6 each"     -> "From $5 to $6 each",
      "Home \\~ dir"               -> "Home ~ dir",
      "Set \\{a\\} here"           -> "Set {a} here",
      "Open \\{ only"              -> "Open { only",
      "A path a \\textbackslash"   -> "A path a \\",
      "Tied~\\$5"                  -> "Tied $5",
      "An \\italic{\\$5} note"     -> "An $5 note",
      "AT\\&T \\#1 100\\% a\\_b"   -> "AT&T #1 100% a_b",
    )
  do
    s"'$title' prints as itself in the contents, the running head, \\nameref and the outline" in {
      // set in several fonts, a title may be drawn in more than one piece
      def closed(s: String): String = s.replace(" ", "").replace("\u00A0", "")
      val t = titled(title)
      closed(words(t, 0)) should include(closed(printed))
      closed(heads(t)) should include(closed(printed))
      closed(text(t)) should include(closed(s"[$printed]"))
      t.outline should contain(s"1 $printed")
    }

  "a title that holds a dollar sign and a formula keeps both" in {
    AnchorBox.titlePieces("A \\$5 $x^2$ and \\$6") shouldBe Vector(
      AnchorBox.TitlePiece.Words("A $5 "),
      AnchorBox.TitlePiece.Formula("$x^2$"),
      AnchorBox.TitlePiece.Words(" and $6"),
    )
    val t = titled("A \\$5 $x$ and \\$6")
    t.outline should contain("1 A $5 x and $6")
  }

  "an escaped dollar inside a formula does not end it" in {
    AnchorBox.titlePieces("$a \\$ b$ c") shouldBe Vector(
      AnchorBox.TitlePiece.Formula("$a \\$ b$"),
      AnchorBox.TitlePiece.Words(" c"),
    )
  }

  "a dollar sign nothing closes is the character" in {
    AnchorBox.titlePieces("cost $5") shouldBe Vector(AnchorBox.TitlePiece.Words("cost $5"))
  }

  "a formula's braces and commands are recorded as they were typed" in {
    val t = run("\\use{document}\n\\section{Set $\\{a\\}$ x}\ntext\n")
    t.references.list("toc").map(_.title) shouldBe Vector("Set $\\{a\\}$ x")
  }

  "a macro that prints an escaped character works in a title" in {
    val t = run(
      "\\use{book}\n\\def price {\\$5}\n\\def two {\\bold{\\$6}}\n\\frontmatter\n\\contents\n\\mainmatter\n\\chapter{At \\price}\n\\section{At \\two}\ntext\n",
    )
    t.outline should contain allOf ("1 At $5", "1.1 At $6")
  }

  "a list of figures takes an escaped character in a caption" in {
    val t = run("\\use{document}\n\\listoffigures\n\n\\figure{\\caption{Only \\$5}}\n\nafter\n")
    text(t).replace(" ", "").split("Only\\$5", -1).length shouldBe 3 // the list and the caption
  }

  "a labels file carries the escape to the document that reads it" in {
    val file = titled("Costs \\$5 or \\$6").references.labelsFile
    file should include("{Costs \\$5 or \\$6}")
    text(run(s"\\use{document}\n$file\nSee [\\nameref{k}].\n")).replace(" ", "") should include("[Costs$5or$6]")
  }

  "a mark read as a value is its characters, not its source" in {
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    t.set("firstmark", "Costs \\$5")
    proc.process("\\set x {\\the\\firstmark}")
    t.get("x").map(Value.display) shouldBe Some("Costs $5")
  }

  "an index term keeps its escape, and an escaped brace groups nothing" in {
    val t = run("\\use{document}\nWord\\index{\\$5 bill} and\\index{\\{ brace!open}.\n\n\\printindex\n")
    text(t) should (include("$5") and include("{") and include("open"))
    IndexBuilder.parse("\\{ brace!open").levels.map(_.display) shouldBe Vector("\\{ brace", "open")
    IndexBuilder.parse("\\$5 bill").levels.map(_.key) shouldBe Vector("$5 bill")
  }
