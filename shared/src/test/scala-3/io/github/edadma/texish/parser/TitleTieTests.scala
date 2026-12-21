package io.github.edadma.texish.parser

import io.github.edadma.texish.{Builder, CharBox, DocumentMode, Glue, HeadlessTypesetter, Passes}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream
import scala.collection.mutable.ArrayBuffer

/** A tie in a heading's or caption's title is a tie wherever the title is printed again: the running head,
  * `\nameref`, the contents, and (as a plain space) the PDF outline. In any other value `~` is the character, since
  * the value may be a URL or a barcode's data.
  */
class TitleTieTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn   = new ArrayBuffer[(Int, String, Double)]
    val outline = new ArrayBuffer[String]
    var sheets  = 0

    override def drawString(s: String, x: Double, y: Double): Unit = if s.nonEmpty then drawn += ((sheets, s, y))
    override def ejectPageTarget(): Unit                           = sheets += 1
    override def outlineEntry(seq: Int, level: Int, title: String, dest: String): Unit = outline += title

  /** The document run to a fixed point; the final pass's typesetter. */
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

  private def book(src: String): Recording = run("\\use{book}\n\\mainmatter\n" + src)

  /** The words of every running head, in page order. */
  private def heads(t: Recording): String =
    t.drawn.filter(_._3 < t.getNumber("voffset")).map(_._2).mkString(" ")

  private def text(t: Recording): String = t.drawn.map(_._2).mkString(" ")

  private def noTieDrawn(t: Recording): Unit =
    text(t) should not include "~"
    text(t) should not include "\u00A0"

  /** The unset contents of a paragraph that has not been broken yet. */
  private def pending(src: String): Seq[io.github.edadma.texish.Box] =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new ByteArrayOutputStream)(proc.process(src))
    t.mode.asInstanceOf[Builder].list.toSeq

  "a chapter title's tie is a space in the running head" in {
    val t = book("\\chapter{Alpha,~Beta, Gamma,~Delta}\\label{ch:a}\none\n\\eject\ntwo\n")
    heads(t) should include("Alpha, Beta, Gamma, Delta")
    noTieDrawn(t)
  }

  "so is a starred chapter's" in {
    val t = book("\\chapter*{Alpha~Beta}\none\n\\eject\ntwo\n")
    heads(t) should include("Alpha Beta")
    noTieDrawn(t)
  }

  "and a section's, on the recto of a two-sided book" in {
    val t = run(
      "\\use{book}\n\\geometry paper:a5 twoside:on\n\\mainmatter\n\\chapter{One}\n\\section{Gamma~Delta}\na\n\\eject\nb\n\\eject\nc\n",
    )
    heads(t) should include("Gamma Delta")
    noTieDrawn(t)
  }

  "a tie beside other markup, and one inside it" in {
    val t = book("\\chapter{Alpha~\\italic{Beta~Gamma}}\none\n\\eject\ntwo\n")
    heads(t) should include("Alpha Beta Gamma")
    noTieDrawn(t)
  }

  "a tie beside a formula" in {
    val t = book("\\chapter{Area~$x$}\none\n\\eject\ntwo\n")
    heads(t) should include("Area")
    noTieDrawn(t)
  }

  "\\~ in a title is still the character" in {
    val t = book("\\chapter{Home~\\~ Dir}\none\n\\eject\ntwo\n")
    heads(t) should include("Home ~ Dir")
  }

  "\\nameref sets a section's, a starred chapter's and a caption's tie as a tie" in {
    val t = book(
      "\\chapter*{Star~One}\\label{c}\n\\section{Gamma~Delta}\\label{s}\n" +
        "\\figure{\n\\caption{Fig~Cap}\\label{f}\n}\n" +
        "[\\nameref{c}] [\\nameref{s}] [\\nameref{f}]\n",
    )
    noTieDrawn(t)
  }

  "the recorded title sets a tie the line may not break at" in {
    val boxes = pending("\\set currentlabelname {aaa~bbb}\\the\\currentlabelname")
    boxes.collect { case g: Glue if g.nobreak => g }.length shouldBe 1
    boxes.collect { case c: CharBox => c.text } shouldBe Seq("aaa", "bbb")
  }

  "the contents line sets it as a space, and the outline has a plain space" in {
    val t = run(
      "\\use{book}\n\\frontmatter\n\\contents\n\\mainmatter\n\\chapter{Alpha,~Beta}\n\\section{Gamma~\\italic{Delta}}\ntext\n" +
        "\\backmatter\n\\chapter{Works~Cited}\ntext\n",
    )
    noTieDrawn(t)
    t.outline should contain allOf ("1 Alpha, Beta", "1.1 Gamma Delta", "Works Cited")
  }

  "a ~ in any other value is the character" in {
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\set home {http://example.org/~me}")
    t.get("home").map(Value.display) shouldBe Some("http://example.org/~me")
  }
