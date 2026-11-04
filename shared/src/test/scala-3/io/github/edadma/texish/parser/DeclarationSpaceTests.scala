package io.github.edadma.texish.parser

import io.github.edadma.path.Path
import io.github.edadma.texish.{Box, Builder, CharBox, HBox, HSpaceBox, HeadlessTypesetter, VerticalBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream

/** Whitespace around commands that set nothing — declarations (`\itshape`, `\small`), assignments (`\set`, `\def`,
  * `\stepcounter`), `\message`, `\noindent`.
  *
  * A source line holding only such a command is an ordinary line, not a blank one: only a line with nothing on it
  * but whitespace (or a `\par`) ends a paragraph. And a typed space is not set when the last thing set is already an
  * interword space — so the space after a declaration that follows a space, or a space on either side of a group
  * that sets nothing, does not double the gap.
  */
class DeclarationSpaceTests extends AnyFreeSpec with Matchers:

  /** The lines set for `src`, in order: one `HBox` per line on the main vertical list. Every paragraph here is
    * short enough to be one line, so the count is the paragraph count. */
  private def lines(src: String, baseDir: Option[String] = None): List[HBox] =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    baseDir.foreach(proc.setBaseDir)
    Console.withOut(new ByteArrayOutputStream) {
      proc.process(src)
      t.paragraph()
    }
    t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h }.toList

  /** The width of each gap between two runs of text in `boxes`: the summed width of everything that is neither a
    * character run nor a box, between one character run and the next. A doubled space is a gap twice the width. */
  private def gapsIn(boxes: Seq[Box]): List[Double] =
    val out    = List.newBuilder[Double]
    var seen   = false
    var gap    = 0.0
    boxes.foreach {
      case _: CharBox =>
        if seen then out += gap
        seen = true
        gap = 0.0
      case b => if seen then gap += b.width
    }
    out.result()

  /** The gaps on the single line `src` sets. */
  private def gaps(src: String, baseDir: Option[String] = None): List[Double] =
    val ls = lines(src, baseDir)
    ls.length shouldBe 1
    gapsIn(ls.head.boxes)

  /** The gaps inside the first `\hbox` set on the first line of `src`. */
  private def hboxGaps(src: String): List[Double] =
    val inner = lines(src).head.boxes.collect { case h: HBox => h }
    gapsIn(inner.head.boxes)

  private def indented(line: HBox): Boolean =
    line.boxes.takeWhile(!_.isInstanceOf[CharBox]).exists(b => b.isInstanceOf[HSpaceBox] && b.width > 1.0)

  private def same(actual: List[Double], expected: List[Double]): Unit =
    actual.length shouldBe expected.length
    actual.zip(expected).foreach((a, e) => a shouldBe e +- 0.01)

  private val oneGap = gaps("\\noindent aa bb")
  private val twoGaps = gaps("\\noindent aa bb cc")

  "a line holding only a command that sets nothing does not end the paragraph" - {
    val commands = List(
      "\\set foo {3}",
      "\\def foo {x}",
      "\\newcounter{d}",
      "\\stepcounter{c}",
      "\\message{hello}",
      "\\noindent",
      "\\itshape\\upshape",
    )

    commands.foreach { cmd =>
      s"$cmd" in {
        val src = s"\\newcounter{c}\n\\noindent aa\n$cmd\nbb\n"
        val ls  = lines(src)
        ls.length shouldBe 1
        same(gapsIn(ls.head.boxes), oneGap)
      }
    }
  }

  "two such lines in a row are still one paragraph with one space" in {
    val ls = lines("\\noindent aa\n\\set foo {3}\n\\set bar {4}\nbb\n")
    ls.length shouldBe 1
    same(gapsIn(ls.head.boxes), oneGap)
  }

  "a blank line after a line holding only a declaration still ends the paragraph" in {
    lines("aa\n\\set foo {3}\n\nbb\n").length shouldBe 2
  }

  "a line opening a group with a declaration continues the paragraph" in {
    val ls = lines("\\noindent aa\n{\\itshape\nbb\n}\n\ncc\n")
    ls.length shouldBe 2
    same(gapsIn(ls.head.boxes), oneGap)
  }

  "a line holding only a closing brace still ends the paragraph, before the next line's switch" in {
    // `}` then `\ltr` on the following line is how a right-to-left block is closed: the paragraph has to be
    // broken at the brace line, under the direction it was set in, not after the switch back.
    val ls = lines("\\rtl\n{\\itshape\naa\n}\n\\ltr\nbb\n")
    ls.length shouldBe 2
    ls.head.boxes.collect { case c: CharBox => c }.length shouldBe 1
  }

  "a box body that opens with a line break is set alike whether or not the box before it ended with one" in {
    // Two faces built the same way, as the gospel tracts build them: the second body opens with a line break
    // right after \noindent. A line break left pending at the end of the first body belongs to that body's
    // closed paragraph and must not make the second body's opening line break read as a blank line.
    def secondIndented(trailing: String): Boolean =
      val src =
        s"\\setbox a \\vbox{\\noindent\n\\hbox{X}\n\nfirst$trailing}\n\\setbox b \\vbox{\\noindent\n\\hbox{X}\n\nsecond}\n" +
          "\\noindent\\copy b\n"
      def lineWith(b: Box): Option[HBox] = b match
        case h: HBox if h.boxes.exists { case c: CharBox => c.text.contains("second"); case _ => false } => Some(h)
        case h: HBox         => h.boxes.view.flatMap(lineWith).headOption
        case v: VerticalBox  => v.boxes.view.flatMap(lineWith).headOption
        case _               => None
      indented(lines(src).flatMap(lineWith).head)
    secondIndented("") shouldBe true
    secondIndented("\n") shouldBe true
  }

  "a line break straight after a box's opening brace sets nothing, in that box or one nested in it" in {
    // the shape of a diagram: `\centerline{{` ends its line, and a label `\hbox{$0$}` is built inside; neither
    // the centred line nor the label may open with the space that line break would stand for
    def widths(src: String): (Double, Double) =
      val outer = lines(src).last
      (outer.width, outer.boxes.collect { case h: HBox => h }.head.width)
    val plain = widths("para\n\n\\hbox{\\hbox{$x$}}\n")
    for prefix <- List("para\n\n", "para\\par\n") do
      val (o, i) = widths(s"$prefix\\hbox{\n\\hbox{$$x$$}}\n")
      o shouldBe plain._1 +- 0.01
      i shouldBe plain._2 +- 0.01
  }

  "a line holding only spaces is blank and ends the paragraph" in {
    lines("aa\n   \nbb\n").length shouldBe 2
  }

  "\\par on its own line still ends the paragraph" in {
    lines("aa\n\\par\nbb\n").length shouldBe 2
  }

  "a comment-only line between two text lines is not blank: one paragraph, one space" in {
    val ls = lines("\\noindent aa\n// a remark\nbb\n")
    ls.length shouldBe 1
    same(gapsIn(ls.head.boxes), oneGap)
  }

  "a comment-only line after a blank line does not undo the paragraph break" in {
    lines("aa\n\n// a remark\nbb\n").length shouldBe 2
  }

  "a heading's trailing \\noindent followed by a blank line still sets the next paragraph flush" in {
    val ls = lines("\\def head t {\\par\\noindent\\bold{\\t}\\par\\noindent}\nfirst\n\n\\head{H}\n\nbody\n\nnext\n")
    ls.length shouldBe 4
    indented(ls(2)) shouldBe false
    indented(ls(3)) shouldBe true
  }

  "a heading's trailing \\noindent followed directly by text sets that text flush" in {
    val ls = lines("\\def head t {\\par\\noindent\\bold{\\t}\\par\\noindent}\nfirst\n\n\\head{H}\nbody\n")
    ls.length shouldBe 3
    indented(ls(2)) shouldBe false
  }

  "a declaration at the start of a group does not double the space before the group" in {
    same(gaps("\\noindent aa {\\itshape bb}"), oneGap)
  }

  "a declaration between two spaces sets one space" in {
    same(gaps("\\noindent aa \\bfseries bb"), oneGap)
  }

  "a size declaration in a group spaces like plain text on both sides" in {
    same(gaps("\\use{base}\n\\noindent aa {\\small bb} cc"), gaps("\\use{base}\n\\noindent aa bb cc"))
  }

  "a declaration at the end of a group does not double the space after the group" in {
    same(gaps("\\noindent aa {bb \\itshape} cc"), twoGaps)
  }

  "a line break after a declaration is one space, not two" in {
    same(gaps("\\noindent aa \\itshape\nbb"), oneGap)
    same(gaps("\\noindent aa {\\itshape\nbb}"), oneGap)
  }

  "a declaration directly after a word still leaves the typed space after it" in {
    same(gaps("\\noindent aa\\bfseries{} bb"), oneGap)
  }

  "an assignment between two spaces sets one space" in {
    same(gaps("\\noindent aa \\set foo {3} bb"), oneGap)
  }

  "a parameterless macro that sets nothing behaves like a declaration" in {
    same(gaps("\\def emphon {\\itshape}\n\\noindent aa {\\emphon bb}"), oneGap)
  }

  "a parameterless macro that sets text keeps the spaces on both sides" in {
    same(gaps("\\def name {John}\n\\noindent aa \\name bb"), twoGaps)
  }

  "a space typed after a closing brace whose group set text is kept" in {
    same(gaps("\\def m {January}\n\\noindent aa {\\m} bb"), twoGaps)
    same(gaps("\\noindent aa {\\bold{bb}} cc"), twoGaps)
  }

  "\\space is always set, so \\space\\space doubles and a typed space after \\space does not" in {
    val two = gaps("\\noindent aa\\space\\space bb")
    two.length shouldBe 1
    two.head shouldBe (2 * oneGap.head) +- 0.01
    same(gaps("\\noindent aa\\space bb"), oneGap)
  }

  "inside a macro body a declaration between spaces sets one space" in {
    same(gaps("\\def f x {aa {\\itshape \\x}}\n\\noindent \\f{bb}"), oneGap)
  }

  "in an hbox, as a running head is set, a declaration between spaces sets one space" in {
    val plain = hboxGaps("\\noindent\\hbox{aa bb}")
    same(hboxGaps("\\def headline {aa {\\itshape bb}}\n\\noindent\\hbox{\\headline}"), plain)
    same(hboxGaps("\\noindent\\hbox{aa \\bfseries bb}"), plain)
  }

  "in a package loaded by \\use, a declaration between spaces sets one space" in {
    val dir = Path.createTempDirectory("texish-decl-")
    val pkg = dir / "m.texish"
    pkg.writeText("\\def f x {\n  aa {\\itshape \\x}\n}\n\\def g {aa\n  \\set foo {3}\n  bb}\n")
    try
      same(gaps("\\use{m}\n\\noindent \\f{bb}", Some(dir.toPlatformString)), oneGap)
      gapsIn(lines("\\use{m}\n\\noindent \\g", Some(dir.toPlatformString)).head.boxes).length shouldBe 0
    finally
      try pkg.delete()
      catch case _: Exception => ()
      try dir.delete()
      catch case _: Exception => ()
  }
