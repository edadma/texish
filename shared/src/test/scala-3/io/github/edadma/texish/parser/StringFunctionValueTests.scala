package io.github.edadma.texish.parser

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** The string functions as *values*, which is how a package uses them: `\set x {\upcase{ab}}`, `\words{\moves}`,
  * `\if {\= {\trim{\s}} {…}}`. Two things have to hold for that, and neither is visible from the text a function
  * writes where it stands.
  *
  * The first is that the function sets a result at all. Without one, expression evaluation falls back to the
  * argument's own tokens — so `\upcase` in a `\set` yields the text it was given, unchanged. That reads as the
  * operation having run and done nothing, which is the worst way for it to fail.
  *
  * The second is that a literal argument stays the characters it was written as. Value evaluation reads a lone
  * text token as the number it parses as, and `Double.parseDouble` accepts far more than a document author has in
  * mind: "1.e4" is 1.0 × 10⁴. A string function handed those characters must split, case or measure *them*, not
  * the number — that is the whole point of a verbatim `<name>` argument, whose documentation names \words as the
  * way to consume it.
  */
class StringFunctionValueTests extends AnyFreeSpec with Matchers:

  private def run(src: String): StringHandler =
    val h    = new StringHandler
    val proc = new Processor(h)
    proc.process(src)
    h

  private def value(src: String): String = Value.display(run(src).get("x"))

  "\\detokenize yields its argument's source, unexpanded" - {
    "a command stays its name, with the space that separates it from a word" in {
      value("\\set x {\\detokenize{\\ttfamily ADD}}") shouldBe "\\ttfamily ADD"
    }
    "braces stay braces, and an active character stays itself" in {
      value("\\set x {\\detokenize{\\bold{a}~b}}") shouldBe "\\bold{a}~b"
    }
    "an undefined command is not an error, because nothing is run" in {
      value("\\set x {\\detokenize{\\nosuchthing x}}") shouldBe "\\nosuchthing x"
    }
    "a macro parameter carries the tokens it was given" in {
      value("\\def f t {\\detokenize{\\t}}\\set x {\\f{\\italic{y}!z}}") shouldBe "\\italic{y}!z"
    }
    "an empty argument is the empty string" in {
      value("\\set x {\\detokenize{}}") shouldBe ""
    }
  }

  "the case and whitespace functions yield a value, not only text" - {
    "\\upcase in expression position" in { value("\\set x {\\upcase{ab}}") shouldBe "AB" }
    "\\downcase in expression position" in { value("\\set x {\\downcase{AB}}") shouldBe "ab" }
    "\\trim in expression position" in { value("\\set x {\\trim{  ab  }}") shouldBe "ab" }

    "a comparison sees the converted string" in {
      value("\\set x {\\= {\\downcase{Q}} {q}}") shouldBe "true"
    }

    "the text they write where they stand is unchanged" in {
      run("\\upcase{ab}\\downcase{AB}\\trim{ c }").result shouldBe "ABabc"
    }
  }

  "a literal argument to a string function is its characters, not the number they parse as" - {
    // The case that found this: a move list is split into words before anything looks at it, and a line of one
    // move is a single text token. Read as a value, "1.e4" is 10000.
    "\\words of a lone move" in {
      run("\\for\\w{\\words{1.e4}}{[\\w]}").result shouldBe "[1.e4]"
    }
    "\\words through a verbatim parameter" in {
      run("\\def g <m> {\\for\\w{\\words{\\m}}{[\\w]}}\\g{1.e4}").result shouldBe "[1.e4]"
    }
    "\\size counts the characters written" in {
      value("\\set x {\\size{1.e4}}") shouldBe "4"
      value("\\set x {\\size{007}}") shouldBe "3"
    }
    "\\cat joins what was written" in {
      value("\\set x {\\cat{1.e4}{!}}") shouldBe "1.e4!"
    }
    "\\upcase keeps a leading zero" in {
      value("\\set x {\\upcase{007a}}") shouldBe "007A"
    }

    // Only a run of literal characters is protected. A variable, a nested call and a sequence are values and
    // still arrive as values, so \size of a sequence is its length rather than the length of its display.
    "a variable's value still arrives as a value" in {
      value("\\set n {\\calc{2 + 3}}\\set x {\\size{\\seq{a b c}}}") shouldBe "3"
      value("\\set n {12.50}\\set x {\\cat{\\n}{}}") shouldBe "12.5"
    }
  }

  "a command that stands for a fixed string contributes that string to every string function" - {
    "\\upcase keeps \\textendash where it stands, and the space after the command" in {
      run("\\upcase{a\\textendash b}").result shouldBe "A– B"
      value("\\set x {\\upcase{x\\textendash y}}") shouldBe "X– Y"
    }
    "\\upcase keeps \\textemdash and the space after it" in {
      value("\\set x {\\upcase{a\\textemdash b}}") shouldBe "A— B"
    }
    "\\downcase keeps it too, with the space kept" in {
      value("\\set x {\\downcase{A\\textendash B}}") shouldBe "a– b"
    }
    "\\size counts it and the space kept after it" in { value("\\set x {\\size{a\\textendash b}}") shouldBe "4" }
    "\\cat joins it, the space after it kept" in { value("\\set x {\\cat{a\\S b}{!}}") shouldBe "a§ b!" }
    "a literal at the start and at the end of the argument, the space after it kept" in {
      value("\\set x {\\upcase{\\textendash a}}") shouldBe "– A"
      value("\\set x {\\upcase{a\\textendash}}") shouldBe "A–"
      value("\\set x {\\upcase{\\textendash}}") shouldBe "–"
    }
    "adjacent literals, the space after the last kept" in {
      value("\\set x {\\upcase{a\\textendash\\textemdash b}}") shouldBe "A–— B"
    }
    "escaped specials and symbols, the space after \\S kept" in {
      value("\\set x {\\upcase{a\\&b\\%c\\$d\\#e\\S f}}") shouldBe "A&B%C$D#E§ F"
    }
    "a literal inside a nested group, the space after it kept" in {
      value("\\set x {\\upcase{a{b\\textendash c}d}}") shouldBe "AB– CD"
    }
    "a literal produced by a macro, the space after the macro kept" in {
      value("\\def d {\\textendash}\\set x {\\upcase{a\\d b}}") shouldBe "A– B"
    }
    "a value holding a literal, typeset later, keeps the space" in {
      run("\\set v {a\\textendash b}\\upcase{\\v}").result shouldBe "A– B"
    }
    "a variable named like a literal command wins" in {
      value("\\set S {q}\\set x {\\upcase{a\\S b}}") shouldBe "AQ B"
    }
    "a parameterless macro at the head, middle and tail of the argument" in {
      value("\\def d {\\textendash}\\set x {\\upcase{\\d b}}") shouldBe "– B"
      value("\\def d {\\textendash}\\set x {\\upcase{a\\d b}}") shouldBe "A– B"
      value("\\def d {\\textendash}\\set x {\\upcase{ab\\d}}") shouldBe "AB–"
      value("\\def d {\\textendash}\\set x {\\upcase{\\d}}") shouldBe "–"
    }
    "a head macro whose body holds a group keeps the space after it" in {
      value("\\def d {{q\\textendash}}\\set x {\\upcase{\\d b}}") shouldBe "Q– B"
    }
    "a head macro followed by digits keeps them as written, and the space before them" in {
      value("\\def d {a}\\set x {\\upcase{\\d 1.e4}}") shouldBe "A 1.E4"
    }
    "the form with an empty group after the command gives no space" in {
      value("\\set x {\\upcase{a\\textendash{}b}}") shouldBe "A–B"
      value("\\def d {\\textendash}\\set x {\\upcase{a\\d{}b}}") shouldBe "A–B"
      value("\\def d {\\textendash}\\set x {\\upcase{\\d{}b}}") shouldBe "–B"
    }
    "a head macro that sets a variable still evaluates" in {
      value("\\def n {\\calc{2 + 3}}\\set x {\\n}") shouldBe "5"
    }
  }

  "mode-sensitive text commands are their character in a value" - {
    def typeset(src: String): String =
      val t       = new io.github.edadma.texish.HeadlessTypesetter
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      proc.process(src)
      Value.display(handler.get("x"))

    "\\ldots, the space after it kept" in {
      typeset("\\set x {\\upcase{a\\ldots b}}") shouldBe "A… B"
      typeset("\\set x {\\size{\\ldots}}") shouldBe "1"
    }
    "\\dots, the space after it kept" in { typeset("\\set x {\\upcase{a\\dots b}}") shouldBe "A… B" }
    "\\textendash under the typesetting handler keeps the space after it" in {
      typeset("\\set x {\\downcase{A\\textendash B}}") shouldBe "a– b"
    }
  }

  "a value's text is what typesetting sets, modulo case" - {
    def typeset(src: String): String =
      val t       = new io.github.edadma.texish.HeadlessTypesetter
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      proc.process(src)
      Value.display(handler.get("x"))

    // The text a paragraph sets for `src`: its glyphs, with each space box as one space.
    def setText(src: String): String =
      def chars(b: io.github.edadma.texish.Box): List[String] = b match
        case c: io.github.edadma.texish.CharBox => List(c.text)
        case h: io.github.edadma.texish.HBox    => h.boxes.toList.flatMap(chars)
        case v: io.github.edadma.texish.VBox    => v.boxes.toList.flatMap(chars)
        case _: io.github.edadma.texish.SpaceBox => List(" ")
        case _                                   => Nil
      val t       = new io.github.edadma.texish.HeadlessTypesetter
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      Console.withOut(new java.io.ByteArrayOutputStream) {
        proc.process("\\noindent " + src)
        t.paragraph()
      }
      t.mode.asInstanceOf[io.github.edadma.texish.Builder].list.flatMap(chars).mkString.trim

    val setup = "\\def d {+}"

    for cmd <- Seq("\\textendash", "\\S", "\\&", "\\ldots", "\\d") do
      s"X$cmd Y: the value is the typeset text, space kept" in {
        val typeset_ = setText(s"$setup x$cmd y")
        typeset_ should include(" ")
        typeset(s"$setup\\set x {\\upcase{x$cmd y}}").toLowerCase shouldBe typeset_.toLowerCase
      }
      s"X$cmd{}Y: the value is the typeset text, no space" in {
        val typeset_ = setText(s"$setup x$cmd{}y")
        typeset_ should not include " "
        typeset(s"$setup\\set x {\\upcase{x$cmd{}y}}").toLowerCase shouldBe typeset_.toLowerCase
      }

    for cmd <- Seq("\\textendash", "\\S", "\\&", "\\ldots", "\\d") do
      s"${cmd}Y at the head: the value is the typeset text, space kept" in {
        val typeset_ = setText(s"$setup $cmd y")
        typeset(s"$setup\\set x {\\upcase{$cmd y}}").toLowerCase shouldBe typeset_.toLowerCase
      }
  }

  "an unknown command in a value is an error, as in a document" - {
    def typesetError(src: String): String =
      val t       = new io.github.edadma.texish.HeadlessTypesetter
      val handler = new TypesetterHandler(t)
      val proc    = new Processor(handler)
      registerTypesettingPrimitives(proc, handler)
      (the[io.github.edadma.texish.TexishException] thrownBy proc.process(src)).getMessage

    "inside a string function's argument" in {
      typesetError("\\set x {\\upcase{a\\nosuchcommand b}}") should include("Unknown command: \\nosuchcommand")
    }
    "at the head of the argument" in {
      typesetError("\\set x {\\upcase{\\nosuchcommand b}}") should include("Unknown command: \\nosuchcommand")
    }
    "typeset directly" in {
      typesetError("\\upcase{a\\nosuchcommand b}") should include("Unknown command: \\nosuchcommand")
    }
  }
