package io.github.edadma.texish.parser

import io.github.edadma.texish.{HBox, HeadlessTypesetter, ShiftBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** How primitives scan their arguments, as TeX does: a box argument may come from a macro's expansion or a
  * register (TeXbook ch. 21, <box>); a quantity may carry signs before a variable or macro (TeXbook ch. 24,
  * <optional signs>); and `\seq` reads a `\def` macro's text just as a `\set` variable's. The HeadlessTypesetter
  * gives every character a width of 6, ascent 8 and descent 2.
  */
class ArgumentScanningTests extends AnyFreeSpec with Matchers:

  private def run(src: String): Processor =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)
    proc

  private def dim(proc: Processor, name: String): Double = points(proc.handler.get(name)).get

  /** The width of `\hbox{body}`. */
  private def width(prelude: String, body: String): Double =
    dim(run(s"$prelude\\setbox r \\hbox{$body} \\set w {\\wd r}"), "w")

  /** The shifts of the ShiftBoxes in `\hbox{body}`. */
  private def shifts(prelude: String, body: String): Seq[Double] =
    run(s"$prelude\\setbox r \\hbox{$body}").handler.get("r") match
      case Value.Native(h: HBox) => h.boxes.collect { case s: ShiftBox => s.shift }.toSeq
      case v                     => fail(s"not an hbox: $v")

  private def error(src: String): String = (the[Exception] thrownBy run(src)).getMessage

  private val eps = 1e-9

  "a box argument" - {
    "\\lower takes a box from a macro (the 48K manual's repro)" in {
      shifts("\\def b {\\hbox{X}}", "A\\lower 3pt\\b B") shouldBe Seq(3.0)
    }
    "\\raise takes a box from a macro" in {
      shifts("\\def b {\\hbox{X}}", "A\\raise 3pt\\b B") shouldBe Seq(-3.0)
    }
    "the macro may expand to another macro" in {
      shifts("\\def b {\\hbox{X}}\\def c {\\b}", "\\lower 3pt\\c") shouldBe Seq(3.0)
    }
    "\\setbox takes a box from a macro" in {
      dim(run("\\def b {\\hbox{XY}}\\setbox r \\b \\set w {\\wd r}"), "w") shouldBe 12.0 +- eps
    }
    "\\leaders takes its unit box from a macro" in {
      width("\\def b {\\hbox{.}}", "\\leaders\\b 30pt") shouldBe 30.0 +- eps
    }
    "\\lower takes a register's box through \\copy, keeping the register" in {
      val proc = run("\\setbox x \\hbox{X}\\setbox r \\hbox{\\lower 2pt\\copy x}")
      proc.handler.get("x") shouldBe a[Value.Native]
    }
    "\\lower takes a register's box through \\box, emptying the register" in {
      shifts("\\setbox x \\hbox{X}", "\\lower 2pt\\box x") shouldBe Seq(2.0)
      val proc = run("\\setbox x \\hbox{X}\\lower 2pt\\box x \\set v {\\isvoid x}")
      proc.handler.get("v") shouldBe Value.Bool(true)
    }
    "\\setbox copies a register through \\copy" in {
      dim(run("\\setbox x \\hbox{XYZ}\\setbox r \\copy x \\set w {\\wd r}"), "w") shouldBe 18.0 +- eps
    }
    "a macro that is not a box is still refused" in {
      error("\\def n {abc}\\setbox r \\hbox{\\lower 3pt\\n}") should include("expects a box")
    }
  }

  "a sign before a quantity" - {
    "\\kern-\\w with a \\set dimension (the 48K manual's repro)" in {
      width("\\set w {20pt}", "A\\kern-\\w B") shouldBe -8.0 +- eps
    }
    "\\kern-\\d with a \\def macro" in {
      width("\\def d {5pt}", "A\\kern-\\d B") shouldBe 7.0 +- eps
    }
    "\\kern\\d with a \\def macro, unsigned" in {
      width("\\def d {5pt}", "A\\kern\\d B") shouldBe 17.0 +- eps
    }
    "two minus signs cancel" in {
      width("\\set w {20pt}", "A\\kern--\\w B") shouldBe 32.0 +- eps
    }
    "a plus sign changes nothing" in {
      width("\\set w {20pt}", "A\\kern+\\w B") shouldBe 32.0 +- eps
    }
    "a space between the sign and the value" in {
      width("\\set w {20pt}", "A\\kern- \\w B") shouldBe -8.0 +- eps
    }
    "inside braces" in {
      width("\\set w {20pt}", "A\\kern{-\\w}B") shouldBe -8.0 +- eps
    }
    "a negative literal is unchanged" in {
      width("", "A\\kern-2pt B") shouldBe 10.0 +- eps
    }
    "\\hskip-\\w" in {
      width("\\set w {5pt}", "A\\hskip-\\w B") shouldBe 7.0 +- eps
    }
    "\\hskip-\\g negates glue" in {
      width("\\set g {5pt plus 2pt}", "A\\hskip-\\g B") shouldBe 7.0 +- eps
    }
    "\\vskip-\\w" in {
      val proc = run("\\set baselineskip {12}\\set w {5pt}\\setbox r \\vbox{\\hbox{A}\\vskip-\\w\\hbox{B}}" +
        "\\set h {\\ht r}\\set d {\\dp r}")
      dim(proc, "h") + dim(proc, "d") shouldBe 17.0 +- eps
    }
    "\\lower-\\w raises" in {
      shifts("\\set w {4pt}", "\\lower-\\w\\hbox{X}") shouldBe Seq(-4.0)
    }
    "\\raise-\\w lowers" in {
      shifts("\\set w {4pt}", "\\raise-\\w\\hbox{X}") shouldBe Seq(4.0)
    }
    "\\raisebox{-\\w}" in {
      val proc = run("\\set w {4pt}\\setbox r \\hbox{\\raisebox{-\\w}{X}}\\set d {\\dp r}")
      dim(proc, "d") shouldBe 6.0 +- eps
    }
    "to:-\\w" in {
      width("\\set w {-20pt}", "\\hbox to:-\\w {}") shouldBe 20.0 +- eps
    }
    "to: -\\w" in {
      width("\\set w {-20pt}", "\\hbox to: -\\w {}") shouldBe 20.0 +- eps
    }
    "\\addtolength{x}{-\\w}" in {
      dim(run("\\set w {3pt}\\newlength{x}\\setlength{x}{10pt}\\addtolength{x}{-\\w}\\set y {\\x}"), "y") shouldBe
        7.0 +- eps
    }
    "before something that is not a quantity is an error" in {
      error("\\set s {abc}\\kern-\\s") should include("sign")
    }
  }

  "\\seq of a \\def macro" - {
    def size(prelude: String, arg: String): Value =
      run(s"$prelude\\set n {\\size{\\seq{$arg}}}").handler.get("n")

    "splits its text into words (the 48K manual's repro)" in {
      size("\\def m {one two three}", "\\m") shouldBe Value.Num(3)
    }
    "as a \\set variable's does" in {
      size("\\set v {one two three}", "\\v") shouldBe Value.Num(3)
    }
    "through a macro that stands for a variable" in {
      size("\\set v {one two three}\\def m {\\v}", "\\m") shouldBe Value.Num(3)
    }
    "the items are the words" in {
      run("\\def m {one two three}\\set s {\\seq{\\m}}").handler.get("s") shouldBe
        Value.Seq(Vector(Value.Text("one"), Value.Text("two"), Value.Text("three")))
    }
    "a macro whose value is a number is one item" in {
      run("\\def m {5}\\set s {\\seq{\\m}}").handler.get("s") shouldBe Value.Seq(Vector(Value.Num(5)))
    }
  }
