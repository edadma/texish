package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Box, CharBox, HBox, HSpaceBox, HeadlessTypesetter, TexishException, Typesetter, VBox, VSpaceBox, VerticalBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Box registers: \setbox saves a typeset \hbox / \vbox under a name; \wd / \ht / \dp measure it; \box and \copy
  * place it (\box voids the register, \copy keeps it); \unhbox / \unvbox splice its contents into the list. The
  * HeadlessTypesetter gives every character a width of 6 and metrics ascent 8 / descent 2, so dimensions are exact.
  */
class BoxRegisterTests extends AnyFreeSpec with Matchers:

  /** A typesetter that records every box handed to `add`, in order. Boxes built inside an \hbox/\vbox builder
    * are added to that builder (and recorded too); the box that is finally *placed* in the outer list is the
    * last add of the operation under test.
    */
  private class Capture extends HeadlessTypesetter:
    val added = ArrayBuffer[Box]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)

  private def fixture(): (Capture, Processor) =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  "\\setbox saves a box that \\wd / \\ht / \\dp measure" in {
    val (_, proc) = fixture()
    proc.process("\\setbox a \\hbox{AB} \\set w {\\wd a} \\set h {\\ht a} \\set d {\\dp a}")
    proc.handler.get("a") shouldBe a[Value.Native]
    proc.handler.get("w") shouldBe Value.Dimen(12.0) // two chars × 6
    proc.handler.get("h") shouldBe Value.Dimen(8.0)  // ascent (height above the baseline)
    proc.handler.get("d") shouldBe Value.Dimen(2.0)  // descent (depth below the baseline)
  }

  "a \\vbox register measures the stacked metrics" in {
    val (_, proc) = fixture()
    proc.process("\\setbox v \\vbox{\\hbox{AB}} \\set w {\\wd v} \\set h {\\ht v} \\set d {\\dp v}")
    proc.handler.get("v") shouldBe a[Value.Native]
    proc.handler.get("w") shouldBe Value.Dimen(12.0)
    proc.handler.get("h") shouldBe Value.Dimen(8.0)
    proc.handler.get("d") shouldBe Value.Dimen(2.0)
  }

  "\\box places the saved box and empties the register" in {
    val (t, proc) = fixture()
    proc.process("\\setbox a \\hbox{AB} \\box a")
    t.added.last shouldBe a[HBox]
    proc.handler.get("a") shouldBe Value.Undefined
  }

  "\\copy places the saved box but keeps the register" in {
    val (t, proc) = fixture()
    proc.process("\\setbox a \\hbox{AB} \\copy a")
    t.added.last shouldBe a[HBox]
    proc.handler.get("a") shouldBe a[Value.Native]
  }

  "\\unhbox splices the box's contents, so the wrapping \\hbox never enters the list" in {
    val (t, proc) = fixture()
    proc.process("\\setbox a \\hbox{AB} \\unhbox a")
    t.added.last shouldBe a[CharBox]                          // the inner CharBox, spliced in
    t.added.exists(_.isInstanceOf[HBox]) shouldBe false       // the wrapper was unpacked, not placed
    proc.handler.get("a") shouldBe Value.Undefined
  }

  "\\unvbox splices a vbox's lines, so the wrapping \\vbox never enters the list" in {
    val (t, proc) = fixture()
    proc.process("\\setbox v \\vbox{\\hbox{AB}} \\unvbox v")
    t.added.last shouldBe a[HBox]                             // the line, spliced in
    t.added.exists(_.isInstanceOf[VBox]) shouldBe false
    proc.handler.get("v") shouldBe Value.Undefined
  }

  "a measured dimension feeds a dimension-consuming primitive (\\kern\\wd)" in {
    val (t, proc) = fixture()
    proc.process("\\setbox a \\hbox{ABCD} \\kern\\wd a")
    val space = t.added.last
    space shouldBe a[VSpaceBox] // on a vertical list \kern is vertical space
    space.height shouldBe 24.0 // four chars × 6
  }

  "\\hbox to:{\\wd ref} stretches a box to another box's width" in {
    val (t, proc) = fixture()
    proc.process("\\setbox a \\hbox{ABCD} \\hbox to:{\\wd a}{C\\hfil}")
    val placed = t.added.last
    placed shouldBe a[HBox]
    placed.width shouldBe 24.0
  }

  "a measured dimension, stored, can be used in \\calc" in {
    val (_, proc) = fixture()
    proc.process("\\setbox a \\hbox{ABCD} \\set w {\\wd a} \\set s {\\calc{w + 6}}")
    proc.handler.get("s") shouldBe Value.Num(30.0)
  }

  "\\vtop saves a vtop box that \\unvbox can splice" in {
    val (t, proc) = fixture()
    proc.process("\\setbox v \\vtop{\\hbox{AB}} \\unvbox v")
    t.added.last shouldBe a[HBox]                              // the line, spliced in
    t.added.exists(_.isInstanceOf[VerticalBox]) shouldBe false // the vtop wrapper was unpacked, not placed
    proc.handler.get("v") shouldBe Value.Undefined
  }

  "\\hbox spread: widens a box past its natural size" in {
    val (_, proc) = fixture()
    proc.process("\\setbox a \\hbox spread:18{C\\hfil} \\set w {\\wd a}")
    proc.handler.get("w") shouldBe Value.Dimen(24.0) // natural 6 (one char) + 18 of spread
  }

  "a box rejects both to: and spread:" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\hbox to:10 spread:5{x}")
  }

  "\\setbox without a following box is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\setbox a {plain text}")
  }

  "measuring an empty register is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\wd nosuchbox")
  }

  "measuring a non-box variable is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\set a {5} \\wd a")
  }

  "\\unhbox of a vbox register is an error" in {
    val (_, proc) = fixture()
    a[TexishException] should be thrownBy proc.process("\\setbox v \\vbox{\\hbox{AB}} \\unhbox v")
  }

  "\\isvoid is true for a register that was never set, and does not error" in {
    val (_, proc) = fixture()
    proc.process("\\set r {\\isvoid nosuchbox}")
    proc.handler.get("r") shouldBe Value.Bool(true)
  }

  "\\isvoid is false while the register holds a box" in {
    val (_, proc) = fixture()
    proc.process("\\setbox a \\hbox{AB} \\set r {\\isvoid a}")
    proc.handler.get("r") shouldBe Value.Bool(false)
  }

  "\\isvoid is true again once \\box has emptied the register" in {
    val (_, proc) = fixture()
    proc.process("\\setbox a \\hbox{AB} \\box a \\set r {\\isvoid a}")
    proc.handler.get("r") shouldBe Value.Bool(true)
  }

  "\\isvoid is true for a non-box variable (only a box is non-void)" in {
    val (_, proc) = fixture()
    proc.process("\\set a {5} \\set r {\\isvoid a}")
    proc.handler.get("r") shouldBe Value.Bool(true)
  }

  "a box built where output is being captured still holds its content" in {
    // A capture diverts text away from the typesetter, which is right for collecting what a body writes and
    // wrong for content going into a box: the register held an empty \hbox and \wd answered 0 — a silent wrong
    // width rather than an error. It bites wherever a macro measures something and is used as a value, since
    // reading a macro's value captures its output. Each character is 6 wide, so "AB" is 12.
    val (_, proc) = fixture()
    proc.process("\\def measure {\\setbox a \\hbox{AB}\\wd a}\\set w {\\measure}")
    proc.handler.get("w") shouldBe Value.Dimen(12)
  }

  "the measured box is the one a capture would have swallowed, not a leftover" in {
    val (_, proc) = fixture()
    proc.process("\\def measure t {\\setbox a \\hbox{\\t}\\wd a}\\set w {\\measure{ABCD}}")
    proc.handler.get("w") shouldBe Value.Dimen(24)
  }

  /** The text a source writes, read back through \error (which stops with its expanded argument as the message). */
  private def written(src: String): String =
    val (_, proc) = fixture()
    val e         = intercept[TexishException](proc.process("\\setbox a \\hbox{AB}" + src))
    e.getMessage

  "a box dimension in a text context is written, not dropped (\\message, \\error)" in {
    written("\\error{w=\\wd a}") should include("w=12pt")
    written("\\error{h=\\ht a}") should include("h=8pt")
    written("\\error{d=\\dp a}") should include("d=2pt")
  }

  "\\the accepts \\wd, \\ht and \\dp" in {
    written("\\error{w=\\the\\wd a h=\\the\\ht a d=\\the\\dp a}") should include("w=12pt h=8pt d=2pt")
    val (_, proc) = fixture()
    proc.process("\\setbox a \\hbox{AB} \\set w {\\the\\wd a}")
    proc.handler.get("w") shouldBe Value.Dimen(12.0)
  }

  "\\the of an unset box register is the \\wd error, not text" in {
    val (_, proc) = fixture()
    an[TexishException] should be thrownBy proc.process("\\the\\wd nobox")
  }

  "\\the of a name that is not a variable is an error naming it" in {
    val (_, proc) = fixture()
    val e         = intercept[TexishException](proc.process("\\the\\nosuchthing"))
    e.getMessage should include("nosuchthing")
    e.getMessage should not include "<undefined>"
  }

  "\\the of a variable still writes its value" in {
    val (_, proc) = fixture()
    val e         = intercept[TexishException](proc.process("\\set k {7}\\error{\\the\\k}"))
    e.getMessage should include("7")
  }

  "dimensions print rounded to five decimals with trailing zeros dropped" in {
    Value.display(Value.Dimen(22.500000000000004)) shouldBe "22.5pt"
    Value.display(Value.Dimen(22.5)) shouldBe "22.5pt"
    Value.display(Value.Dimen(10)) shouldBe "10pt"
    Value.display(Value.Dimen(1.0 / 3)) shouldBe "0.33333pt"
    Value.display(Value.Dimen(2.0 / 3)) shouldBe "0.66667pt"
    Value.display(Value.Dimen(-0.000001)) shouldBe "0pt"
    Value.display(Value.Dimen(-1.25)) shouldBe "-1.25pt"
    Value.display(Value.Dimen(0.1 + 0.2)) shouldBe "0.3pt"
    Value.display(Value.Dimen(1e7)) shouldBe "10000000pt"
  }

  "a glue's parts print rounded the same way" in {
    Value.display(Value.Glue(0.1 + 0.2, 1.0 / 3, 0, 0, 0)) shouldBe "0.3pt plus 0.33333pt"
  }
