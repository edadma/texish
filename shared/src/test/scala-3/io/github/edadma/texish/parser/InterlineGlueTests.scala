package io.github.edadma.texish.parser

import io.github.edadma.texish.HeadlessTypesetter
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Where TeX's `\prevdepth` is -1000pt, no interline glue goes before the next box: after an `\hrule` (tex.web
  * §1056) and after `\nointerlineskip`. `\offinterlineskip` turns the glue off for a whole group (plain TeX's
  * `\lineskip0pt \lineskiplimit\maxdimen`). The HeadlessTypesetter gives each line ascent 8, descent 2; with
  * baselineskip 12 the glue between two lines is 12 - 2 - 8 = 2.
  */
class InterlineGlueTests extends AnyFreeSpec with Matchers:

  private def run(src: String): Processor =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\set baselineskip {12}" + src)
    proc

  /** The total height (height plus depth) of the vbox `\vbox{body}`. */
  private def total(body: String): Double =
    val proc = run(s"\\setbox r \\vbox{$body} \\set h {\\ht r} \\set d {\\dp r}")
    points(proc.handler.get("h")).get + points(proc.handler.get("d")).get

  private val eps = 1e-9

  "after an \\hrule" - {
    "the next box gets no interline glue (the 48K manual's repro: a zero-size box adds nothing)" in {
      val a = total("\\hbox{HEAD}\\vskip 3pt\\hrule height:0.6")
      val f = total("\\hbox{HEAD}\\vskip 3pt\\hrule height:0.6\\vbox to:0pt{}")
      a shouldBe 13.6 +- eps
      f shouldBe a +- eps
    }
    "a box sits directly under the rule" in {
      total("\\hbox{A}\\hrule\\hbox{B}") shouldBe 20.4 +- eps
    }
    "a \\kern after the rule does not bring the glue back" in {
      total("\\hbox{A}\\hrule\\kern 2pt\\hbox{B}") shouldBe 22.4 +- eps
    }
    "a \\vskip after the rule adds only itself" in {
      total("\\hbox{A}\\hrule\\vskip 3pt\\hbox{B}") shouldBe 23.4 +- eps
    }
    "a rule at the top of a vbox" in {
      total("\\hrule\\hbox{B}") shouldBe 10.4 +- eps
    }
    "the box after that one is glued to it as usual" in {
      total("\\hrule\\hbox{A}\\hbox{B}") shouldBe 22.4 +- eps
    }
    "two boxes with no rule between them still get their glue" in {
      total("\\hbox{A}\\hbox{B}") shouldBe 22.0 +- eps
    }
  }

  "in an \\halign" - {
    "rows get their interline glue" in {
      total("\\halign{#\\cr A\\cr B\\cr}") shouldBe 22.0 +- eps
    }
    "a row after \\noalign{\\hrule} sits directly under the rule" in {
      total("\\halign{#\\cr A\\cr\\noalign{\\hrule height:0.6}B\\cr}") shouldBe 20.6 +- eps
    }
    "a ruled header and body: rule, header, rule, body rows, rule" in {
      total("\\halign{#\\cr\\noalign{\\hrule}H\\cr\\noalign{\\hrule}A\\cr B\\cr\\noalign{\\hrule}}") shouldBe
        (0.4 + 10 + 0.4 + 10 + 2 + 10 + 0.4) +- eps
    }
    "\\nointerlineskip in \\noalign reaches the rows" in {
      total("\\halign{#\\cr A\\cr\\noalign{\\nointerlineskip}B\\cr}") shouldBe 20.0 +- eps
    }
  }

  "\\nointerlineskip" - {
    "suppresses the glue before the next box" in {
      total("\\hbox{A}\\nointerlineskip\\hbox{B}") shouldBe 20.0 +- eps
    }
    "only before the next box" in {
      total("\\hbox{A}\\nointerlineskip\\hbox{B}\\hbox{C}") shouldBe 32.0 +- eps
    }
    "survives glue between it and the box" in {
      total("\\hbox{A}\\nointerlineskip\\vskip 3pt\\hbox{B}") shouldBe 23.0 +- eps
    }
    "at the end of a vbox leaves the box's depth alone" in {
      val proc = run("\\setbox r \\vbox{\\hbox{A}\\nointerlineskip} \\set d {\\dp r}")
      points(proc.handler.get("d")).get shouldBe 2.0 +- eps
    }
    "in a line is an error" in {
      val e = the[Exception] thrownBy run("\\setbox r \\hbox{A\\nointerlineskip B}")
      e.getMessage should include("nointerlineskip")
    }
  }

  "\\offinterlineskip" - {
    "stacks every box with no glue" in {
      total("\\offinterlineskip\\hbox{A}\\hbox{B}\\hbox{C}") shouldBe 30.0 +- eps
    }
    "ends with its group" in {
      total("{\\offinterlineskip}\\hbox{A}\\hbox{B}") shouldBe 22.0 +- eps
    }
    "lets strutted \\halign rows meet" in {
      total("\\offinterlineskip\\halign{#\\cr A\\cr B\\cr}") shouldBe 20.0 +- eps
    }
    "leaves baselineskip, and so \\strut, alone" in {
      val proc = run("\\set b {\\baselineskip}\\offinterlineskip \\set c {\\baselineskip}")
      proc.handler.get("c") shouldBe proc.handler.get("b")
      proc.handler.get("b") should not be Value.Undefined
    }
  }
