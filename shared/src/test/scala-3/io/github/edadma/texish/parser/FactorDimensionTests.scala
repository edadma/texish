package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Box, HBox, HSpaceBox, HeadlessTypesetter, TexishException, Typesetter, VSpaceBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** TeX's `<factor><dimen>`: a number written directly before a length is that multiple of it, wherever a
  * dimension is read. The HeadlessTypesetter gives every character a width of 6, so box dimensions are exact.
  */
class FactorDimensionTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val added = ArrayBuffer[Box]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)

  private def run(src: String): (Capture, Processor) =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)
    (t, proc)

  private def num(proc: Processor, name: String): Double = points(proc.handler.get(name)).get

  "\\hsize 0.48\\hsize assigns a fraction of the current hsize" in {
    val (_, p) = run("\\hsize 200pt \\hsize 0.48\\hsize")
    num(p, "hsize") shouldBe (96.0 +- 1e-6)
  }

  "a factor with no leading digit (.5\\hsize)" in {
    val (_, p) = run("\\hsize 200pt \\parindent .5\\hsize")
    num(p, "parindent") shouldBe (100.0 +- 1e-6)
  }

  "an integer factor (2\\parindent)" in {
    val (_, p) = run("\\parindent 10pt \\hoffset 2\\parindent")
    num(p, "hoffset") shouldBe (20.0 +- 1e-6)
  }

  "a negative factor" in {
    val (_, p) = run("\\hsize 200pt \\hoffset -0.25\\hsize")
    num(p, "hoffset") shouldBe (-50.0 +- 1e-6)
  }

  "the factor of a glue parameter is its natural width" in {
    val (_, p) = run("\\baselineskip 12pt plus 2pt \\parindent -1.5\\baselineskip")
    num(p, "parindent") shouldBe (-18.0 +- 1e-6)
  }

  "the factor of a box dimension (\\wd, \\ht, \\dp)" in {
    val (_, p) = run("\\setbox a \\hbox{ABCD} \\hsize .5\\wd a \\parindent 2\\ht a \\hoffset 3\\dp a")
    num(p, "hsize") shouldBe (12.0 +- 1e-6)
    num(p, "parindent") shouldBe (16.0 +- 1e-6)
    num(p, "hoffset") shouldBe (6.0 +- 1e-6)
  }

  "the factor of a user length" in {
    val (_, p) = run("\\newlength w \\setlength w 30pt \\hsize 0.5\\w")
    num(p, "hsize") shouldBe (15.0 +- 1e-6)
  }

  "\\setlength takes a factor" in {
    val (_, p) = run("\\hsize 200pt \\newlength w \\setlength w 0.25\\hsize")
    num(p, "w") shouldBe (50.0 +- 1e-6)
  }

  "inside a group the factor uses the value current there" in {
    val (_, p) = run("\\hsize 200pt {\\hsize 100pt \\parindent 0.5\\hsize} \\hoffset 0.5\\hsize")
    num(p, "hoffset") shouldBe (100.0 +- 1e-6)
  }

  "a braced factor" in {
    val (_, p) = run("\\hsize 200pt \\parindent {0.1\\hsize}")
    num(p, "parindent") shouldBe (20.0 +- 1e-6)
  }

  "\\hbox to: takes a factor" in {
    val (t, _) = run("\\hsize 200pt \\hbox to:0.5\\hsize{A\\hfil}")
    t.added.last shouldBe a[HBox]
    t.added.last.width shouldBe (100.0 +- 1e-6)
  }

  "\\kern takes a factor" in {
    val (t, _) = run("\\parindent 10pt \\kern 3\\parindent")
    t.added.last shouldBe a[VSpaceBox]
    t.added.last.height shouldBe (30.0 +- 1e-6)
  }

  "\\hskip takes a factor, with glue stretch after it" in {
    val (t, _) = run("\\hsize 100pt \\hskip 0.5\\hsize plus 1fil")
    t.added.last.width shouldBe (50.0 +- 1e-6)
  }

  "\\vskip takes a factor" in {
    val (t, _) = run("\\vsize 100pt \\vskip 0.2\\vsize")
    t.added.last.height shouldBe (20.0 +- 1e-6)
  }

  "\\hrule height: and width: take a factor" in {
    val (t, _) = run("\\hsize 100pt \\hrule height:0.01\\hsize width:0.5\\hsize")
    t.added.last.width shouldBe (50.0 +- 1e-6)
    t.added.last.height shouldBe (1.0 +- 1e-6)
  }

  "\\raise takes a factor" in {
    val (t, _) = run("\\parindent 10pt \\raise 2\\parindent \\hbox{A}")
    t.added.last.asInstanceOf[io.github.edadma.texish.ShiftBox].shift shouldBe (-20.0 +- 1e-6)
  }

  "a number followed by a unit still works" in {
    val (_, p) = run("\\hsize 3pt \\parindent 0.5in")
    num(p, "hsize") shouldBe (3.0 +- 1e-6)
    num(p, "parindent") shouldBe (36.0 +- 1e-6)
  }

  "a bare \\hsize \\vsize still works" in {
    val (_, p) = run("\\vsize 80pt \\hsize \\vsize")
    num(p, "hsize") shouldBe (80.0 +- 1e-6)
  }

  "a number before a control sequence that is no quantity stays a number" in {
    val (_, p) = run("\\hangafter 2\\par")
    num(p, "hangafter") shouldBe 2.0
  }

  "a factor before an undefined name is an error" in {
    val e = intercept[TexishException](run("\\hsize 0.5\\nosuch"))
    e.getMessage should include("\\nosuch is not defined")
  }

  "a factor before an integer (\\pageno) is an error: it is not a length" in {
    val e = intercept[TexishException](run("\\set pageno {3} \\hsize 0.5\\pageno"))
    e.getMessage should include("\\pageno is a number, not a length")
  }

  "an integer assignment followed by a length assignment takes no factor" in {
    val (_, p) = run("\\hsize 200pt \\pretolerance=-1 \\hsize 100pt")
    num(p, "pretolerance") shouldBe -1.0
    num(p, "hsize") shouldBe 100.0
  }

  "\\hangafter followed by a length parameter takes no factor" in {
    val (_, p) = run("\\hsize 200pt \\hangafter 2 \\hsize 100pt")
    num(p, "hangafter") shouldBe 2.0
  }

  "a variable named like a primitive does not shadow it: a number ending a \\vtop in an alignment cell" in {
    val (t, _) = run(
      "\\set cr {283}\n\\setbox s \\vbox{\\halign{#&#\\cr\na&\\vtop{\\hsize 3in\\hbox{ADD}\\vskip 3pt\\hrule height:2}\\cr}}\n\\box s",
    )
    t.added.nonEmpty shouldBe true
  }

  "\\kern 2\\par takes \\par as a command though \\par is also a variable" in {
    val (t, _) = run("\\set par {283}\n\\kern 2\\par")
    t.added.collectFirst { case b: VSpaceBox => b }.get.height shouldBe (2.0 +- 1e-6)
  }

  "a variable shadowing \\par does not take the factor" in {
    val (_, p) = run("\\set par {5} \\hangafter 2\\par")
    num(p, "hangafter") shouldBe 2.0
  }

  "a length variable named like a primitive (\\hfil) does not take the factor" in {
    val (_, p) = run("\\newlength hfil \\setlength hfil 30pt \\hangafter 2\\hfil")
    num(p, "hangafter") shouldBe 2.0
  }

  "a \\def macro wins over a same-named length variable" in {
    val (_, p) = run("\\newlength w \\setlength w 30pt \\def w {} \\hangafter 2\\w")
    num(p, "hangafter") shouldBe 2.0
  }

  "a number at the end of a group does not reach past the brace" in {
    val (t, _) = run("\\hsize 100pt \\vbox{\\hrule height:2}x")
    t.added.nonEmpty shouldBe true
  }

  "a number ending a group is not scaled by a length after the group" in {
    val (t, _) = run("\\hsize 100pt \\setbox a \\vbox{\\hrule height:2}\\hsize 50pt \\kern \\ht a")
    t.added.last.height shouldBe (2.0 +- 1e-6)
  }

  "a number before & in an alignment cell stays a number" in {
    val (t, _) = run("\\set cr {283}\\setbox s \\vbox{\\halign{#&#\\cr\\hbox{x}\\kern 2&b\\cr}}\\box s")
    t.added.nonEmpty shouldBe true
  }

  "a number at the end of a macro body is not scaled by what follows the call" in {
    val (t, _) = run("\\hsize 100pt \\def k {\\kern 2}\\k\\hsize 50pt")
    t.added.collectFirst { case b: VSpaceBox => b }.get.height shouldBe (2.0 +- 1e-6)
    num(run("\\hsize 100pt \\def k {\\kern 2}\\k\\hsize 50pt")._2, "hsize") shouldBe 50.0
  }

  "the braced form still scales" in {
    val (_, p) = run("\\hsize 200pt \\set cr {283} \\parindent {0.1\\hsize}")
    num(p, "parindent") shouldBe (20.0 +- 1e-6)
  }

  "spaces after a number that takes no factor are left in the text" in {
    val (t, _) = run("\\hangafter 2 \\hsize 100pt")
    t.added.isEmpty shouldBe true
  }
