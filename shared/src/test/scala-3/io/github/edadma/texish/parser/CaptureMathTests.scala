package io.github.edadma.texish.parser

import io.github.edadma.texish.HeadlessTypesetter
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** A formula met while text is being captured — a caption's or heading's text, filed for `\nameref` and the contents
  * lists — is captured as its `$…$` source and sets nothing on the page.
  *
  * Before 0.34.8 it was entered as math: its characters went to the capture, but each box a math command builds itself
  * went to the typesetter, and the formula was set wherever the capture ran. A float's caption is captured twice, so
  * `\table{\caption{… $\sqrt{2}$ …}}` drew two stray root signs at the top of the float, and the contents entry and
  * `\nameref` read "2". These count what is actually drawn.
  */
class CaptureMathTests extends AnyFreeSpec with Matchers:

  private val Surd = 0x221a // the stub's glyph index is the codepoint

  private class Recording extends HeadlessTypesetter:
    val glyphs = ArrayBuffer[(Int, Double, Double)]()
    val words  = ArrayBuffer[(String, Double, Double)]()
    override def drawGlyph(font: RenderFont, glyph: Int, x: Double, y: Double): Unit = glyphs += ((glyph, x, y))
    override def drawString(text: String, x: Double, y: Double): Unit                = words += ((text, x, y))

  private def run(src: String): (Recording, Processor) =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process(src)
      t.end()
    }
    (t, proc)

  private def surds(t: Recording) = t.glyphs.filter(_._1 == Surd).toList

  "a radical in a float's caption is drawn once, on the caption's line, and nowhere else" in {
    val (t, _) = run(
      "\\use{document}\nText before.\n\n\\table[htb]{\n  \\caption{Heron's method for $\\sqrt{2}$, starting at 1.}\\label{tab:x}\n}\n\nText after.\n",
    )
    val drawn = surds(t)
    drawn.length shouldBe 1
    val (_, _, y) = drawn.head
    val captionY  = t.words.find(_._1.startsWith("Table")).get._3
    y shouldBe captionY +- 12.0 // with the caption, not at the top of the float
  }

  "\\sqrt2 without braces, and fractions and scripts, in a caption leak nothing either" in {
    val (t, _) = run(
      "\\use{document}\nText before.\n\n\\table[htb]{\\caption{Root $\\sqrt2$, half $\\frac12$, square $x_1^2$.}}\n\nAfter.\n",
    )
    surds(t).length shouldBe 1
    // nothing drawn on the line of "Text before." but its own words: the stray boxes landed at the left margin there
    val beforeY = t.words.find(_._1.startsWith("Text")).get._3
    t.glyphs.filter(g => math.abs(g._3 - beforeY) < 6) shouldBe empty
  }

  "a captured value keeps a formula as its source, and setting it draws nothing" in {
    val (t, proc) = run("\\use{document}\nText.\n\n\\global\\set foo {A $\\sqrt{2}$ and $\\frac{1}{2}$ B}\n\nAfter.\n")
    proc.handler.get("foo") shouldBe Value.Text("A $\\sqrt{2}$ and $\\frac{1}{2}$ B")
    surds(t) shouldBe empty
  }

  "the contents entry keeps the formula, so the list of tables sets it" in {
    val (t, _) = run("\\use{document}\n\\table{\\caption{Heron's $\\sqrt{2}$ method}}\n\nAfter.\n")
    t.references.commit()
    t.references.list("lot").map(_.title) shouldBe Vector("Heron's $\\sqrt{2}$ method")
  }

  "a heading's formula may hold a symbol that is no primitive (it used to be read outside math, an error)" in {
    val (t, _) = run("\\use{document}\n\\section{Area $\\pi r^2$}\nText.\n")
    t.references.commit()
    t.references.list("toc").map(_.title) shouldBe Vector("Area $\\pi r^2$")
  }

  "a running head sets the formula in the chapter's title, and the outline reads it as plain text" in {
    val (t, _) = run("\\use{book}\n\\mainmatter\n\\chapter{Roots of $\\sqrt{2}$}\nText.\n\\newpage\nMore.\n")
    t.words.map(_._1).mkString(" ") should not include "$"
    surds(t).length shouldBe 2 // the chapter heading, and the running head over "More."
    io.github.edadma.texish.AnchorBox.plainTitle("Roots of $\\sqrt{2}$ and $x^2$") shouldBe "Roots of 2 and x2"
  }

  "\\nameref sets a formula in the title as math" in {
    val (t, _) =
      run("\\use{document}\n\\newlabel{tab:h}{1}{Table}{Heron's $\\sqrt{2}$ method}{1}\nSee \\nameref{tab:h}.\n")
    surds(t).length shouldBe 1
    t.words.map(_._1).mkString(" ") should (include("Heron") and include("method") and not include "$")
  }
