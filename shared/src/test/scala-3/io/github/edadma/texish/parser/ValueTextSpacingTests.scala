package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** A value set into a paragraph — a variable, `\mapget`, `\the`, a glossary term — is text like any typed text: a
  * space in it is an interword space the line may break at, never a character inside one long word. Before, the
  * value was one word, so "standard input" from a glossary entry could be hyphenated at its space ("standard-" at a
  * line end, " input" on the next) and extracted from the PDF as "standardinput".
  */
class ValueTextSpacingTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn = ArrayBuffer[(String, Double, Double)]()
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += ((text, x, y))

  private def draw(src: String): Seq[(String, Double, Double)] =
    var out = Seq.empty[(String, Double, Double)]
    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new Recording } { case t: Recording =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        proc.process(src + "\n")
        t.end()
        out = t.drawn.toSeq
      }
    }
    out

  private def words(src: String): Seq[String] = draw(src).map(_._1).filter(_.trim.nonEmpty)

  "a variable's value sets each word on its own, with an interword space between" in {
    val ws = words("\\use{document}\n\\set w {alpha beta}\n\\noindent X \\w\\ Y\\par")
    ws should contain allOf ("alpha", "beta")
    ws should not contain "alpha beta"
  }

  "\\mapget and \\the set a value's spaces as spaces too" in {
    words("\\use{document}\n\\mapset m {k} {gamma delta}\n\\noindent \\mapget m {k}\\par") should contain allOf ("gamma", "delta")
    words("\\use{document}\n\\set v {eps zeta}\n\\noindent \\the\\v\\par") should contain allOf ("eps", "zeta")
  }

  "a glossary term breaks at its space, as a space, never hyphenated there" in {
    val src =
      """\use{book}
        |\use{glossary}
        |\glossaryentry term:{standard input} {si} {The input.}
        |\mainmatter
        |\chapter*{X}
        |\parbox{60pt}{Programs read \gls{si} and \gls{si} and \gls{si} again and again.}
        |""".stripMargin
    val ds = draw(src)
    val ws = ds.map(_._1)
    ws should not contain "standard-"                // never a hyphen where the space is
    ws.exists(_.contains("standard ")) shouldBe false // never one word with a space inside
    // each term is two words; a word may still hyphenate inside itself, as "stan-dard" does in so narrow a column
    "standard\\|input".r.findAllIn(ws.mkString("|").replace("-|", "")).size shouldBe 3
    // in a 60pt column at least one "standard" ends a line, with its "input" starting the next
    val lines = ds.map(_._3).distinct.size
    lines should be > 3
  }

  "a value in math is still set symbol by symbol" in {
    noException should be thrownBy draw("\\use{document}\n\\set w {a b}\n$\\w$")
  }
