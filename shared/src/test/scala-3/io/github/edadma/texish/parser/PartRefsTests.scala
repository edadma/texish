package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** Parts in the `book` package are cross-referenceable and listed in the contents: a `\label` after `\part` captures
  * the roman numeral, `\autoref` reads "Part II", `\nameref` the part title, `\pageref` the part's own page.
  */
class PartRefsTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn = new ArrayBuffer[String]
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += text

  /** The whole document run to a fixed point over one reference table; the final pass's drawn text, space-joined. */
  private def run(src: String): String =
    var out = ""

    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new Recording } { case t: Recording =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        t.document = new DocumentMode(t)
        proc.process("\\use{book}\n\\frontmatter\n\\contents\n\\mainmatter\n" + src + "\n")
        t.end()
        // a linked reference draws as a run of its own, so close the space the join puts inside its brackets
        out = t.drawn.mkString(" ").replace("[ ", "[").replace(" ]", "]")
      }
    }

    out

  private val doc =
    "\\part{Getting Started}\\label{part:start}\n\\chapter{First}\\label{ch:first}\n" +
      "R:[\\ref{part:data}] A:[\\autoref{part:data}] N:[\\nameref{part:data}] P:[\\pageref{part:data}]\n" +
      "\\part{Data}\\label{part:data}\n\\chapter{Lists}\n" +
      "B:[\\autoref{part:start}] C:[\\autoref{ch:first}] D:[\\nameref{ch:first}]\n"

  "a forward reference to a part prints its roman numeral, kind and title" in {
    val out = run(doc)
    out should include("[II]")
    out should include("[Part II]")
    out should include("[Data]")
  }

  "\\pageref of a part is the part's own page" in {
    // the part pages are 1 (Getting Started), 3 (First's page is 3); Data is on page 5
    run(doc) should include("[5]")
  }

  "a backward reference to a part, and labels on chapters after a part, still work" in {
    val out = run(doc)
    out should include("[Part I]")
    out should include("[Chapter 1]")
    out should include("[First]")
  }

  "the contents list each numbered part" in {
    val out = run(doc)
    out should include("Part I")
    out should include("Getting Started")
    out should include("Part II")
  }

  "a starred part is not listed in the contents and does not step the counter" in {
    val out = run("\\part*{Interlude}\n\\chapter{One}\n\\part{Real}\\label{p}\n\\chapter{Two}\nP:[\\ref{p}]")
    out should include("[I]")
    out.split(" Interlude").length shouldBe 2 // appears once: on its page, not in the contents
  }
