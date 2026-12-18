package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** An unnumbered chapter — front or back matter, or starred — records its title for `\nameref`, so a label on it
  * names the chapter by title, before or after it, the way its `\pageref` already gave its page.
  */
class FrontMatterRefsTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn = new ArrayBuffer[String]
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += text

  /** The whole document run to a fixed point; the final pass's drawn text, space-joined. */
  private def run(src: String): String =
    var out = ""

    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new Recording } { case t: Recording =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        t.document = new DocumentMode(t)
        proc.process("\\use{book}\n" + src + "\n")
        t.end()
        out = t.drawn.mkString(" ").replace("[ ", "[").replace(" ]", "]")
      }
    }

    out

  "a forward \\nameref to an unnumbered front-matter chapter prints its title" in {
    val out = run(
      "\\frontmatter\n\\chapter{Preface}\nSee N:[\\nameref{ch:paths}] on P:[\\pageref{ch:paths}].\n" +
        "\\chapter{Reading Paths}\\label{ch:paths}\nText.\n\\mainmatter\n\\chapter{One}\nBody.\n",
    )
    out should include("[Reading Paths]")
    out should not include "??"
  }

  "a backward \\nameref to a front-matter chapter prints its title" in {
    val out = run("\\frontmatter\n\\chapter{Preface}\\label{ch:pre}\nText.\n\\mainmatter\n\\chapter{One}\nN:[\\nameref{ch:pre}]\n")
    out should include("[Preface]")
  }

  "a back-matter chapter after a numbered one names itself, not the numbered chapter before it" in {
    val out = run(
      "\\mainmatter\n\\chapter{One}\\label{ch:one}\nText.\n\\backmatter\n\\chapter{Notes}\\label{ch:notes}\n" +
        "A:[\\nameref{ch:notes}] B:[\\nameref{ch:one}]\n",
    )
    out should include("[Notes]")
    out should include("[One]")
  }

  "a starred chapter's label names it too" in {
    val out = run("\\mainmatter\n\\chapter*{Foreword}\\label{fw}\nN:[\\nameref{fw}]\n")
    out should include("[Foreword]")
  }
