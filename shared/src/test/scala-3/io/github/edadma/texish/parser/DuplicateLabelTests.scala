package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** A name given to two `\label`s that would print differently is warned of once per run, as LaTeX warns "Label
  * multiply defined"; a label that is only set twice alike — a caption measured and then set, a title replayed in a
  * contents list — is not.
  */
class DuplicateLabelTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn    = new ArrayBuffer[String]
    val warnings = new ArrayBuffer[String]
    warningSink = msg => warnings += msg
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += text

  /** The document run to a fixed point: the final pass's drawn text, space-joined, and the warnings it reported. */
  private def run(src: String, pkg: String = "document"): (String, Seq[String]) =
    var out      = ""
    var warnings = Seq.empty[String]

    Console.withOut(new java.io.ByteArrayOutputStream) {
      val last = Passes.untilStable() { () => new Recording } { case t: Recording =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        t.document = new DocumentMode(t)
        proc.process(s"\\use{$pkg}\n$src\n")
        t.end()
        out = t.drawn.mkString(" ").replace("[ ", "[").replace(" ]", "]")
      }
      // the kept pass releases its warnings only once the run is over
      warnings = last.asInstanceOf[Recording].warnings.toSeq
    }

    (out, warnings)

  private def labelWarnings(ws: Seq[String]) = ws.filter(_.contains("is defined more than once"))

  "two sections labelled alike are warned of once, and a reference prints the later" in {
    val (out, ws) = run("\\section{One}\\label{sec:a}\nText.\n\\section{Two}\\label{sec:a}\nSee [\\ref{sec:a}].\n")
    val dup       = labelWarnings(ws)
    dup should have size 1
    dup.head should include("label 'sec:a'")
    dup.head should include("first as '1' and again as '2'")
    out should include("[2]")
  }

  "a forward reference does not hide the duplicate" in {
    val (_, ws) = run("See \\ref{sec:a}.\n\\section{One}\\label{sec:a}\n\\section{Two}\\label{sec:a}\n")
    labelWarnings(ws) should have size 1
  }

  "distinct labels give no warning" in {
    val (out, ws) = run("\\section{One}\\label{sec:a}\n\\section{Two}\\label{sec:b}\n[\\ref{sec:a}] [\\ref{sec:b}]\n")
    labelWarnings(ws) shouldBe empty
    out should include("[1] [2]")
  }

  "two figures labelled alike are warned of" in {
    val (_, ws) = run("\\figure{\\caption{A}\\label{fig:a}}\nText.\n\\figure{\\caption{B}\\label{fig:a}}\nMore.\n")
    labelWarnings(ws) should have size 1
  }

  "a label inside a caption, which is measured before it is set, gives no warning" in {
    val (out, ws) = run("\\listoffigs\n\\figure{\\caption{A plot\\label{fig:a}}}\nSee [\\ref{fig:a}].\n")
    labelWarnings(ws) shouldBe empty
    out should include("[1]")
  }

  "a label after a caption, with the list of figures before it, gives no warning" in {
    val (_, ws) = run("\\listoffigs\n\\figure{\\caption{A plot}\\label{fig:a}}\nSee \\ref{fig:a}.\n")
    labelWarnings(ws) shouldBe empty
  }

  "a label inside a section title, replayed in the contents, gives no warning" in {
    val (out, ws) = run("\\contents\n\\section{Intro\\label{sec:i}}\nText.\n\\section{Next}\nSee [\\ref{sec:i}].\n")
    labelWarnings(ws) shouldBe empty
    out should include("[1]")
  }

  "a label in a section title, set before its number is current, still gives no warning" in {
    val (out, ws) = run("\\section{One}\n\\section{Two\\label{sec:t}}\nSee [\\ref{sec:t}].\n")
    labelWarnings(ws) shouldBe empty
    out should include("[2]")
  }

  "a macro handed the same label name twice is warned of; handed two names, it is not" in {
    val fig = "\\def fig n {\\figure{\\caption{F}\\label{\\n}}}\n"
    labelWarnings(run(fig + "\\fig{a}\nText.\n\\fig{a}\nMore.\n")._2) should have size 1
    labelWarnings(run(fig + "\\fig{a}\nText.\n\\fig{b}\nMore.\n")._2) shouldBe empty
  }

  "chapters labelled alike in a book are warned of" in {
    val (_, ws) = run("\\chapter{One}\\label{ch:x}\nA.\n\\chapter{Two}\\label{ch:x}\nB.\n", pkg = "book")
    labelWarnings(ws) should have size 1
  }
