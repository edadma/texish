package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** `\autoref` ties its kind word to its number, as LaTeX's `Chapter~\ref{…}`, and never hyphenates the word;
  * `\autopageref` does the same for "page 84". Hyphenation goes only between two letters, and `uchyph 0` keeps it
  * off words that begin with a capital, as TeX's `\uchyph`.
  */
class AutorefTieTests extends AnyFreeSpec with Matchers:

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
        t.document = new DocumentMode(t)
        proc.process(src + "\n")
        t.end()
        out = t.drawn.toSeq
      }
    }
    out

  private def y(ds: Seq[(String, Double, Double)], word: String): Seq[Double] = ds.collect { case (`word`, _, y) => y }

  /** Chapter 4 on page 84 to refer to, and a narrow paragraph that refers to it many times, at every offset. */
  private def refs(prefix: String, ref: String): Seq[(String, Double, Double)] =
    draw(
      "\\use{document}\n\\newlabel{ch:d}{4}{Chapter}{Dee}{84}\n" +
        s"\\parbox{70pt}{$prefix ${(1 to 12).map(i => ("x" * (i % 5 + 1)) + " " + ref).mkString(" ")} end.}\n",
    )

  "\\autoref keeps its kind word and number on one line, wherever the line ends" in {
    val ds       = refs("See", "\\autoref{ch:d},")
    val chapters = y(ds, "Chapter")
    chapters.size shouldBe 12
    chapters shouldBe ds.collect { case (w, _, y) if w.startsWith("4") => y }
  }

  "\\autoref never hyphenates its kind word" in {
    val ds = refs("See", "\\autoref{ch:d},")
    ds.map(_._1).filter(_.startsWith("Chap")).distinct shouldBe Seq("Chapter")
  }

  "\\autopageref ties page to its folio" in {
    val ds    = refs("On", "\\autopageref{ch:d},")
    val pages = y(ds, "page")
    pages.size shouldBe 12
    ds.collect { case (w, _, y) if w.startsWith("84") => y } shouldBe pages
  }

  "\\autopageref takes its word from pagename" in {
    val ds = draw("\\use{book}\n\\set pagename {p.}\n\\mainmatter\n\\chapter{A}\\label{a}\nSee \\autopageref{a}.\n")
    ds.map(_._1) should contain("p.")
  }

  "\\autoref of a label with no kind is a plain \\ref" in {
    val ds = draw("\\use{document}\n\\set currentlabel {7}\\label{k}See \\autoref{k}.\n")
    ds.map(_._1).mkString(" ") should include("7")
  }

  "a hyphen is offered only between two letters" in {
    val t = new HeadlessTypesetter
    for word <- Seq("standard input", "Chapter 29", "computation2", "re-examination") do
      t.hyphenate(word).foreach { points =>
        for (before, _) <- points do
          val at = before.length - 1
          withClue(s"$word at $at: ") {
            word.charAt(at - 1).isLetter shouldBe true
            word.charAt(at).isLetter shouldBe true
          }
      }
  }

  "uchyph 0 keeps hyphenation off a capitalised word; lower-case words still hyphenate" in {
    val t = new HeadlessTypesetter
    t.hyphenate("Encyclopedia").map(_.toList).getOrElse(Nil) should not be empty // TeX's default, \uchyph 1
    t.set("uchyph", Value.Num(0))
    t.hyphenate("Encyclopedia") shouldBe None
    t.hyphenate("encyclopedia").map(_.toList).getOrElse(Nil) should not be empty
  }
