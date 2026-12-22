package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** Inline code spans: a line break before `\mono{…}` (or `\bold{…}`) is a space in the text face around it, not in
  * the span's face; and `monofont` chooses the face `\mono` and `\ttfamily` set in, even under a text family with a
  * typewriter member of its own, so inline code can match the listings' JetBrains Mono.
  */
class MonoSpanTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn = ArrayBuffer[(String, Double, Double)]()
    val chars = ArrayBuffer[CharBox]()
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += ((text, x, y))
    override infix def add(box: Box): Typesetter =
      box match
        case c: CharBox => chars += c
        case _          =>
      super.add(box)

  /** The glue set just before the run `word` — this stub's characters are all one width, so the face a space came
    * from shows in its glue: a text face's stretches and shrinks, a monospace face's is rigid. */
  private def glueBefore(src: String, word: String): String =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process("\\use{document}\n" + src))
    val list = t.mode.asInstanceOf[ParagraphMode].list // the paragraph is left open, so its list is still here
    val at   = list.indexWhere { case c: CharBox => c.text == word; case _ => false }
    list.take(at).reverseIterator.collectFirst { case g: Glue => g.toString }.get

  private def run(src: String): Recording =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process("\\use{document}\n" + src + "\n")
      t.end()
    }
    t

  private def xOf(t: Recording, word: String): Double = t.drawn.collectFirst { case (`word`, x, _) => x }.get

  "a line break before \\mono sets the same space as a typed one" in {
    val typed = run("\\noindent from one, and \\mono{2>} sends\\par")
    val broke = run("\\noindent from one, and\n\\mono{2>} sends\\par")
    xOf(broke, "2>") shouldBe (xOf(typed, "2>") +- 0.01)
    val brokeSrc = "\\noindent from one, and\n\\mono{2>} sends"
    glueBefore(brokeSrc, "2>") shouldBe glueBefore("\\noindent from one, and \\mono{2>} sends", "2>")
    glueBefore(brokeSrc, "2>") shouldBe glueBefore(brokeSrc, "and") // the text face's space, as between the words before
  }

  "a line break before \\bold or \\italic sets the text face's space" in {
    for cmd <- Seq("bold", "italic") do
      val typed = run(s"\\noindent one two \\$cmd{three} four\\par")
      val broke = run(s"\\noindent one two\n\\$cmd{three} four\\par")
      withClue(cmd) {
        xOf(broke, "three") shouldBe (xOf(typed, "three") +- 0.01)
        glueBefore(s"\\noindent one two\n\\$cmd{three} four", "three") shouldBe
          glueBefore(s"\\noindent one two \\$cmd{three} four", "three")
      }
  }

  "a line break at the start of the span's own body still sets nothing" in {
    val tight = run("\\noindent a \\mono{b} c\\par")
    val laid  = run("\\noindent a \\mono{\nb} c\\par")
    xOf(laid, "b") shouldBe (xOf(tight, "b") +- 0.01)
  }

  private def faceOf(t: Recording, text: String): Font = t.chars.find(_.text == text).get.font

  "without monofont, \\mono is Latin Modern's typewriter member" in {
    val f = faceOf(run("\\noindent x \\mono{code}\\par"), "code")
    f.typeface shouldBe "lmroman"
    f.style should contain("mono")
  }

  "monofont puts \\mono and \\ttfamily in JetBrains Mono under Latin Modern" in {
    val t = run("\\set monofont {jetbrains}\n\\noindent x \\mono{code} {\\ttfamily tt} y\\par")
    faceOf(t, "code").typeface shouldBe "jetbrains"
    faceOf(t, "tt").typeface shouldBe "jetbrains"
    faceOf(t, "y").typeface shouldBe "lmroman" // the text around is untouched
    faceOf(t, "y").style should not contain "mono"
  }

  "under monofont, bold code is JetBrains Mono's bold cut, and \\ttfamily inside \\mono stays put" in {
    val t = run("\\set monofont {jetbrains}\n\\noindent \\bold{\\mono{heavy}} \\mono{a {\\ttfamily b}}\\par")
    faceOf(t, "heavy").typeface shouldBe "jetbrains"
    faceOf(t, "heavy").style should contain("bold")
    faceOf(t, "heavy").syntheticBold shouldBe false
    faceOf(t, "b").typeface shouldBe "jetbrains"
  }

  "under monofont, \\~ in \\mono is JetBrains Mono's own tilde" in {
    val t = run("\\set monofont {jetbrains}\n\\noindent \\mono{cd \\~}\\par")
    faceOf(t, "~").typeface shouldBe "jetbrains"
  }

  "a brace-less argument is one word, its trailing punctuation and the space after it outside" - {
    val probe = run("\\noindent \\mono triangles, \\mono{a.b} and \\mono x.y here.\\par")
    def mono(text: String) = faceOf(probe, text).style.contains("mono")

    "the word is in the span and its comma is not" in {
      mono("triangles") shouldBe true
      mono(",") shouldBe false
    }

    "a dotted word is in the span whole, and the space after it is set" in {
      mono("x.y") shouldBe true
      mono("here.") shouldBe false
      val braced = run("\\noindent \\mono triangles, \\mono{a.b} and \\mono{x.y} here.\\par")
      xOf(probe, "here.") shouldBe (xOf(braced, "here.") +- 0.01)
    }

    "the space after a brace-less argument matches the space after a braced one" in {
      val bare   = run("\\noindent \\mono xy and\\par")
      val braced = run("\\noindent \\mono{xy} and\\par")
      xOf(bare, "and") shouldBe (xOf(braced, "and") +- 0.01)
    }

    "\\bold, \\italic and \\textsup read the same word" in {
      for cmd <- Seq("bold", "italic", "textsup") do
        val bare   = run(s"\\noindent \\$cmd word, then\\par")
        val braced = run(s"\\noindent \\$cmd{word}, then\\par")
        withClue(cmd)(xOf(bare, "then") shouldBe (xOf(braced, "then") +- 0.01))
    }
  }

  "monofont set empty, or to a family not loaded, leaves \\mono as it was" in {
    faceOf(run("\\set monofont {}\n\\noindent \\mono{code}\\par"), "code").typeface shouldBe "lmroman"
    faceOf(run("\\set monofont {nosuchfamily}\n\\noindent \\mono{code}\\par"), "code").typeface shouldBe "lmroman"
  }
