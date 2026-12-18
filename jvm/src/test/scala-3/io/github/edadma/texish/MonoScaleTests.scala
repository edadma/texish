package io.github.edadma.texish

import io.github.edadma.texish.parser.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** `monoscale` sizes the typewriter face against the text it sits in, as fontspec's `Scale`: a factor, or
  * `matchlowercase` (the text face's x-height over the typewriter face's). Set in real faces, so the x-heights are
  * the fonts' own: Latin Modern Roman's lowercase is much shorter than JetBrains Mono's.
  */
class MonoScaleTests extends AnyFreeSpec with Matchers:

  private class Capture extends Graphics2DTypesetter(72):
    val chars = ArrayBuffer[CharBox]()
    override infix def add(box: Box): Typesetter =
      box match
        case c: CharBox => chars += c
        case h: HBox    => chars ++= h.boxes.collect { case c: CharBox => c } // a listing line
        case _          =>
      super.add(box)

  private def run(src: String): Capture =
    val t = new Capture
    t.init(600, 800)
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process("\\use{document}\n" + src + "\n")
    }
    t

  private def fontOf(t: Capture, text: String): Font = t.chars.find(_.text == text).get.font

  private val jb = "\\set monofont {jetbrains}\n"

  "unset, \\mono is at the text size" in {
    fontOf(run(jb + "\\noindent text \\mono{code}"), "code").size shouldBe 10.0
  }

  "a factor scales \\mono and \\ttfamily, not the text around them" in {
    val t = run(jb + "\\set monoscale {0.85}\n\\noindent text \\mono{code} {\\ttfamily tt} after")
    fontOf(t, "code").size shouldBe (8.5 +- 1e-9)
    fontOf(t, "tt").size shouldBe (8.5 +- 1e-9)
    fontOf(t, "after").size shouldBe 10.0
  }

  "the scale applies once: \\ttfamily or \\bold inside \\mono keeps the scaled size" in {
    val t = run(jb + "\\set monoscale {0.85}\n\\noindent \\mono{a {\\ttfamily b} \\bold{c} \\mono{d}}")
    for w <- Seq("a", "b", "c", "d") do withClue(w) { fontOf(t, w).size shouldBe (8.5 +- 1e-9) }
  }

  "matchlowercase gives the code the text face's x-height" in {
    val t    = run(jb + "\\set monoscale {matchlowercase}\n\\noindent text \\mono{code}")
    val text = fontOf(t, "text")
    val code = fontOf(t, "code")
    code.typeface shouldBe "jetbrains"
    code.size should be < 10.0 // JetBrains Mono's lowercase is the taller
    code.xHeight shouldBe (text.xHeight +- 0.05)
  }

  "it scales Latin Modern's own typewriter too, without monofont" in {
    fontOf(run("\\set monoscale {0.9}\n\\noindent x \\mono{code}"), "code").size shouldBe (9.0 +- 1e-9)
  }

  "a listing keeps codefont's own size" in {
    val t = run(jb + "\\set monoscale {0.5}\n\\code{listing}\n")
    fontOf(t, "listing").size shouldBe 10.0
  }
