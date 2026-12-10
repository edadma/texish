package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ListBuffer

/** A character no face has is reported, in the manner of TeX's "Missing character", and a character the text face
  * lacks but the symbol face has is set from the symbol face. The glyph tables are stubbed per face file so the
  * tests do not depend on which characters a particular font release happens to carry; the real tables are pinned
  * by `BundledGlyphCoverageTests`.
  */
class MissingGlyphTests extends AnyFreeSpec with Matchers:

  private def cp(n: Int): String = new String(Character.toChars(n))
  private val le  = cp(0x2264)
  private val ge  = cp(0x2265)
  private val ne  = cp(0x2260)

  private val relations = Set(0x2264, 0x2265, 0x2260)

  // `mathHas`: whether the math face carries the relations. Every other face lacks them, as the Latin Modern text
  // and Noto Sans cuts do.
  private class T(mathHas: Boolean) extends HeadlessTypesetter:
    override def glyphIndex(font: RenderFont, c: Int): Int =
      if relations(c) && !(mathHas && font.contains("LatinModernMath")) then 0 else c

  private def render(t: Typesetter, src: String): Unit =
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)
    t.end()

  private def warningsOf(mathHas: Boolean, src: String): List[String] =
    val t      = new T(mathHas)
    val warned = ListBuffer.empty[String]

    t.warningSink = warned += _
    render(t, src)
    warned.toList

  "a character no face has warns with the character, its code point, the font and the source line" in {
    val w = warningsOf(false, "\\font noto 10 regular\n\\mono{if rs " + le + " bound}\n")
    w.size shouldBe 1
    w.head should startWith("Missing character: There is no " + le + " (U+2264) in font lmroman (mono)")
    w.head should include(" at line ")
  }

  "a missing character is reported once however often it recurs" in {
    val w = warningsOf(false, "\\mono{" + le + " " + le + "}\n\n\\mono{" + le + "}\n\nand " + le + " again\n")
    w.count(_.contains("U+2264")) shouldBe 2 // once for the mono face, once for the roman face
    w.count(_.contains("(mono)")) shouldBe 1
  }

  "each distinct missing character is reported" in {
    val w = warningsOf(false, "\\mono{" + le + ge + ne + "}\n")
    w.map(_.drop(31).take(1)).toSet shouldBe Set(le, ge, ne)
    w.size shouldBe 3
  }

  "a character the face has gives no warning" in {
    warningsOf(false, "\\font noto 10 regular\nplain \\mono{text} and \\bold{more}\n") shouldBe Nil
  }

  "whitespace and control characters are not reported" in {
    val t = new HeadlessTypesetter:
      override def glyphIndex(font: RenderFont, c: Int): Int = if c == 0xA0 || c == 0x200D || c == 0x7 then 0 else c
    val warned = ListBuffer.empty[String]

    t.warningSink = warned += _
    render(t, "a" + cp(0xA0) + "b" + cp(0x200D) + "c\n")
    warned.toList shouldBe Nil
  }

  "a character the text face lacks but the math face has is set from the math face, without a warning" in {
    val t      = new T(true)
    val warned = ListBuffer.empty[String]

    t.warningSink = warned += _
    val mono = t.makeFont("lmroman", 10, Set("mono"))
    val segs = t.coverageSegments("a" + le + "b", mono).toSeq

    segs.map(_._1) shouldBe Seq("a", le, "b")
    segs.map(_._2.typeface) shouldBe Seq("lmroman", "lmmath", "lmroman")
    warned.toList shouldBe Nil
  }

  "roman text is one segment in its own font whatever the symbol face does" in {
    val t    = new T(true)
    val mono = t.makeFont("lmroman", 10, Set("mono"))
    val segs = t.coverageSegments("plain text", mono).toSeq

    segs.map(_._1) shouldBe Seq("plain text")
    segs.map(_._2.typeface) shouldBe Seq("lmroman")
  }

  "a bold run takes the symbol face too" in {
    val t    = new T(true)
    val bold = t.makeFont("lmroman", 10, Set("mono", "bold"))

    t.coverageSegments(le, bold).toSeq.map(_._2.typeface) shouldBe Seq("lmmath")
  }

  "the warning is not repeated across passes: only the kept pass reports" in {
    val warned = ListBuffer.empty[String]
    var passes = 0

    val src    = "\\set seen {\\ref{later}}\\set currentlabel {42}\\label{later}\n\n\\mono{" + le + "}\n\n"

    Passes.untilStable() { () =>
      val t = new T(false)
      t.warningSink = warned += _
      passes += 1
      t
    } { t =>
      render(t, src)
    }

    passes shouldBe 2
    warned.size shouldBe 1
  }
end MissingGlyphTests
