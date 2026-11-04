package io.github.edadma.texish

import io.github.edadma.libcairo.Surface
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalanative.unsafe.*

/** Pair kerning on the Cairo backend the CLI draws with: the measured width carries the font's kerns, and so
  * does the drawing. The reference figures are pdfTeX's, setting the same face (Latin Modern, `ec-lmr10`) at
  * 10pt. At dpi 72 one device pixel is one point. */
class CairoKerningTests extends AnyFreeSpec with Matchers:

  private def page(): (CairoImageTypesetter, Surface) =
    val t = new CairoImageTypesetter(72)
    t.set("paperwidth", 200.0)
    t.set("paperheight", 40.0)
    (t, t.createPageTarget.asInstanceOf[Surface])

  "a run's width includes the font's kern, as pdfTeX sets the same face" in {
    val (t, _) = page()
    new CharBox(t, "AV").width shouldBe 13.88887 +- 0.01
    new CharBox(t, "AVAVAV").width shouldBe 39.44435 +- 0.02
    new CharBox(t, "Tomorrow").width shouldBe 44.4992 +- 0.02
    new CharBox(t, "WAVE").width shouldBe 29.86122 +- 0.02
    new CharBox(t, "Yo.").width shouldBe 14.44441 +- 0.02
  }

  "an explicit \\- inside a kerned pair, not taken, sets the pair as if it were not there" in {
    val (t, _) = page()
    val hb     = new HBoxBuilder(t)
    hb add new CharBox(t, "A")
    hb add new DiscretionaryBox(Seq(new CharBox(t, "-")), Nil, Nil)
    hb add new CharBox(t, "V")
    hb.result.width shouldBe new CharBox(t, "AV").width +- 1e-9
  }

  "a run with no kerned pair measures exactly its advances" in {
    val (t, _) = page()
    new CharBox(t, "HIH").width shouldBe (new CharBox(t, "H").width * 2 + new CharBox(t, "I").width) +- 1e-9
  }

  "the drawn ink ends where the kerned width says, not where the unkerned advances would" in {
    val (t, s) = page()
    val box    = new CharBox(t, "AVAVAVAVAV")
    box.draw(t, 10, 30)
    s.flush()
    var right = -1
    var y     = 0
    while y < s.getHeight do
      var x = 0
      while x < s.getWidth do
        val p = s.getData + y.toLong * s.getStride + x.toLong * 4
        if (p(3) & 0xff) != 0 && !((p(0) & 0xff) == 0xff && (p(1) & 0xff) == 0xff && (p(2) & 0xff) == 0xff) then
          right = right max x
        x += 1
      y += 1
    // Nine kerns of −1.11pt: drawn unkerned, the ink would end ten points further right.
    right.toDouble shouldBe (10 + box.width) +- 2.0
  }
