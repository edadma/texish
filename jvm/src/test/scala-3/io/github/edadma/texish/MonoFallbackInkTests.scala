package io.github.edadma.texish

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** What a character from a fallback face covers in code type, measured in the bundled faces themselves. */
class MonoFallbackInkTests extends AnyFreeSpec with Matchers:

  private def cp(n: Int): String = new String(Character.toChars(n))

  private lazy val t =
    val t = new Graphics2DTypesetter(dpi = 72)
    t.loadBundledCatalogue()
    t.init(100, 100)
    t

  private def faces: Seq[Font] =
    Seq(t.makeFont("jetbrains", 10, Set.empty), t.makeFont("jetbrains", 10, Set("bold")), t.makeFont("lmroman", 10, Set("mono")))

  private def box(s: String, f: Font): CharBox = new CharBox(t, s, f, Color("black"))

  "a character neither code face has stays inside its cells" in {
    // the suits, a double arrow, a check, a cross, a star, circled numbers, two Cyrillic capitals; then two-cell ones
    val one = Seq(0x2660, 0x2665, 0x2666, 0x2663, 0x2661, 0x21d2, 0x2713, 0x2717, 0x2605, 0x2460, 0x2463, 0x2473, 0x0416, 0x0429)
    val two = Seq(0x65e5, 0xd55c, 0x1f600)
    for f <- faces; (c, cells) <- one.map(_ -> 1) ++ two.map(_ -> 2) do
      withClue(f"U+$c%04X in ${f.typeface} ${f.style}: ") {
        val b = box(cp(c), f)
        b.width shouldBe cells * f.space +- 0.001
        b.inkLeft should be >= -0.1
        b.inkRight should be <= b.width + 0.1
      }
  }

  "the four suits are set at one size" in {
    for f <- faces do
      val heights = Seq(0x2660, 0x2665, 0x2666, 0x2663).map(c => box(cp(c), f).height)
      heights.max - heights.min should be < f.size * 0.2
  }

  "the line keeps its columns" in {
    for f <- faces do box("Q" + cp(0x2660) + " 10" + cp(0x2665), f).width shouldBe box("QS 10H", f).width +- 0.001
  }
