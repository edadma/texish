package io.github.edadma.texish

import java.awt.image.BufferedImage

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.parser.{Processor, TypesetterHandler, registerTypesettingPrimitives}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** `\clip` shape bodies and `\fillrule`, parsed from source and replayed through the real Graphics2D and SVG
  * backends. A 100x100 picture is drawn at dpi 72, so picture coordinates (y up) map 1:1 to pixels (y down). */
class PictureClipFillBackendTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val pictures = ArrayBuffer[PictureBox]()
    override infix def add(box: Box): Typesetter =
      box match
        case pb: PictureBox => pictures += pb
        case _              =>
      super.add(box)

  private def picture(body: String): PictureBox =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(s"\\picture width:100 height:100 {\\nostroke$body}")
    t.pictures.head

  private def render(body: String): BufferedImage =
    val t   = new Graphics2DTypesetter(dpi = 72)
    t.init(100, 100)
    val img = t.createPageTarget.asInstanceOf[BufferedImage]
    picture(body).draw(t, 0, 100)
    img

  private def svg(body: String): String =
    val t    = new SvgTypesetter
    t.init(100, 100)
    val page = t.createPageTarget.asInstanceOf[SvgPage]
    picture(body).draw(t, 0, 100)
    t.ejectPageTarget()
    page.svg

  // A pixel at picture coordinates (x, y), y up.
  private def isBlack(img: BufferedImage, x: Int, y: Int): Boolean =
    val rgb = img.getRGB(x, 99 - y)
    ((rgb >> 16) & 0xff) < 60 && ((rgb >> 8) & 0xff) < 60 && (rgb & 0xff) < 60

  private def isRed(img: BufferedImage, x: Int, y: Int): Boolean =
    val rgb = img.getRGB(x, 99 - y)
    ((rgb >> 16) & 0xff) > 200 && ((rgb >> 8) & 0xff) < 60 && (rgb & 0xff) < 60

  private def isWhite(img: BufferedImage, x: Int, y: Int): Boolean =
    val rgb = img.getRGB(x, 99 - y)
    ((rgb >> 16) & 0xff) > 240 && ((rgb >> 8) & 0xff) > 240 && (rgb & 0xff) > 240

  private val outer       = "\\moveto{10 10}\\lineto{90 10}\\lineto{90 90}\\lineto{10 90}\\close"
  private val sameHole    = "\\moveto{30 30}\\lineto{70 30}\\lineto{70 70}\\lineto{30 70}\\close"
  private val oppositeHole = "\\moveto{30 30}\\lineto{30 70}\\lineto{70 70}\\lineto{70 30}\\close"
  private val star =
    "\\moveto{50 95}\\lineto{80 5}\\lineto{5 65}\\lineto{95 65}\\lineto{20 5}\\close"

  // ─── even-odd fills (Graphics2D) ─────────────────────────────────────────────────

  "nonzero fills a same-direction hole solid" in {
    val img = render(s"\\fill{black}\\path{$outer$sameHole}")
    isBlack(img, 50, 50) shouldBe true
  }

  "evenodd cuts a same-direction hole" in {
    val img = render(s"\\fill{black}\\fillrule{evenodd}\\path{$outer$sameHole}")
    isWhite(img, 50, 50) shouldBe true
    isBlack(img, 20, 50) shouldBe true
  }

  "nonzero cuts an opposite-direction hole" in {
    val img = render(s"\\fill{black}\\path{$outer$oppositeHole}")
    isWhite(img, 50, 50) shouldBe true
    isBlack(img, 20, 50) shouldBe true
  }

  "evenodd also cuts an opposite-direction hole" in {
    val img = render(s"\\fill{black}\\fillrule{evenodd}\\path{$outer$oppositeHole}")
    isWhite(img, 50, 50) shouldBe true
    isBlack(img, 20, 50) shouldBe true
  }

  "a self-intersecting star: nonzero fills the pentagon, evenodd leaves it empty" in {
    isBlack(render(s"\\fill{black}\\path{$star}"), 50, 50) shouldBe true
    val eo = render(s"\\fill{black}\\fillrule{evenodd}\\path{$star}")
    isWhite(eo, 50, 50) shouldBe true
    isBlack(eo, 50, 80) shouldBe true // a point of the star
  }

  "evenodd leaves a simple rect fill unchanged" in {
    isBlack(render("\\fill{black}\\fillrule{evenodd}\\rect{10 10 80 80}"), 50, 50) shouldBe true
  }

  "the fill rule is restored at the end of a group" in {
    // the group's path leaves a hole; the path after the group is nonzero again, so it fills the hole solid
    val img = render(s"\\fill{black}\\group{\\fillrule{evenodd}\\path{$outer$sameHole}}\\path{$outer$sameHole}")
    isBlack(img, 50, 50) shouldBe true
  }

  "the fill rule set before a group governs inside it" in {
    val img = render(s"\\fill{black}\\fillrule{evenodd}\\group{\\path{$outer$sameHole}}")
    isWhite(img, 50, 50) shouldBe true
  }

  // ─── \clip with shapes (Graphics2D) ──────────────────────────────────────────────

  "a rect inside \\clip clips instead of painting, and a later circle shows through it" in {
    val img = render("\\fill{red}\\clip{\\rect{0 40 100 20}}\\circle{50 50 30}")
    isRed(img, 50, 50) shouldBe true     // circle centre, inside the strip
    isWhite(img, 50, 75) shouldBe true   // circle top, outside the strip
    isWhite(img, 5, 50) shouldBe true    // the strip itself was not painted outside the circle
  }

  "the clip rect is not painted by itself" in {
    val img = render("\\fill{red}\\clip{\\rect{0 40 100 20}}")
    isWhite(img, 5, 50) shouldBe true
  }

  "each shape kind clips" in {
    for (src, inside, outside) <- Seq(
        ("\\circle{50 50 20}", (50, 50), (10, 10)),
        ("\\ellipse{50 50 40 10}", (80, 50), (50, 80)),
        ("\\polygon{10 10 90 10 50 90}", (50, 30), (90, 90)),
        ("\\path{\\moveto{10 10}\\lineto{90 10}\\lineto{50 90}\\close}", (50, 30), (90, 90)),
        ("\\rect{20 20 60 60}", (50, 50), (10, 10)),
      )
    do
      val img = render(s"\\fill{red}\\clip{$src}\\rect{0 0 100 100}")
      withClue(src)(isRed(img, inside._1, inside._2) shouldBe true)
      withClue(src)(isWhite(img, outside._1, outside._2) shouldBe true)
  }

  "two shapes in one \\clip clip to their union" in {
    val img = render("\\fill{red}\\clip{\\rect{0 0 30 30}\\circle{80 80 15}}\\rect{0 0 100 100}")
    isRed(img, 15, 15) shouldBe true
    isRed(img, 80, 80) shouldBe true
    isWhite(img, 50, 50) shouldBe true
    isWhite(img, 80, 15) shouldBe true
  }

  "a clip inside a group is undone when the group ends" in {
    val img = render("\\fill{red}\\group{\\clip{\\rect{0 0 20 20}}}\\rect{50 50 20 20}")
    isRed(img, 60, 60) shouldBe true
  }

  "a nested group keeps the outer clip" in {
    val img = render("\\fill{red}\\clip{\\rect{0 0 50 100}}\\group{\\clip{\\rect{0 0 100 50}}}\\rect{0 0 100 100}")
    isRed(img, 25, 75) shouldBe true // the inner clip ended with its group
    isWhite(img, 75, 75) shouldBe true
  }

  "evenodd applies to \\clip: two same-direction shapes clip a ring" in {
    val body = s"\\fill{red}\\fillrule{evenodd}\\clip{\\path{$outer$sameHole}}\\rect{0 0 100 100}"
    val img  = render(body)
    isRed(img, 20, 50) shouldBe true
    isWhite(img, 50, 50) shouldBe true
  }

  "nonzero \\clip of the same two shapes keeps the middle" in {
    val img = render(s"\\fill{red}\\clip{\\path{$outer$sameHole}}\\rect{0 0 100 100}")
    isRed(img, 50, 50) shouldBe true
  }

  "evenodd clip made of two shape commands is a ring" in {
    val img = render("\\fill{red}\\fillrule{evenodd}\\clip{\\rect{10 10 80 80}\\rect{30 30 40 40}}\\rect{0 0 100 100}")
    isRed(img, 20, 50) shouldBe true
    isWhite(img, 50, 50) shouldBe true
  }

  // ─── SVG ─────────────────────────────────────────────────────────────────────────

  "SVG writes fill-rule only for evenodd fills" in {
    svg(s"\\fill{black}\\path{$outer$sameHole}") should not include "fill-rule"
    svg(s"\\fill{black}\\fillrule{evenodd}\\path{$outer$sameHole}") should include("fill-rule=\"evenodd\"")
  }

  "SVG fill-rule is restored at the end of a group" in {
    val s = svg(s"\\fill{black}\\group{\\fillrule{evenodd}\\path{$outer$sameHole}}\\path{$outer$sameHole}")
    s.split("fill-rule=\"evenodd\"", -1).length - 1 shouldBe 1
    s.split("<path d=", -1).length - 1 should be >= 2
  }

  "SVG clip-rule follows the fill rule" in {
    svg(s"\\fill{red}\\clip{\\path{$outer$sameHole}}") should not include "clip-rule"
    svg(s"\\fill{red}\\fillrule{evenodd}\\clip{\\path{$outer$sameHole}}") should include("clip-rule=\"evenodd\"")
  }

  "SVG: a rect inside \\clip becomes a clipPath and is not painted" in {
    val s = svg("\\fill{red}\\clip{\\rect{0 40 100 20}}\\circle{50 50 5}")
    s should include("<clipPath")
    s.split("fill=\"#ff0000\"", -1).length - 1 shouldBe 1 // only the circle
  }
