package io.github.edadma.texish

import io.github.edadma.libcairo.Surface
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalanative.unsafe.*

/** Exercises the picture-graphics seam directly on a live Cairo image surface (the y-up flip and op replay are
  * the PictureBox's job, tested later — here the seam is driven in raw device coordinates). At dpi 72 one
  * device pixel is one point, so seam coordinates map 1:1 to pixels on a 100×100 page.
  */
class CairoSeamTests extends AnyFreeSpec with Matchers:

  private def page(): (CairoImageTypesetter, Surface) =
    val t = new CairoImageTypesetter(72)
    t.set("paperwidth", 100.0)
    t.set("paperheight", 100.0)
    (t, t.createPageTarget.asInstanceOf[Surface])

  // ARGB32 image data is native-endian; on this platform the bytes are laid out B, G, R, A.
  private def rgb(s: Surface, x: Int, y: Int): (Int, Int, Int) =
    s.flush()
    val p = s.getData + y.toLong * s.getStride + x.toLong * 4
    ((p(2) & 0xff), (p(1) & 0xff), (p(0) & 0xff))

  private def luminance(s: Surface, x: Int, y: Int): Int =
    val (r, g, b) = rgb(s, x, y)
    (r + g + b) / 3

  "a filled path lays down its fill colour inside and leaves the page white outside" in {
    val (t, s) = page()

    t.setColor(Color("red"))
    t.newPath()
    t.moveTo(20, 20); t.lineTo(60, 20); t.lineTo(60, 60); t.lineTo(20, 60); t.closePath()
    t.fillPath(false)

    val (r, g, b) = rgb(s, 40, 40)
    r should be > 200
    g should be < 60
    b should be < 60

    luminance(s, 5, 5) should be > 240
  }

  "a stroked path lays down its stroke colour along the line at the set width" in {
    val (t, s) = page()

    t.setColor(Color("blue"))
    t.setLineWidth(6)
    t.newPath(); t.moveTo(10, 50); t.lineTo(90, 50); t.strokePath()

    val (r, _, b) = rgb(s, 50, 50)
    b should be > 200
    r should be < 60
    luminance(s, 50, 10) should be > 240 // well off the line
  }

  "transforms compose and gsave/grestore unwinds them" in {
    val (t, s) = page()

    t.setColor(Color("black"))
    t.gsave()
    t.translate(50, 50)
    t.newPath(); t.moveTo(0, 0); t.lineTo(10, 0); t.lineTo(10, 10); t.lineTo(0, 10); t.closePath(); t.fillPath(false)
    t.grestore()

    luminance(s, 55, 55) should be < 60 // square landed at the translated origin
    luminance(s, 5, 5) should be > 240  // nothing at the real origin
  }

  "a dashed stroke leaves gaps a solid one does not" in {
    def inkOnRow(dash: Boolean): Int =
      val (t, s) = page()
      t.setColor(Color("black"))
      t.setLineWidth(2)
      if dash then t.setDash(Seq(4.0, 4.0), 0)
      t.newPath(); t.moveTo(5, 50); t.lineTo(95, 50); t.strokePath()
      (0 until 100).count(x => luminance(s, x, 50) < 128)

    inkOnRow(dash = true) should be < inkOnRow(dash = false)
  }

  "drawRect strokes the rectangle's border and leaves its interior empty" in {
    // this was an empty stub: debug boxes (\showboxes) were invisible on the native backends
    val (t, s) = page()

    t.setColor(Color("black"))
    t.setLineWidth(2)
    t.drawRect(20, 20, 50, 30)

    luminance(s, 45, 20) should be < 60  // on the top edge
    luminance(s, 20, 35) should be < 60  // on the left edge
    luminance(s, 45, 35) should be > 240 // the interior stays unfilled
    luminance(s, 80, 60) should be > 240 // outside the rectangle
  }

  "an image loaded twice reuses one surface" in {
    // a multi-pass document re-runs \includegraphics each pass; without the cache every pass decoded and
    // leaked a fresh surface
    val (t, _) = page()

    val png = "/tmp/texish-cairo-image-cache-test.png"
    val src = io.github.edadma.libcairo.imageSurfaceCreate(io.github.edadma.libcairo.Format.ARGB32, 8, 8)
    src.writeToPNG(png)
    src.destroy()

    val (h1, w1, _) = t.loadImage(png)
    val (h2, _, _)  = t.loadImage(png)
    w1 shouldBe 8
    assert(h1 eq h2, "the second load must return the cached surface, not a new decode")

    t.destroy() // frees the cached surface exactly once — a double free would crash here
  }

  // An unreadable image used to come back as Cairo's zero-size error surface; sizing the box divided by that zero
  // width and the NaN silently erased the rest of the document. Each failure is now an ImageLoadException.
  "a missing image file is an ImageLoadException naming the file" in {
    val (t, _) = page()
    val e      = intercept[ImageLoadException](t.loadImage("/tmp/texish-no-such-image.png"))
    e.getMessage should include("/tmp/texish-no-such-image.png")
    e.getMessage should include("not found")
    t.destroy()
  }

  "a file that is not a PNG is an ImageLoadException, not a zero-size image" in {
    val (t, _) = page()
    val bad    = "/tmp/texish-not-a-png.png"
    java.nio.file.Files.write(java.nio.file.Paths.get(bad), "plain text".getBytes)
    intercept[ImageLoadException](t.loadImage(bad)).getMessage should include("could not be read")
    t.destroy()
  }

  "a file that is not a JPEG is an ImageLoadException" in {
    val (t, _) = page()
    val bad    = "/tmp/texish-not-a-jpeg.jpg"
    java.nio.file.Files.write(java.nio.file.Paths.get(bad), "plain text".getBytes)
    intercept[ImageLoadException](t.loadImage(bad)).getMessage should include("JPEG")
    t.destroy()
  }

  "a directory named like an image is an ImageLoadException" in {
    val (t, _) = page()
    intercept[ImageLoadException](t.loadImage("/tmp")).getMessage should include("not found")
    t.destroy()
  }

  // A full PictureBox replayed through the real backend: a rect drawn near the bottom of the box's own y-up
  // space must land near the bottom of the page, confirming the y-up→device flip points the right way.
  "a PictureBox draws its display list with y up, origin at the bottom" in {
    val (t, s) = page()

    val pm = new PictureMode(t, 100, 100)
    pm.setFill(Color("red"))
    pm.rect(0, 0, 100, 20) // a strip along the bottom edge in picture-local coordinates
    val box = pm.result.asInstanceOf[PictureBox]

    box.draw(t, 0, 100) // baseline at the bottom of a 100-tall page

    val (r, g, b) = rgb(s, 50, 90) // near the page bottom — inside the strip
    r should be > 200
    g should be < 60
    b should be < 60
    luminance(s, 50, 10) should be > 240 // near the page top — above the strip, still white
  }
