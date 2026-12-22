package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, CharBox, DocumentMode, HBox, HeadlessTypesetter, ShiftBox, VBox, VerticalBox}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** Keeping material on one page: `\needspace{dim}` breaks the page first when less than `dim` is left, and
  * `\keeptogether{…}` sets its body whole on one page, or loose when it is taller than a page.
  */
class KeepTogetherTests extends AnyFreeSpec with Matchers:

  private class CapturingDocument(t: HeadlessTypesetter) extends DocumentMode(t):
    val shipped = new ArrayBuffer[VBox]
    override infix def add(box: Box): Unit =
      shipped += box.asInstanceOf[VBox]
      page += 1

  /** The text set on each shipped page, in order. */
  private def pages(src: String): Seq[Seq[String]] =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val doc = new CapturingDocument(t)
    t.document = doc
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process("\\set vsize {60pt}\n" + src)
      t.end()
    }
    def texts(b: Box): Seq[String] = b match
      case c: CharBox     => Seq(c.text)
      case h: HBox        => h.boxes.flatMap(texts)
      case v: VerticalBox => v.boxes.flatMap(texts)
      case s: ShiftBox    => texts(s.box)
      case _              => Nil
    doc.shipped.map(texts).toSeq

  private def pageOf(ps: Seq[Seq[String]], text: String): Int =
    ps.indexWhere(_.contains(text)) match
      case -1 => fail(s"'$text' is on no page: $ps")
      case i  => i + 1

  private val four = "\\hbox{A1}\\hbox{A2}\\hbox{A3}\\hbox{A4}"

  "\\needspace" - {
    "breaks the page first when less than its dimension is left" in {
      pageOf(pages(four + "\\needspace{30pt}\\hbox{B}"), "B") shouldBe 2
    }

    "does nothing when the room is there" in {
      pageOf(pages("\\hbox{A1}\\needspace{30pt}\\hbox{B}"), "B") shouldBe 1
    }

    "takes a multiple of a length, as the reference suggests" in {
      pageOf(pages(four + "\\needspace{4\\baselineskip}\\hbox{B}"), "B") shouldBe 2
      pageOf(pages("\\hbox{A1}\\needspace{2\\baselineskip}\\hbox{B}"), "B") shouldBe 1
    }

    "on a page holding nothing yet makes no blank page" in {
      val ps = pages("\\needspace{1000pt}\\hbox{B}")
      ps.length shouldBe 1
      pageOf(ps, "B") shouldBe 1
    }

    "ends the paragraph it is written in" in {
      val ps = pages(four + "Words \\needspace{30pt}\\hbox{B}")
      pageOf(ps, "B") shouldBe 2
    }

    "inside a box does nothing" in {
      noException should be thrownBy pages("\\vbox{\\hbox{A}\\needspace{1000pt}\\hbox{B}}")
    }
  }

  "\\keeptogether" - {
    "moves its whole body to the next page when it does not fit" in {
      val ps = pages(four + "\\keeptogether{\\hbox{K1}\\hbox{K2}}")
      pageOf(ps, "K1") shouldBe 2
      pageOf(ps, "K2") shouldBe 2
    }

    "without it, the same body is split by the page break" in {
      val ps = pages(four + "\\hbox{K1}\\hbox{K2}\\hbox{K3}")
      pageOf(ps, "K1") should be < pageOf(ps, "K3")
    }

    "stays where it is when it fits" in {
      val ps = pages("\\hbox{A1}\\keeptogether{\\hbox{K1}\\hbox{K2}}")
      pageOf(ps, "K1") shouldBe 1
      pageOf(ps, "K2") shouldBe 1
    }

    "a body taller than a page is set loose, across pages" in {
      val body = (1 to 12).map(i => s"\\hbox{L$i}").mkString
      val ps   = pages("\\keeptogether{" + body + "}")
      pageOf(ps, "L1") shouldBe 1
      pageOf(ps, "L12") should be > 1
    }

    "a body of paragraphs keeps them together" in {
      val ps = pages(four + "\\keeptogether{One.\n\nTwo.}")
      pageOf(ps, "One.") shouldBe pageOf(ps, "Two.")
    }

    "keeps a \\codefile listing with the \\verbatimfile output after it" in {
      val dir = java.nio.file.Files.createTempDirectory("keep-")
      val src = dir.resolve("k.avin")
      val out = dir.resolve("k.out")
      java.nio.file.Files.write(src, "val k1 = 1\nval k2 = 2\n".getBytes("UTF-8"))
      java.nio.file.Files.write(out, "KOUT\n".getBytes("UTF-8"))
      try
        val ps = pages(four + s"\\keeptogether{\\codefile{$src}\\verbatimfile{$out}}")
        pageOf(ps, "KOUT") shouldBe 2
        ps(1).mkString should include("k1")
      finally
        java.nio.file.Files.delete(src)
        java.nio.file.Files.delete(out)
        java.nio.file.Files.delete(dir)
    }

    "inside a box it is set as it stands" in {
      noException should be thrownBy pages("\\vbox{\\keeptogether{\\hbox{K1}\\hbox{K2}}}")
    }
  }
