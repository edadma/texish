package io.github.edadma.texish.parser

import io.github.edadma.texish.{AlignedBox, Box, CharBox, DocumentMode, HBox, HeadlessTypesetter, ShiftBox, VBox, VerticalBox}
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
    def texts(b: Box): Seq[String] = b match
      case c: CharBox     => Seq(c.text)
      case h: HBox        => h.boxes.flatMap(texts)
      case v: VerticalBox => v.boxes.flatMap(texts)
      case s: ShiftBox    => texts(s.box)
      case a: AlignedBox  => texts(a.box)
      case _              => Nil
    ship("\\set vsize {60pt}\n" + src)._1.map(texts)

  /** Each text on each page with the height of its baseline below the page's top. */
  private def baselines(src: String): Seq[Seq[(String, Double)]] =
    def walk(b: Box, y: Double): Seq[(String, Double)] = b match
      case c: CharBox => Seq(c.text -> math.round(y * 1000) / 1000.0)
      case h: HBox    => h.boxes.flatMap(walk(_, y))
      case v: VerticalBox =>
        var top = y - v.ascent
        v.boxes.flatMap { i =>
          val r = walk(i, top + i.ascent)
          top += i.height
          r
        }
      case s: ShiftBox   => walk(s.box, y)
      case a: AlignedBox => walk(a.box, y)
      case _             => Nil
    ship(src)._1.map(p => walk(p, p.ascent))

  /** The pages shipped, and the typesetter that shipped them. */
  private def ship(src: String): (Seq[VBox], HeadlessTypesetter) =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    val doc = new CapturingDocument(t)
    t.document = doc
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process(src)
      t.end()
    }
    (doc.shipped.toSeq, t)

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

    // the text above and below is a paragraph, so the interline glue on both sides of the group is at stake
    def spacedAlike(body: String, before: String = "Above.\\par ", after: String = "\\par Below.") =
      val setup = "\\set vsize {200pt}\\set parindent {0pt}\n"
      val with_ = baselines(setup + before + "\\keeptogether{" + body + "}" + after)
      with_.flatten should not be empty
      with_ shouldBe baselines(setup + before + body + after)

    "leaves its lines as far from the text around them as they would be without it" - {
      "one line" in spacedAlike("One.")
      "several paragraphs" in spacedAlike("One.\\par Two.\\par Three.")
      "boxes" in spacedAlike("\\hbox{K1}\\hbox{K2}")
      "space at its head" in spacedAlike("\\vskip 7pt One.\\par Two.")
      "space at its foot" in spacedAlike("One.\\par gyp.\\par\\vskip 7pt ")
      "a rule at its head" in spacedAlike("\\hrule One.\\par Two.")
      "a rule at its foot" in spacedAlike("One.\\par Two.\\par\\hrule ")
      "a first line taller than the leading" in spacedAlike("\\vbox{\\hbox{K1}\\hbox{K2}}\\hbox{K3}")
      "another group inside it" in spacedAlike("\\keeptogether{One.\\par Two.}\\par Three.")
      "nothing but space" in spacedAlike("\\vskip 7pt ")
      "nothing at all" in spacedAlike("")
      "two groups in a row" in spacedAlike("One.\\par Two.", before = "Above.\\par \\keeptogether{K1.\\par K2.}")
      "at the head of a page" in spacedAlike("One.\\par Two.", before = "")
      "at the end of the document" in spacedAlike("One.\\par Two.", after = "")
      "inside a box" in spacedAlike("One.\\par Two.", before = "\\vbox{Above.\\par ", after = "\\par Below.}")
    }

    "starts the next page at the same height as any other text" in {
      val setup = "\\set vsize {60pt}\\set parindent {0pt}\n" + four
      val first = baselines(setup + "\\keeptogether{One.\\par Two.}")(1).head
      first shouldBe baselines("\\set vsize {60pt}\\set parindent {0pt}\nOne.").head.head
    }

    "a body that fits an empty page only without the space above its first line is set loose, not overfull" in {
      // four 12pt lines whose own height is under 46pt, but which end below 46pt once topskip is added
      val out = new java.io.ByteArrayOutputStream
      val ps  = Console.withErr(out)(baselines("\\set vsize {45pt}\\set parindent {0pt}\n\\keeptogether{x.\\par x.\\par x.\\par x.}"))
      ps.flatten.map(_._2).max should be <= 45.0
      ps.length shouldBe 2
    }

    "a footnote in it is set at the foot of its page" in {
      val src = "\\set vsize {200pt}\n"
      def all(s: String) = baselines(src + s).flatten.map(_._1)
      val kept = all("Above.\\par \\keeptogether{Kept\\footnote{Noted.}.\\par More.}\\par Below.")
      kept should contain("Noted.")
      kept shouldBe all("Above.\\par Kept\\footnote{Noted.}.\\par More.\\par Below.")
    }

    "a footnote that does not fit takes the group with it to the next page" in {
      val ps = pages("\\hbox{A1}\\hbox{A2}\\keeptogether{\\hbox{K1}K2\\footnote{Noted.}}")
      pageOf(ps, "K1") shouldBe 2
      pageOf(ps, "Noted.") shouldBe 2
    }

    "a float in it goes to the page" in {
      val ps = pages("\\set vsize {200pt}Above.\\par \\keeptogether{Kept.\\topinsert{\\hbox{Floated}}\\par More.}")
      ps.flatten should contain("Floated")
      pageOf(ps, "Floated") shouldBe 1
    }

    "a mark in it reaches the page" in {
      val (_, t) = ship("Above.\\par \\keeptogether{\\mark{Inner}Kept.}")
      t.get("botmark").map(_.toString).getOrElse("") should include("Inner")
    }
