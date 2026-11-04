package io.github.edadma.texish.parser

import io.github.edadma.path.Path
import io.github.edadma.texish.{Box, Builder, CharBox, Glue, HBox, HSpaceBox, HeadlessTypesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream

/** The tie `~` is TeX's `\penalty10000\ `: the current font's interword glue, stretching and shrinking with the
  * line like any other space, at which the line may not break. A NO-BREAK SPACE typed in the source is read the
  * same way. Checked on the fixed-metric stub, where every character is 6 wide, so a line's spaces can be
  * compared exactly.
  */
class TieTests extends AnyFreeSpec with Matchers:

  private def fixture(vars: (String, Double)*): (HeadlessTypesetter, Processor) =
    val t = new HeadlessTypesetter
    t.set("vsize", 1.0e9) // one page, so the set lines stay on the page list
    vars.foreach((k, v) => t.set(k, v))
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  // The paragraph's set lines, one HBox each.
  private def lines(src: String, vars: (String, Double)*): List[HBox] =
    val (t, proc) = fixture(vars*)
    Console.withOut(new ByteArrayOutputStream) {
      proc.process(src)
      t.paragraph()
    }
    t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h }.toList

  // The unset contents of a paragraph that has not been broken yet.
  private def pending(src: String): (HeadlessTypesetter, Seq[Box]) =
    val (t, proc) = fixture()
    Console.withOut(new ByteArrayOutputStream)(proc.process(src))
    (t, t.mode.asInstanceOf[Builder].list.toSeq)

  // The width of the box `\setbox`'d into register 0 by the source.
  private def hboxWidth(body: String): Double =
    val (t, proc) = fixture()
    Console.withOut(new ByteArrayOutputStream)(proc.process(s"\\setbox probe \\hbox{$body}"))
    t.get("probe") match
      case Some(Value.Native(b: Box)) => b.width
      case other                      => fail(s"no box was set: $other")

  private def space: Double = new HeadlessTypesetter().getGlue("spaceskip").naturalSize

  private def text(b: Box): String = b match
    case c: CharBox => c.text
    case h: HBox    => h.boxes.map(text).mkString
    case _          => ""

  // The line's words with a `|` for every set space between them, margins excluded.
  private def words(line: HBox): String =
    line.boxes.map {
      case c: CharBox   => c.text
      case _: HSpaceBox => "|"
      case h: HBox      => text(h)
      case _            => ""
    }.mkString.stripPrefix("|").stripSuffix("|")

  private def ties(boxes: Seq[Box]): Seq[Glue] = boxes.collect { case g: Glue if g.nobreak => g }

  "~ is interword glue of the current font's space, where a line may not break" in {
    val (t, boxes) = pending("aaa~bbb")
    val tie        = ties(boxes)
    tie.length shouldBe 1
    val skip = t.getGlue("spaceskip")
    tie.head.naturalSize shouldBe skip.naturalSize
    tie.head.stretch shouldBe skip.stretch
    tie.head.shrink shouldBe skip.shrink
    boxes.collect { case c: CharBox => c.text } shouldBe Seq("aaa", "bbb")
  }

  "~ sets no NO-BREAK SPACE glyph" in {
    val (_, boxes) = pending("aaa~bbb")
    boxes.collect { case c: CharBox => c.text }.mkString should not include "\u00A0"
  }

  "in an \\hbox a tie is exactly as wide as a space" in {
    hboxWidth("aaa~bbb") shouldBe hboxWidth("aaa bbb")
    hboxWidth("aaa~bbb") shouldBe (6 * 6 + space) +- 1e-9
  }

  "~~ is two ties, two spaces wide" in {
    val (_, boxes) = pending("aaa~~bbb")
    ties(boxes).length shouldBe 2
    hboxWidth("aaa~~bbb") shouldBe (6 * 6 + 2 * space) +- 1e-9
  }

  "a space beside a tie is a space of its own" in {
    hboxWidth("aaa ~bbb") shouldBe (6 * 6 + 2 * space) +- 1e-9
    hboxWidth("aaa~ bbb") shouldBe (6 * 6 + 2 * space) +- 1e-9
  }

  "a tie after a full stop is a plain interword space, never the wider sentence space" in {
    val (t, boxes) = pending("Dr.~Who")
    ties(boxes).head.naturalSize shouldBe t.getGlue("spaceskip").naturalSize
    t.getGlue("xspaceskip").naturalSize should be > t.getGlue("spaceskip").naturalSize
  }

  "a typed NO-BREAK SPACE is a tie, exactly like ~" in {
    val (t, boxes) = pending("aaa\u00A0bbb")
    ties(boxes).map(_.naturalSize) shouldBe Seq(t.getGlue("spaceskip").naturalSize)
    boxes.collect { case c: CharBox => c.text } shouldBe Seq("aaa", "bbb")
    hboxWidth("aaa\u00A0bbb") shouldBe hboxWidth("aaa~bbb")
  }

  "a tie stretches with a justified line exactly as its spaces do" in {
    val para = "\\noindent " + (1 to 30).map(i => if i % 3 == 0 then "aaa~bbb" else "ccc").mkString(" ") + "\n"
    val ls   = lines(para, "hsize" -> 200.0)
    ls.length should be > 1
    val first  = ls.head
    val inner  = first.boxes.drop(1).dropRight(1)
    val spaces = inner.collect { case s: HSpaceBox => s.width }
    words(first) should include("aaa|bbb")
    spaces.length should be > 2
    spaces.max - spaces.min shouldBe 0.0 +- 1e-9
    spaces.head should be > space // stretched, not left at its natural width
  }

  "the line never breaks at a tie, even where it otherwise would" in {
    // hsize holds "aaaa bbbb" exactly, so with a plain space the first line ends after bbbb
    val hsize = 8 * 6 + space
    val plain = lines("\\noindent aaaa bbbb cccc dddd\n", "hsize" -> hsize)
    words(plain.head) shouldBe "aaaa|bbbb"
    val tied = lines("\\noindent aaaa bbbb~cccc dddd\n", "hsize" -> hsize)
    tied.foreach(l => words(l) should not endWith "bbbb")
    tied.map(words).mkString("/") should include("bbbb|cccc")
  }

  "the fallback line filler never strands a French colon at the head of a line either" in {
    // French sets an unbreakable space before a colon; it is a tie in all but width, and the same rule holds
    val hsize     = 8 * 6 + space
    val (t, proc) = fixture("hsize" -> hsize)
    t.language = Some("fr")
    Console.withOut(new ByteArrayOutputStream) {
      proc.process("\\noindent aaaa bbbb: cccc dddd\n")
      t.paragraph()
    }
    val ls = t.mode.asInstanceOf[Builder].list.collect { case h: HBox => h }.toList
    ls.length should be > 1
    ls.foreach(l => words(l) should not startWith ":")
    ls.map(words).mkString("/") should include("bbbb|:")
  }

  "a tied pair wider than the line overflows rather than breaking" in {
    val ls = lines("\\noindent aaaaaa~bbbbbb\n", "hsize" -> 50.0)
    ls.length shouldBe 1
    ls.head.boxes.collect { case c: CharBox => c.text } shouldBe Seq("aaaaaa", "bbbbbb")
  }

  "a tie opening a paragraph is kept, as in TeX; one closing it is dropped like a trailing space" in {
    val (_, opening) = pending("\\noindent ~aaa")
    ties(opening).length shouldBe 1
    val ls = lines("\\noindent aaa~\n", "hsize" -> 200.0)
    ls.length shouldBe 1
    ls.head.boxes.collect { case c: CharBox => c.text } shouldBe Seq("aaa")
  }

  "a tie in vertical mode begins a paragraph, as a character does" in {
    val (t, proc) = fixture()
    Console.withOut(new ByteArrayOutputStream)(proc.process("~aaa"))
    ties(t.mode.asInstanceOf[Builder].list.toSeq).length shouldBe 1
  }

  "in ragged text a tie stays at its natural width" in {
    val para = "\\noindent\\set rightskip {0pt plus 1fil}" + (1 to 30).map(_ => "aaa~bbb").mkString(" ") + "\\par\n"
    val ls   = lines(para, "hsize" -> 200.0)
    ls.length should be > 1
    val spaces = ls.head.boxes.drop(1).dropRight(1).collect { case s: HSpaceBox => s.width }
    spaces.foreach(_ shouldBe space +- 1e-9)
  }

  "a centred line's tie is a space wide" in {
    hboxWidth("\\hfil aaa~bbb\\hfil") shouldBe hboxWidth("\\hfil aaa bbb\\hfil")
  }

  "in math a tie is a rigid space of the interword width, not a glyph" in {
    // two ordinary atoms take no space between them, so the tie's width is the whole difference
    hboxWidth("$a~b$") - hboxWidth("$ab$") shouldBe space +- 1e-9
  }

  "a tie in right-to-left text is a space wide" in {
    hboxWidth("\u05D0\u05D1~\u05D2\u05D3") shouldBe hboxWidth("\u05D0\u05D1 \u05D2\u05D3")
  }

  "a CJK run never breaks at a tie" in {
    // CJK breaks between any two characters. Four-character runs joined by ties: a line that ended on a run
    // boundary would have broken at a tie (there is no other break there), so every break falls inside a run.
    val run   = "\u6F22\u5B57\u6F22\u5B57"
    val chars = (l: HBox) => l.boxes.collect { case c: CharBox => c.text }.mkString
    def ends(sep: String) =
      val ls = lines("\\noindent " + Seq.fill(12)(run).mkString(sep) + "\n", "hsize" -> (8 * 6 + 1.0))
      ls.length should be > 1
      ls.map(chars).mkString shouldBe run * 12
      ls.init.map(l => chars(l).length).scanLeft(0)(_ + _).tail
    ends(" ").map(_ % 4) should contain(0) // with plain spaces some line does end at a run boundary
    all(ends("~").map(_ % 4)) should not be 0
  }

  "a tie in a macro defined by a \\use'd package is a tie" in {
    val dir = Path.createTempDirectory("texish-tie-")
    val pkg = dir / "tied.texish"
    pkg.writeText("A package whose macro ties two words.\n\n\\def tied {aaa~bbb}\n")
    try
      val (t, proc) = fixture()
      proc.setBaseDir(dir.toPlatformString)
      Console.withOut(new ByteArrayOutputStream)(proc.process("\\use{tied}\\tied"))
      val boxes = t.mode.asInstanceOf[Builder].list.toSeq
      ties(boxes).length shouldBe 1
      boxes.collect { case c: CharBox => c.text } shouldBe Seq("aaa", "bbb")
    finally
      try pkg.delete() catch { case _: Exception => () }
      try dir.delete() catch { case _: Exception => () }
  }

  "\\~ is still a literal tilde" in {
    val (_, boxes) = pending("a\\~b")
    ties(boxes) shouldBe empty
    boxes.collect { case c: CharBox => c.text }.mkString shouldBe "a~b"
  }
