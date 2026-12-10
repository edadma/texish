package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes, ReferenceTable, TocEntry, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** `\thepage` — the page as printed — and the folios that labels and contents entries record from it.
  *
  * LaTeX's `\label` and `\addcontentsline` write `\thepage` into the .aux file from inside the output routine, so a
  * `\pageref` and a contents line print the page exactly as its own folio prints it: "iv" in roman front matter,
  * "6-2" in a manual numbered by section. texish records the expansion of `\thepage` when the page ships, and keeps
  * the bare `pageno` beside it for whatever needs the page as a number.
  */
class FolioTests extends AnyFreeSpec with Matchers:

  private def quietly[A](body: => A): A =
    Console.withOut(new java.io.ByteArrayOutputStream)(body)

  private def runOnce(t: Typesetter, source: String): Unit =
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(source)
    t.end()

  private def textOf(t: Typesetter, key: String): String = t.get(key) match
    case Some(Value.Text(s)) => s
    case Some(v)             => Value.display(v)
    case None                => "<unset>"

  /** Run `source` to a stable state and return the named variables as the last pass left them. */
  private def settle(source: String, keys: String*): Map[String, String] =
    var out = Map.empty[String, String]

    Passes.untilStable() { () => new HeadlessTypesetter } { t =>
      runOnce(t, source)
      out = keys.map(k => k -> textOf(t, k)).toMap
    }

    out

  // the contents list's format macro appends (number,page) to `rec`
  private val collect = "\\set rec {}\\def entry level n ti pg {\\set rec {\\cat{\\rec}{(\\n,\\pg)}}}"

  "the folio repro: a manual numbered by section records \"6-2\", not \"2\"" in quietly {
    val src =
      "\\def secno {}\\def thepage {\\secno-\\the\\pageno}" + collect +
        "\\contentslist{toc}{entry}\\set seen {\\pageref{refill}}\n\nFront.\\vfill\\eject\n" +
        "\\global\\def secno {6}\\global\\set pageno {1}\nFirst page of Section 6.\\vfill\\eject\n" +
        "\\addcontentsline{toc}{1}{6.3}{Refilling the Buffer}\\set currentlabel {6.3}\\label{refill}\n" +
        "6.3 Refilling the Buffer.\\vfill\\eject\n"

    val r = settle(src, "rec", "seen")
    r("seen") shouldBe "6-2"
    r("rec") shouldBe "(6.3,6-2)"
  }

  "with \\thepage left alone the folio is the page number in arabic, as before" in quietly {
    val src = collect + "\\contentslist{toc}{entry}\\set seen {\\pageref{x}}\n\nOne.\\vfill\\eject\n" +
      "\\addcontentsline{toc}{1}{1}{Two}\\label{x}Two.\\vfill\\eject\n"

    val r = settle(src, "rec", "seen")
    r("seen") shouldBe "2"
    r("rec") shouldBe "(1,2)"
  }

  "roman front matter records roman folios, and the body restarts in arabic" in quietly {
    val src = collect + "\\def thepage {\\roman{\\the\\pageno}}" +
      "\\contentslist{toc}{entry}\\set seen {\\pageref{pref}}\\set body {\\pageref{intro}}\n\n" +
      "Title.\\vfill\\eject\nCopyright.\\vfill\\eject\nBlank.\\vfill\\eject\n" +
      "\\addcontentsline{toc}{1}{}{Preface}\\label{pref}Preface.\\vfill\\eject\n" +
      "\\global\\def thepage {\\the\\pageno}\\global\\set pageno {1}\n" +
      "\\addcontentsline{toc}{1}{1}{Introduction}\\label{intro}Intro.\\vfill\\eject\n"

    val r = settle(src, "rec", "seen", "body")
    r("seen") shouldBe "iv"
    r("body") shouldBe "1"
    r("rec") shouldBe "(,iv)(1,1)"
  }

  "the folio is \\thepage as it stands when the page ships, not where the label was written" in quietly {
    // the label is written while \thepage is still arabic; the redefinition before the page ships is what counts
    val src = "\\set seen {\\pageref{x}}\n\nText \\label{x} more.\n\\def thepage {p\\the\\pageno}\\vfill\\eject\n"

    settle(src, "seen")("seen") shouldBe "p1"
  }

  "\\thepage prints the page number in arabic until it is redefined" in quietly {
    val t = new HeadlessTypesetter
    runOnce(t, "\\set a {\\thepage}\\set pageno {7}\\set b {\\thepage}\\def thepage {\\Roman{\\the\\pageno}}\\set c {\\thepage}")
    (textOf(t, "a"), textOf(t, "b"), textOf(t, "c")) shouldBe ("1", "7", "VII")
  }

  "a \\thepage with a font change or an assignment inside it does not leak into the document" in quietly {
    val src = "\\set mark {before}\\def thepage {{\\bold{\\the\\pageno}}\\set mark {inside}}" +
      "\\set seen {\\pageref{x}}\n\n\\label{x}Text.\\vfill\\eject\n"

    val r = settle(src, "seen", "mark")
    r("seen") shouldBe "1"
    r("mark") shouldBe "before"
  }

  "\\indexlist lists each folio as printed, in page order, once" in quietly {
    val src = "\\set rec {}\\def row lvl num ti pgs {\\set rec {\\cat{\\rec}{\\ti:\\pgs;}}}" +
      "\\def thepage {A-\\the\\pageno}\\indexlist{idx}{row}\n\n" +
      "\\addcontentsline{idx}{1}{}{kerning}One.\\vfill\\eject\n" +
      "\\addcontentsline{idx}{1}{}{kerning}\\addcontentsline{idx}{1}{}{kerning}Two.\\vfill\\eject\n"

    // the two pages are consecutive, so they list as one range
    settle(src, "rec")("rec") shouldBe "kerning:A-1–A-2;"
  }

  private val idxRow = "\\set rec {}\\def row lvl num ti pgs {\\set rec {\\cat{\\rec}{\\ti:\\pgs;}}}"
  private def idx(t: String) = s"\\addcontentsline{idx}{1}{}{$t}"

  "\\indexlist orders section-relative folios by shipping order, not by page number" in quietly {
    val src = idxRow + "\\global\\set pageno {1}\\global\\def thepage {6-\\the\\pageno}\\indexlist{idx}{row}\n\n" +
      "Page six-one.\\vfill\\eject\n" +
      "Page six-two." + idx("alpha") + idx("beta") + "\\vfill\\eject\n" +
      "\\global\\set pageno {1}\\global\\def thepage {7-\\the\\pageno}Page seven-one." + idx("alpha") + "\\vfill\\eject\n" +
      "Page seven-two." + idx("beta") + idx("alpha") + "\\vfill\\eject\n"

    // 6-2 and 7-1 are adjacent pages but not consecutive folios, so only 7-1 and 7-2 merge
    settle(src, "rec")("rec") shouldBe "alpha:6-2, 7-1–7-2;beta:6-2, 7-2;"
  }

  "\\indexlist puts roman front matter before the arabic body" in quietly {
    val src = idxRow + "\\def thepage {\\roman{\\the\\pageno}}\\indexlist{idx}{row}\n\n" +
      "Title." + idx("a") + "\\vfill\\eject\nPreface." + idx("a") + "\\vfill\\eject\n" +
      "\\global\\def thepage {\\the\\pageno}\\global\\set pageno {1}Body." + idx("a") + "\\vfill\\eject\n"

    settle(src, "rec")("rec") shouldBe "a:i–ii, 1;"
  }

  "\\indexlist keeps order when a section resets the page number twice" in quietly {
    val src = idxRow + "\\global\\def thepage {A\\the\\pageno}\\indexlist{idx}{row}\n\n" +
      "x." + idx("t") + "\\vfill\\eject\n" +
      "\\global\\set pageno {1}\\global\\def thepage {B\\the\\pageno}y." + idx("t") + "\\vfill\\eject\n" +
      "\\global\\set pageno {1}\\global\\def thepage {C\\the\\pageno}z." + idx("t") + "\\vfill\\eject\n"

    settle(src, "rec")("rec") shouldBe "t:A1, B1, C1;"
  }

  "\\indexlist lists a folio printed on two different shipped pages once, as makeindex would" in quietly {
    val src = idxRow + "\\indexlist{idx}{row}\n\n" +
      "x." + idx("t") + "\\vfill\\eject\n" +
      "\\global\\set pageno {1}y." + idx("t") + "\\vfill\\eject\n"

    settle(src, "rec")("rec") shouldBe "t:1;"
  }

  "\\indexlist on a plain arabic document lists pages in ascending order" in quietly {
    val src = idxRow + "\\indexlist{idx}{row}\n\n" +
      "x." + idx("t") + "\\vfill\\eject\ny.\\vfill\\eject\nz." + idx("t") + "\\vfill\\eject\n"

    settle(src, "rec")("rec") shouldBe "t:1, 3;"
  }

  "\\contentslist replays entries in shipping order, not sorted by page number" in quietly {
    val src = collect + "\\global\\def thepage {6-\\the\\pageno}\\contentslist{toc}{entry}\n\n" +
      "x." + "\\addcontentsline{toc}{1}{a}{A}" + "\\vfill\\eject\n" +
      "\\global\\set pageno {1}\\global\\def thepage {7-\\the\\pageno}y.\\addcontentsline{toc}{1}{b}{B}\\vfill\\eject\n"

    settle(src, "rec")("rec") shouldBe "(a,6-1)(b,7-1)"
  }

  "a contents entry keeps the page NUMBER beside the printed folio" in quietly {
    val t = new HeadlessTypesetter
    runOnce(t, "\\def thepage {x\\the\\pageno}\\addcontentsline{toc}{1}{1}{A}\\label{a}A.\\vfill\\eject\n")
    t.references.refPage("a") shouldBe Some(1)
    t.references.refFolio("a") shouldBe Some("x1")
    t.references.commit()
    t.references.toc shouldBe Vector(TocEntry(1, "1", "A", 1, "x1"))
  }

  "a changed folio with an unchanged page number still asks for another pass" in {
    val r = new ReferenceTable
    r.setPage("a", 2, "6-2")
    r.commit()
    r.setPage("a", 2, "7-2")
    r.commit() shouldBe true
  }

  "\\pageref shows ?? for a label whose page has not shipped" in quietly {
    val t = new HeadlessTypesetter
    runOnce(t, "\\set seen {\\pageref{nowhere}}")
    textOf(t, "seen") shouldBe "??"
  }
