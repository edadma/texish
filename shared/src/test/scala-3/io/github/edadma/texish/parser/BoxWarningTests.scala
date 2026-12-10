package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes, SourceLoc, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.io.ByteArrayOutputStream
import scala.collection.mutable.ListBuffer

/** A box that does not fit is reported on the warning channel, in words, and says which lines of the source built it
  * — the way TeX says "Overfull \hbox (3.6pt too wide) in paragraph at lines 31--48".
  */
class BoxWarningTests extends AnyFreeSpec with Matchers:

  private def processor(t: Typesetter, name: String | Null = null): Processor =
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.setSourceName(name)
    proc

  // Typeset `src` as one document and return its warnings and everything it wrote to standard output.
  private def warnings(src: String, name: String | Null = null, hsize: Double = 200.0): (List[String], String) =
    val t      = new HeadlessTypesetter
    val warned = ListBuffer.empty[String]
    val out    = new ByteArrayOutputStream

    t.warningSink = warned += _
    t.set("hsize", hsize)
    t.set("vsize", 1.0e9)
    Console.withOut(out) {
      processor(t, name).process(src)
      t.end()
    }
    (warned.toList, out.toString)

  "a picture wider than the measure names itself, its width, the measure and the paragraph's line" in {
    val (w, _) = warnings("\n\nsome text\n\\picture width:300pt height:20pt {}\nmore\n\n")
    withClue(w.toString)(w.size shouldBe 1)
    w.head should startWith("overfull line: a picture 300.00pt wide does not fit the 200.00pt measure in paragraph at line")
  }

  "a paragraph spanning several source lines gives a line range" in {
    val (w, _) = warnings("one\ntwo\n\\picture width:300pt height:20pt {}\nthree\nfour\n\n")
    w.size shouldBe 1
    w.head should include(" at lines 1--")
  }

  "a paragraph on one source line gives that line" in {
    val (w, _) = warnings("x\n\nlead \\picture width:300pt height:20pt {}\n\n")
    w.size shouldBe 1
    w.head should fullyMatch.regex(".* at lines? 3(--\\d+)?")
  }

  "a named source says which file" in {
    val (w, _) = warnings("x\n\nlead \\picture width:300pt height:20pt {}\n\n", name = "doc.script")
    w.head should endWith(" of doc.script")
  }

  "an overfull \\hbox to: names its line and how far it overflows" in {
    val (w, _) = warnings("first\n\n\\hbox to:10pt{ABCDEFGHIJ}\n\nlast\n\n")
    w.size shouldBe 1
    w.head should startWith("overfull \\hbox (50.00pt too wide)")
    w.head should endWith(" at line 3")
  }

  "an underfull \\hbox to: with glue that cannot stretch is reported underfull" in {
    val (w, _) = warnings("first\n\n\\hbox to:100pt{A\\hskip 5pt B}\n\nlast\n\n")
    w.size shouldBe 1
    w.head should startWith("underfull \\hbox (")
    w.head should include("too narrow, no glue can stretch)")
    w.head should endWith(" at line 3")
  }

  "an underfull \\vbox to: speaks of height, not width" in {
    val (w, _) = warnings("first\n\n\\vbox to:200pt{\\hbox{A}\\vskip 5pt \\hbox{B}}\n\nlast\n\n")
    w.size shouldBe 1
    w.head should startWith("underfull \\vbox (")
    w.head should include("too short")
  }

  "an overfull \\vbox to: speaks of height" in {
    val (w, _) = warnings("first\n\n\\vbox to:5pt{\\hbox{A}\\vskip 5pt \\hbox{B}}\n\nlast\n\n")
    w.size shouldBe 1
    w.head should startWith("overfull \\vbox (")
    w.head should include("too tall")
  }

  "a box that fits warns of nothing" in {
    val (w, out) = warnings("first\n\n\\hbox to:100pt{A\\hfil B}\n\nlast\n\n")
    w shouldBe empty
    out shouldBe empty
  }

  "nothing goes to standard output" in {
    val (w, out) = warnings("x\n\\picture width:300pt height:20pt {}\n\n\\hbox to:10pt{ABCDEFGHIJ}\n\n")
    w.size should be >= 2
    out shouldBe empty
  }

  "no warning carries an object identity or a class name" in {
    val (w, _) = warnings(
      "x\n\\picture width:300pt height:20pt {}\n\n\\hbox to:10pt{ABCDEFGHIJ}\n\n\\hbox to:100pt{A\\hskip 5pt B}\n\n" +
        "\\vbox to:5pt{\\hbox{A}\\vskip 5pt \\hbox{B}}\n\n",
    )
    w.size should be >= 4
    w.foreach { m =>
      m should not include "@"
      m should not include "io.github"
      m should not include "Builder"
    }
  }

  "an over-wide word names its text" in {
    val (w, _) = warnings("\n\nABCDEFGHIJKLMNOPQRSTUVWXYZABCDEFGHIJKLMNOPQRSTUVWXYZ\n\n")
    w.size shouldBe 1
    w.head should include("the text \"")
    w.head should not include "@"
  }

  "a two-pass document warns once, from the pass that is kept" in {
    val warned = ListBuffer.empty[String]
    var passes = 0
    val src    = "\\set seen {\\ref{later}}\\set currentlabel {42}\\label{later}\n\nx\n\\picture width:300pt height:20pt {}\n\n"

    Passes.untilStable() { () =>
      val t = new HeadlessTypesetter
      t.warningSink = warned += _
      t.set("hsize", 200.0)
      passes += 1
      t
    } { t =>
      processor(t).process(src)
      t.end()
    }

    passes shouldBe 2
    warned.size shouldBe 1
  }

  "a single-pass document warns once" in {
    val warned = ListBuffer.empty[String]

    Passes.untilStable() { () =>
      val t = new HeadlessTypesetter
      t.warningSink = warned += _
      t.set("hsize", 200.0)
      t
    } { t =>
      processor(t).process("x\n\\picture width:300pt height:20pt {}\n\n")
      t.end()
    }

    warned.size shouldBe 1
  }

  "text built by a macro is not mistaken for a source position" in {
    // the picture is set inside a macro body defined on line 1 and called on line 5; the warning names a line
    // of the document, not a line of the macro's text
    val (w, _) = warnings("\\def wide {\\picture width:300pt height:20pt {}}\n\n\n\nx \\wide\n\n")
    w.size shouldBe 1
    w.head should fullyMatch.regex(".* at lines? 5(--\\d+)?")
  }

  "SourceLoc.describe renders none, one line, a range, and a span across files" in {
    SourceLoc.describe(null, null) shouldBe ""
    SourceLoc.describe(SourceLoc(null, 4), SourceLoc(null, 4)) shouldBe " at line 4"
    SourceLoc.describe(SourceLoc(null, 4), SourceLoc(null, 9)) shouldBe " at lines 4--9"
    SourceLoc.describe(SourceLoc("a", 4), SourceLoc("a", 9)) shouldBe " at lines 4--9 of a"
    SourceLoc.describe(SourceLoc("a", 4), SourceLoc("b", 9)) shouldBe " from line 4 of a to line 9 of b"
    SourceLoc.describe(null, SourceLoc(null, 7)) shouldBe " at line 7"
  }

  "with no sink installed warnings reach standard error, not standard output" in {
    val t   = new HeadlessTypesetter
    val out = new ByteArrayOutputStream
    val err = new ByteArrayOutputStream

    t.set("hsize", 200.0)
    Console.withOut(out) {
      Console.withErr(err) {
        // the default sink writes through System.err, which Console.withErr does not redirect; swap it directly
        val saved = System.err

        System.setErr(new java.io.PrintStream(err, true))
        try
          processor(t).process("x\n\\picture width:300pt height:20pt {}\n\n")
          t.end()
        finally System.setErr(saved)
      }
    }

    out.toString shouldBe empty
    // other suites run in parallel and may write to the swapped stream too, so look for ours rather than the start
    err.toString should include("Warning: overfull line: a picture")
  }
