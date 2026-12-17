package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The `glossary` package (packages/glossary.texish): entries declared once with `\glossaryentry`, uses marked with
  * `\gls` and its variants, and `\printglossary` setting only the used entries, sorted, each with the page it was
  * first used on — plus the macro-layer feature it relies on, optional parameters given by name at the call site.
  */
class GlossaryTests extends AnyFreeSpec with Matchers:

  private class RecordingTypesetter extends HeadlessTypesetter:
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    override def drawString(text: String, x: Double, y: Double): Unit = sheets.last += text
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]

  /** Run a document to a fixed point, returning each shipped sheet's text with the spaces removed. */
  private def run(src: String): Seq[String] =
    var out = Seq.empty[String]

    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new RecordingTypesetter } { case t: RecordingTypesetter =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        proc.process(src + "\n")
        t.end()
        out = t.sheets.map(_.mkString.replace(" ", "")).toSeq.filter(_.nonEmpty)
      }
    }

    out

  private val preamble =
    """\use{book}
      |\use{glossary}
      |\geometry twoside:off
      |\glossaryentry {compiler} {DEFCOMPILER reads \mono{source}.}
      |\glossaryentry term:{native code} {nativecode} {DEFNATIVE machine code.}
      |\glossaryentry term:actor plural:actores {actor} {DEFACTOR sends messages.}
      |\glossaryentry term:zebra sort:aardvark {zebra} {DEFZEBRA sorted first.}
      |\glossaryentry term:monad {monad} {DEFMONAD never used.}
      |\def glsfirstformat w {FIRST\w}
      |\mainmatter
      |""".stripMargin

  private def doc(body: String, back: String = "\\printglossary"): String =
    preamble + body + "\n\\backmatter\n" + back + "\n"

  private val text =
    """\chapter*{Intro}
      |A \gls{compiler} makes \gls{nativecode}. \Glspl{compiler} again.
      |\eject
      |Later an \gls{actor}, two \glspl{actor}, \Gls{nativecode} and a \gls{zebra}.
      |""".stripMargin

  "the first use is set by glsfirstformat, later uses plainly, with plurals and capitals" in {
    val pages = run(doc(text))
    pages.head should include("AFIRSTcompilermakesFIRSTnativecode.Compilersagain.")
    pages(1) should include("LateranFIRSTactor,twoactores,NativecodeandaFIRSTzebra.")
  }

  "the glossary prints only used entries, sorted, with definition and first page" in {
    val back = run(doc(text)).last
    back should include("Glossary")
    back should not include "DEFMONAD"
    back should not include "monad"
    // sorted by sort key: zebra (sorted as aardvark) first, then actor, compiler, native code
    val order = Seq("DEFZEBRA", "DEFACTOR", "DEFCOMPILER", "DEFNATIVE").map(back.indexOf)
    order.forall(_ >= 0) shouldBe true
    order shouldBe order.sorted
    back should include("compilerDEFCOMPILERreadssource.Firstusedonpage1.")
    back should include("actorDEFACTORsendsmessages.Firstusedonpage2.")
  }

  "pages:all lists every page, pages:none none" in {
    val all = run(doc(text, "\\printglossary pages:all")).last
    all should include("DEFCOMPILERreadssource.Page1.")
    all should include("DEFNATIVEmachinecode.Pages1–2.")
    val none = run(doc(text, "\\printglossary pages:none")).last
    none should include("DEFNATIVEmachinecode.")
    none should not include "Page"
    none should not include "Firstused"
  }

  "an undefined key prints a marker and warns, and is not in the glossary" in {
    val err   = new java.io.ByteArrayOutputStream
    val saved = System.err
    System.setErr(new java.io.PrintStream(err, true))
    val pages =
      try run(doc("\\chapter*{Intro}\nA \\gls{nosuchkey} here, a \\gls{compiler}.\n"))
      finally System.setErr(saved)
    pages.head should include("A??nosuchkeyhere")
    pages.last should not include "nosuchkey"
    err.toString should include("glossary entry 'nosuchkey' is not defined")
  }

  "with glossaryindex on, each use also files an index entry under the term" in {
    val pages = run(doc("\\global\\set glossaryindex {1}\n" + text, "\\printglossary\n\\printindex"))
    val index = pages.last
    index should include("Index")
    index should include("nativecode,1–2")
    index should include("zebra,2")
    index should not include "monad"
  }

  "a glossary with no uses prints only its heading" in {
    val back = run(doc("\\chapter*{Intro}\nNo terms.\n")).last
    back should include("Glossary")
    back should not include "DEF"
  }

  "a macro's optional parameters may be given by name at the call site" in {
    val src =
      """\def f [a:x] [b:y] t {<\a/\b/\t>}
        |\f b:2 a:{one two} {T} \f[q]{U} \f {V} \f a:k {W}
        |\f note:z
        |""".stripMargin
    val out = run(src).mkString
    out should include("<onetwo/2/T>")
    out should include("<q/y/U>")
    out should include("<x/y/V>")
    out should include("<k/y/W>")
    // a colon after a name that is not a declared parameter is ordinary text, read as the next argument
    out should include("<x/y/note:z>")
  }
