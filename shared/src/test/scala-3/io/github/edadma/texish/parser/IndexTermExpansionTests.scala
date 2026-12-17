package io.github.edadma.texish.parser

import io.github.edadma.texish.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** What `\index` files: the entry's text after expansion, as LaTeX's `\index` writes it. A term built inside a macro
  * files under what it computes to and merges with the same term written plainly, while font and markup commands
  * stay in it as markup. These run `\index` and `\printindex` over repeated passes and read the lines the index
  * prints, each as `[level:printed|pages]`, and read `\indexterm` as a value for what an entry expands to.
  */
class IndexTermExpansionTests extends AnyFreeSpec with Matchers:

  private class CapturingDocument(t: HeadlessTypesetter) extends DocumentMode(t):
    val shipped = new ArrayBuffer[VBox]
    override infix def add(box: Box): Unit =
      shipped += box.asInstanceOf[VBox]
      super.add(box)

  private def chars(b: Box): List[CharBox] = b match
    case c: CharBox     => List(c)
    case h: HBox        => h.boxes.toList.flatMap(chars)
    case l: LinkBox     => chars(l.box)
    case v: VerticalBox => v.boxes.toList.flatMap(chars)
    case _              => Nil

  private def spaced(b: Box): String = b match
    case c: CharBox     => c.text
    case h: HBox        => h.boxes.map(x => if x.isSpace then " " else spaced(x)).mkString
    case l: LinkBox     => spaced(l.box)
    case v: VerticalBox => v.boxes.map(spaced).mkString
    case _              => ""

  private val lineFormat = "\\def indexformat lvl num ttl pg {\\par[\\lvl:\\ttl|\\pg]}"

  private def pagesOf(src: String): Seq[Box] =
    var pages = Seq.empty[Box]

    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new HeadlessTypesetter } { case t: HeadlessTypesetter =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        val doc = new CapturingDocument(t)
        t.document = doc
        proc.process("\\use{document}\n" + lineFormat + "\n" + src + "\n")
        t.end()
        pages = doc.shipped.toSeq
      }
    }

    pages

  // the printed index, one bracketed line per term
  private def printed(src: String): String =
    val out = pagesOf(src + "\\eject\\printindex").map(spaced).mkString
    out.substring(out.indexOf('['))

  // whether the first page number of the first printed line is set bold: the character after the first `|`
  private def folioIsBold(src: String): Boolean =
    val cs = chars(pagesOf(src + "\\eject\\printindex").last)
    cs.flatMap(c => c.text.map(ch => (ch, c.font))).dropWhile(_._1 != '|').drop(1).head._2.style.contains("bold")

  private def count(s: String, part: String): Int = s.sliding(part.length).count(_ == part)

  private def run(src: String): StringHandler =
    val h    = new StringHandler
    val proc = new Processor(h)
    proc.process(src)
    h

  private def expanded(entry: String): String = Value.display(run(s"\\set x {\\indexterm{$entry}}").get("x"))

  "expansion" - {
    "a plain term is filed as written" in {
      expanded("kerning") shouldBe "kerning"
    }

    "a computed term is filed as what it computes" in {
      expanded("\\nth{\\seq{ADD rd, rs}}{1}") shouldBe "ADD"
    }

    "a variable is replaced by its value" in {
      Value.display(run("\\set w {ADD}\\set x {\\indexterm{\\w!sub}}").get("x")) shouldBe "ADD!sub"
    }

    "a macro parameter is substituted and a macro expands" in {
      val src = "\\def up s {\\upcase{\\s}}\\def f t {\\set x {\\indexterm{\\up{\\t}}}}\\f{add}"
      Value.display(run(src).get("x")) shouldBe "ADD"
    }

    "a command with no value stays written, with its arguments expanded" in {
      expanded("\\ttfamily ADD") shouldBe "\\ttfamily ADD"
      expanded("\\bold{\\upcase{add}}") shouldBe "\\bold{ADD}"
      expanded("a@\\ttfamily \\nth{\\seq{x y}}{2}") shouldBe "a@\\ttfamily y"
    }

    "a command name does not run into the letter after it" in {
      Value.display(run("\\set w {ADD}\\set x {\\indexterm{\\ttfamily \\w}}").get("x")) shouldBe "\\ttfamily ADD"
    }

    "a conditional chooses its text" in {
      expanded("\\if {\\= {1} {1}}yes\\else no\\fi") shouldBe "yes"
    }

    "a false conditional chooses its other branch" in {
      expanded("\\if {\\= {1} {2}}yes\\else no\\fi") shouldBe "no"
    }

    "a command that acts rather than yields a value is left written, not run" in {
      val h = run("\\set q {before}\\set x {\\indexterm{a\\set q {after}}}")
      Value.display(h.get("q")) shouldBe "before"
      Value.display(h.get("x")) should startWith("a\\set")
    }

    "an entry that expands to nothing is an error naming the cause" in {
      val e = intercept[TexishException](run("\\def blank {}\\set x {\\indexterm{\\blank}}"))
      e.getMessage should include("index term is empty")
    }

    "an entry that is empty before its subentry is an error" in {
      intercept[TexishException](run("\\set x {\\indexterm{!sub}}")).getMessage should include("index term is empty")
    }

    "a computed character is as live as a written one: ! splits a level, a quote protects it" in {
      Value.display(run("\\set w {a!b}\\set x {\\indexterm{\\w}}").get("x")) shouldBe "a!b"
      printed("\\set w {a!b}\\index{\\w}") should (include("[1:a|") and include("[2:b|1]"))
      printed("\\set w {a\"!b}\\index{\\w}") should (include("[1:a!b|1]") and not include "[2:")
      printed("\\index{{a!b}}") should (include("[1:a!b|1]") and not include "[2:")
    }

    "@ and | produced by expansion are read as makeindex reads them" in {
      printed("\\set w {zed@Z}\\index{\\w}") should include("[1:Z|1]")
      folioIsBold("\\set e {bold}\\index{term|\\e}") shouldBe true
      folioIsBold("\\index{term}") shouldBe false
    }
  }

  "the index merges by what a term expands to" - {
    "a term computed in a macro merges with the same term written plainly" in {
      val out = printed("\\def form asm {\\index{\\nth{\\seq{\\asm}}{1}}}\\form{ADD rd, rs}\\index{ADD}")
      count(out, "ADD|") shouldBe 1
      out should include("[1:ADD|1]")
    }

    "a computed term on different pages lists both pages in one line" in {
      val out = printed("\\def form asm {\\index{\\nth{\\seq{\\asm}}{1}}}\\form{ADD rd}\\eject\\index{ADD}")
      out should include("[1:ADD|1–2]")
      count(out, "ADD|") shouldBe 1
    }

    "a loop variable is expanded" in {
      val out = printed("\\for\\i{\\seq{beta alpha}}{\\index{\\i}}")
      out should include("[1:alpha|1]")
      out should include("[1:beta|1]")
      out.indexOf("alpha") should be < out.indexOf("beta")
    }

    "a loop variable merges with the plain term" in {
      val out = printed("\\for\\i{\\seq{beta}}{\\index{\\i}}\\index{beta}")
      count(out, "beta|") shouldBe 1
    }

    "a parameter used in a subentry files under the parameter's value" in {
      val out = printed("\\def reg n {\\index{registers!\\n}}\\reg{general}\\reg{zero}\\index{registers!general}")
      out should include("[1:registers|]")
      out should include("[2:general|1]")
      out should include("[2:zero|1]")
      count(out, "[1:registers") shouldBe 1
      count(out, "general|") shouldBe 1
    }

    "a computed term with an encapsulator keeps it" in {
      val out = printed("\\def form asm {\\index{\\nth{\\seq{\\asm}}{1}|bold}}\\form{ADD rd}\\eject\\index{ADD}")
      count(out, "ADD|") shouldBe 1
      out should include("[1:ADD|1, 2]")
      folioIsBold("\\def form asm {\\index{\\nth{\\seq{\\asm}}{1}|bold}}\\form{ADD rd}\\eject\\index{ADD}") shouldBe true
    }

    "a computed term with an explicit key and display keeps both" in {
      val out = printed("\\def form asm {\\index{add@\\nth{\\seq{\\asm}}{1}}}\\form{ADD rd}\\index{add}")
      count(out, "[1:") shouldBe 1
      out should include("[1:ADD|1]")
    }

    "markup, plain and computed spellings of one term are one entry" in {
      val src = "\\def form asm {\\index{\\nth{\\seq{\\asm}}{1}}}\\form{ADD rd}\\eject\\index{ADD}\\eject\\index{\\bfseries ADD}"
      val out = printed(src)
      count(out, "[1:") shouldBe 1
      out should include("|1–3]")
    }

    "the printed form is the earliest spelling that has markup, else the first" in {
      // plain first, marked second: the marked one prints
      val marked = pagesOf("\\index{XOR}\\eject\\index{\\bfseries XOR}\\eject\\printindex")
      val line   = marked.last
      chars(line).filter(_.text.contains("O")).map(_.font.style).exists(_.contains("bold")) shouldBe true

      // two different markups: the first one prints
      val twice = pagesOf("\\index{\\bfseries XOR}\\eject\\index{\\itshape XOR}\\eject\\printindex")
      val os    = chars(twice.last).filter(_.text.contains("O")).map(_.font.style)
      os.exists(_.contains("bold")) shouldBe true
      os.exists(_.contains("italic")) shouldBe false
    }

    "a computed term with markup around it is one entry with the plain term" in {
      val out = printed("\\def form asm {\\index{\\bfseries \\nth{\\seq{\\asm}}{1}}}\\form{ADD rd}\\index{ADD}")
      count(out, "[1:") shouldBe 1
    }

    "an all-small-caps term files under its source letters and merges with the plain term" in {
      expanded("\\allsmallcaps{TLB}") shouldBe "\\allsmallcaps{TLB}"
      val out = printed("\\index{\\allsmallcaps{TLB}}\\eject\\index{TLB}")
      count(out, "[1:") shouldBe 1
      out should include("TLB|1–2]")
    }

    "an all-small-caps term sorts by its capitals, not a lowercased form" in {
      val out = printed("\\index{\\allsmallcaps{TLB}}\\index{\\allsmallcaps{ASID}}\\index{\\smallcaps{PTE}}")
      out should include("ASID")
      out should include("TLB")
      out should include("PTE")
      out should not include "tlb"
      out should not include "asid"
    }
  }
