package io.github.edadma.texish.parser

import io.github.edadma.texish.{DocumentMode, HeadlessTypesetter, TexishException}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** `\cases` is plain TeX's: its first column is math and its second is TEXT (roman, after a quad), in which `$…$`
  * opens inline math as usual — `\cases{ a & if $b = 0$, \cr … & otherwise. }`. `\begin{cases}` is amsmath's: both
  * columns are math, and words go in `\text{…}`. A `$` that cannot open or close math where it stands (inside a
  * math cell, a script, a braced sub-formula) is an ordinary positioned error — before 0.34.1 the plain-TeX gcd
  * definition below crashed the engine with `NotImplementedError` from `ParagraphMode.result`.
  */
class MathCasesTests extends AnyFreeSpec with Matchers:

  /** A stub typesetter that records what the shipped pages draw through each seam. */
  private class Recording extends HeadlessTypesetter:
    var glyphs: List[Int]     = Nil
    var strings: List[String] = Nil

    override def drawGlyph(font: RenderFont, glyph: Int, x: Double, y: Double): Unit = glyphs = glyphs :+ glyph
    override def drawString(text: String, x: Double, y: Double): Unit                = strings = strings :+ text

  private def render(src: String): Recording =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    t.document = new DocumentMode(t)
    Console.withOut(new java.io.ByteArrayOutputStream)(proc.process("\\set raggedbottom {1}\n" + src + "\n"))
    t.end()
    t

  private val italic = Map('a' -> 0x1D44E, 'b' -> 0x1D44F, 'f' -> 0x1D453, 'i' -> 0x1D456, 'o' -> 0x1D45C)

  private def mathLetter(r: Recording, c: Char): Int = r.glyphs.count(g => g == c.toInt || g == italic(c))

  private val gcd =
    "$$ \\gcd(a, b) = \\cases{ a & if $b = 0$, \\cr \\gcd(b, a \\bmod b) & otherwise. } $$"

  "the plain-TeX gcd definition, which used to crash the engine, renders" in {
    noException should be thrownBy render(gcd)
  }

  "\\cases sets its second column as upright text, with inline math inside it" in {
    val r    = render(gcd)
    val text = r.strings.mkString(" ")

    text should include("if")
    text should include("otherwise.")
    mathLetter(r, 'i') shouldBe 0 // "if" and "otherwise" are words, not italic variables
    mathLetter(r, 'f') shouldBe 0
    r.glyphs.count(_ == italic('o')) shouldBe 0 // (an upright o is \bmod's)
    r.strings.exists(_.contains("b")) shouldBe false // $b = 0$ inside the text column is math
    mathLetter(r, 'b') shouldBe 4                    // gcd(a, b), b = 0, gcd(b, a mod b)
    r.glyphs.count(_ == '='.toInt) shouldBe 2       // the definition's = and the text column's b = 0
  }

  "\\cases's first column is still math" in {
    val r = render("$\\cases{ a & if \\cr c & otherwise }$")
    mathLetter(r, 'a') shouldBe 1
    r.strings.mkString(" ") should include("if")
  }

  "\\begin{cases} is amsmath's: both columns math, words through \\text" in {
    val plain = render("$$\\begin{cases} a & b = 0 \\\\ c & d \\end{cases}$$")
    mathLetter(plain, 'b') shouldBe 1
    plain.strings.mkString shouldBe ""

    val worded = render("$$\\begin{cases} a & \\text{if } b = 0 \\\\ c & \\text{otherwise} \\end{cases}$$")
    worded.strings.mkString(" ") should include("if")
    worded.strings.mkString(" ") should include("otherwise")
    mathLetter(worded, 'b') shouldBe 1
    mathLetter(worded, 'i') shouldBe 0
  }

  "a $ inside a math cell, script or brace group is a positioned error, never a crash" in {
    for src <- Seq(
        "$$\\begin{cases} a & if $b = 0$ \\end{cases}$$",
        "$$\\matrix{ a & $b$ }$$",
        "$x^{$y$}$",
        "$a {b $ c}$",
        "$\\frac{$a$}{b}$",
      )
    do
      val e = the[TexishException] thrownBy render(src)
      withClue(src) {
        e.pos should not be null
        e.getMessage should include("$")
      }
  }

  "an unbraced math argument is one character, as in TeX: \\frac12 is a half" in {
    // before, \frac took the whole run `12` as its numerator and the closing `$` as its denominator
    val r = render("$\\frac12 + \\sqrt2x$")
    r.glyphs.count(_ == '1'.toInt) shouldBe 1
    r.glyphs.count(_ == '2'.toInt) shouldBe 2
    r.glyphs.count(g => g == 'x'.toInt || g == 0x1D465) shouldBe 1
  }

  "\\eqno still takes its whole unbraced number, (12) and not (" in {
    val r = render("$$x \\eqno(12)$$")
    Seq('(', '1', '2', ')').map(c => r.glyphs.count(_ == c.toInt)) shouldBe Seq(1, 1, 1, 1)
  }

  "no input reaches an unimplemented mode result" in {
    // each of these once popped a mode it had not pushed; whatever they do now, they must not throw an Error
    for src <- Seq(
        gcd,
        "$\\text{$$x$$}$",
        "$\\cases{ a & $$x$$ }$",
        "\\hbox{$$x$$}",
        "\\vbox{$$x$$}",
        "$\\hbox{a\\par b}$",
        "$$a$",
        "$a$$",
      )
    do
      try render(src)
      catch case _: TexishException => ()
  }
