package io.github.edadma.texish.parser

import io.github.edadma.texish.{
  Box,
  HBox,
  HeadlessTypesetter,
  MatrixBox,
  RecordingGlyphTypesetter,
  RuleRecordingTypesetter,
  TexishException,
  Typesetter,
  VBox,
}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** LaTeX's `array` environment in math — column spec l/c/r with `|` rules, `&` and `\\`, `\hline` — and the
  * starred amsmath displays (`align*`, `gather*`, `equation*`) that wrap a block in a display of their own. */
class MathArrayEnvTests extends AnyFreeSpec with Matchers:

  private def run(t: HeadlessTypesetter, src: String): Unit =
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process(src)

  private class Capturing extends RecordingGlyphTypesetter:
    val added = scala.collection.mutable.ArrayBuffer[Box]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)

  private def matrices(b: Box): Vector[MatrixBox] = b match
    case m: MatrixBox => Vector(m)
    case h: HBox      => h.boxes.toVector.flatMap(matrices)
    case v: VBox      => v.boxes.toVector.flatMap(matrices)
    case _            => Vector.empty

  /** The one array built by `src`, and the typesetter it was built on. */
  private def arrayOf(src: String): (MatrixBox, Capturing) =
    val t = new Capturing
    run(t, src)
    val found = t.added.toVector.flatMap(matrices)
    found should not be empty
    (found.head, t)

  private def process(src: String): Unit =
    run(new HeadlessTypesetter, src)

  "the book's array of 1 + 2 + … + n over its reverse typesets as a two-row array" in {
    val (m, _) = arrayOf(
      "$$\\begin{array}{cccccccc} & 1 & + & 2 & + & \\cdots & + & n \\\\ " +
        "+ & n & + & (n - 1) & + & \\cdots & + & 1 \\end{array}$$",
    )
    m.toString should include("rows=2")
    m.toString should include("cols=8")
  }

  "an l column sets its cells flush left and an r column flush right" in {
    val (m, t) = arrayOf("$\\begin{array}{lr} 1 & 2 \\\\ 111 & 222 \\end{array}$")
    t.drawn = Nil
    t.draw(m)
    val ones = t.drawn.filter(_._1 == '1'.toInt).map(_._2)
    val twos = t.drawn.filter(_._1 == '2'.toInt).map(_._2)
    ones should have length 4
    twos should have length 4
    ones.min shouldBe (ones.head +- 1e-9) // the lone 1 starts where 111 starts
    twos.max shouldBe (twos.head +- 1e-9) // the lone 2 ends where 222 ends
    twos.min should be > ones.max
  }

  "a c column centres its cells" in {
    val (m, t) = arrayOf("$\\begin{array}{c} 1 \\\\ 111 \\end{array}$")
    t.drawn = Nil
    t.draw(m)
    val xs = t.drawn.filter(_._1 == '1'.toInt).map(_._2)
    xs.head shouldBe (xs(2) +- 1e-9) // the lone 1 sits over the middle 1 of 111 (all digits are one width)
  }

  "| in the spec and \\hline in the body draw rules" in {
    val (m, _) = arrayOf("$\\begin{array}{|c|c|} \\hline 1 & 2 \\\\ \\hline 3 & 4 \\\\ \\hline \\end{array}$")
    m.toString should include("rows=2")
    val rec = new RuleRecordingTypesetter
    rec.draw(m)
    rec.rules shouldBe 6 // three vertical rules and three horizontal

    val (plain, _) = arrayOf("$\\begin{array}{cc} 1 & 2 \\\\ 3 & 4 \\end{array}$")
    val none       = new RuleRecordingTypesetter
    none.draw(plain)
    none.rules shouldBe 0
    m.width should be > plain.width   // the rules take room across
    m.height should be > plain.height // and down
  }

  "a doubled || draws two rules" in {
    val (m, _) = arrayOf("$\\begin{array}{c||c} 1 & 2 \\end{array}$")
    val rec    = new RuleRecordingTypesetter
    rec.draw(m)
    rec.rules shouldBe 2
  }

  "an unknown column letter is an error naming it" in {
    val e = the[TexishException] thrownBy process("$\\begin{array}{cx} 1 & 2 \\end{array}$")
    e.getMessage should include("'x'")
  }

  "a row with more cells than the spec has columns is an error" in {
    the[TexishException] thrownBy process("$\\begin{array}{cc} 1 & 2 & 3 \\end{array}$")
  }

  "an \\hline in the middle of a row is an error" in {
    val e = the[TexishException] thrownBy process("$\\begin{array}{cc} 1 \\hline & 2 \\end{array}$")
    e.getMessage should include("hline")
  }

  "array outside math is an error" in {
    the[TexishException] thrownBy process("\\begin{array}{cc} 1 & 2 \\end{array}")
  }

  "a nested array inside a cell keeps its own cells" in {
    val (m, _) = arrayOf("$\\begin{array}{cc} 1 & \\begin{array}{cc} 2 & 3 \\end{array} \\\\ 4 & 5 \\end{array}$")
    m.toString should include("cols=2")
  }

  "align* sets an aligned block in a display of its own" in {
    val (m, _) = arrayOf("before\n\n\\begin{align*} a &= b \\\\ c &= d \\end{align*}\n\nafter")
    m.toString should include("rows=2")
  }

  "gather* and equation* set their body as a display" in {
    noException should be thrownBy process("\\begin{gather*} a = b \\\\ c = d \\end{gather*}")
    noException should be thrownBy process("\\begin{equation*} a = b \\end{equation*}")
  }

  "align* inside math is an error" in {
    the[TexishException] thrownBy process("$\\begin{align*} a &= b \\end{align*}$")
  }
