package io.github.edadma.texish.parser

import io.github.edadma.texish.{
  Box,
  Builder,
  DocumentMode,
  FloatBox,
  HBox,
  HeadlessTypesetter,
  InsertBox,
  MarginalBox,
  OverlayBox,
  VerticalBox,
}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Every primitive that sets a braced body as paragraphs breaks the body's LAST paragraph while the body's own
  * scope still stands, as `\vbox` does (see BoxParagraphScopeTests).
  *
  * `\parbox`, `\footnote`, `\marginalnote`, the float inserts, `\columns` and `\wrapbox` each processed the body
  * whole, braces included, and only then broke the paragraph -- so the closing brace had already restored the
  * enclosing `\leftskip`, `\rightskip`, `\parfillskip` and leading. `\parbox{176pt}{\centering …}` came out
  * justified, with no error, on the title page of every Gospel of John booklet.
  *
  * The reference for each primitive is the same body ending in an explicit `\par`, which was always broken inside
  * the scope and so always right. Without the `\par` the result must now be identical, box for box. Each case also
  * checks that the setting visibly changes the result, so an identical comparison cannot pass vacuously.
  */
class BodyParagraphScopeTests extends AnyFreeSpec with Matchers:

  private def render(src: String): String =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    t.document = new DocumentMode(t)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process(s"\\set hsize {200} \\set baselineskip {12} $src")
      t.paragraph()
    }
    t.mode.asInstanceOf[Builder].list.map(shape).mkString(" ")

  private def dims(b: Box): String = f"${b.height}%.3f/${b.width}%.3f"

  // The shape of a box tree: every box's class and size, recursing through lists and through the detached
  // content of footnotes, floats and marginal notes. Glue that a setting adds (a \leftskip) shows up as a box.
  private def shape(b: Box): String = b match
    case v: VerticalBox => s"V${dims(v)}[${v.boxes.map(shape).mkString(",")}]"
    case h: HBox        => s"H${dims(h)}[${h.boxes.map(shape).mkString(",")}]"
    case i: InsertBox   => s"Insert[${shape(i.content)}]"
    case f: FloatBox    => s"Float[${shape(f.content)}]"
    case m: MarginalBox => s"Margin[${shape(m.content)}]"
    case o: OverlayBox  => s"Overlay[${shape(o.content)}]"
    case o              => s"${o.getClass.getSimpleName}${dims(o)}"

  // Two paragraphs of four lines each at a 60pt measure, so leading and line shape both move visibly.
  private val text = "AAAAA BBBBB CCCCC DDDDD EEEEE FFFFF GGGGG HHHHH"
  private val body = s"$text\n\n$text"

  private val primitives: List[(String, String => String)] = List(
    // [b] keeps the box unwrapped (the default [c] lifts it in a RaiseBox, whose lines the shape cannot see);
    // the break happens before alignment, so the alignment is immaterial to what is tested
    "\\parbox"       -> (b => s"\\parbox[b]{60pt}{$b}"),
    "\\parbox [c]"   -> (b => s"\\parbox{60pt}{$b}"),
    "\\footnote"     -> (b => s"Word\\footnote{$b} more."),
    "\\marginalnote" -> (b => s"Word\\marginalnote{0}{60}{$b} more."),
    "\\topinsert"    -> (b => s"\\set hsize {60} \\topinsert{$b}"),
    "\\botinsert"    -> (b => s"\\set hsize {60} \\botinsert{$b}"),
    "\\columns"      -> (b => s"\\set hsize {130} \\columns{2}{$b}"),
    "\\wrapbox"      -> (b => s"\\wrapbox{l}{60}{$b}\\noindent Text beside the figure."),
  )

  private val settings: List[(String, String)] = List(
    "leading"    -> "\\set baselineskip {40} ",
    "centering"  -> "\\set leftskip {0 plus 1fil}\\set rightskip {0 plus 1fil}\\set parfillskip {0}",
    "hangindent" -> "\\set hangindent {20} \\set hangafter {0}",
  )

  // the [c] parbox shows only its overall size, so of the three settings only the leading is visible through it
  for (name, call) <- primitives; (what, setting) <- settings if name != "\\parbox [c]" || what == "leading" do
    s"$name: a $what setting inside the body governs its last paragraph" in {
      val reference = render(call(s"$setting$body\\par"))
      val tested    = render(call(s"$setting$body"))
      val unset     = render(call(body))

      reference should not be unset // the setting has a visible effect, so the next line can fail
      tested shouldBe reference
    }

  "\\centering in a \\parbox centres the last line, as on the booklet title pages" in {
    val src =
      "\\def centering {\\set leftskip {0 plus 1fil}\\set rightskip {0 plus 1fil}\\set parfillskip {0}}" +
        s"\\parbox[b]{60pt}{\\centering $text AB}"
    render(src) should not be render(src.replace("\\centering ", ""))
    render(src) shouldBe render(src.replace("AB}", "AB\\par}"))
  }

  "an unbraced body is unaffected" in {
    // \columns with a single-token body: nothing to split, and the result is the plain one
    render("\\columns{2}A") shouldBe render("\\columns{2}{A}")
  }
