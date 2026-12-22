package io.github.edadma.texish.parser

import io.github.edadma.texish.{Box, CharBox, Color, HBox, HeadlessTypesetter, PictureBox, PictureOp, TexishException, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** The `isbn` package (packages/isbn.texish): the EAN-13 symbol on the back of a book, written in the document
  * language.
  *
  * A wrong symbol looks as good as a right one, so the bars are checked three ways. Two symbols are the worked
  * examples printed with descriptions of the standard, module for module. Every other number is read back from the
  * rectangles actually drawn, by a decoder here that knows the digits by the widths of their bars and spaces and
  * shares nothing with the package's tables. And the demo's symbols were read by macOS's Vision barcode reader when
  * the package was written.
  */
class IsbnTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val pictures = ArrayBuffer[PictureBox]()
    override infix def add(box: Box): Typesetter =
      box match
        case pb: PictureBox => pictures += pb
        case _              =>
      super.add(box)

  private case class Bar(x: Double, y: Double, w: Double, h: Double, fill: Option[Color])
  private case class Label(text: String, x: Double, y: Double)
  private case class Drawing(pic: PictureBox, rects: Vector[Bar], labels: Vector[Label], handler: TypesetterHandler):
    def bits(name: String): String = Value.display(handler.get(name)).map(c => if c == '#' then '1' else '0')

  private val X = 0.33 * 72 / 25.4 // the module at full size, in points

  private def text(b: Box): String = b match
    case c: CharBox => c.text
    case h: HBox    => h.boxes.map(x => if x.isSpace then " " else text(x)).mkString
    case _          => ""

  private def run(src: String): Vector[Drawing] =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\use{isbn}\n" + src)
    t.pictures.toVector.map { pic =>
      val rects  = Vector.newBuilder[Bar]
      val labels = Vector.newBuilder[Label]
      var path   = Vector.empty[(Double, Double)]
      for op <- pic.displayList do
        op match
          case PictureOp.NewPath      => path = Vector.empty
          case PictureOp.MoveTo(x, y) => path :+= (x, y)
          case PictureOp.LineTo(x, y) => path :+= (x, y)
          case PictureOp.Paint(fill, _) =>
            val (xs, ys) = path.unzip
            rects += Bar(xs.min, ys.min, xs.max - xs.min, ys.max - ys.min, fill)
          case PictureOp.Place(box, _, x, y) => labels += Label(text(box), x, y)
          case _                             =>
      Drawing(pic, rects.result(), labels.result(), handler)
    }

  private def draw(src: String): Drawing =
    val ds = run(src)
    ds should have size 1
    ds.head

  private def error(src: String): String = intercept[TexishException](run(src)).getMessage

  // ---- A reader --------------------------------------------------------------------

  // A digit as space, bar, space, bar widths — the L pattern. G is the same read backwards, R the same with the
  // colours exchanged.
  private val Widths = Vector("3211", "2221", "2122", "1411", "1132", "1231", "1114", "1312", "1213", "3112")
  private val Lead =
    Vector("LLLLLL", "LLGLGG", "LLGGLG", "LLGGGL", "LGLLGG", "LGGLLG", "LGGGLL", "LGLGLG", "LGLGGL", "LGGLGL")
  private val Five = Vector("GGLLL", "GLGLL", "GLLGL", "GLLLG", "LGGLL", "LLGGL", "LLLGG", "LGLGL", "LGLLG", "LLGLG")

  /** The widths in modules of the bars and the spaces between them, from the first bar's left edge on. */
  private def runs(bars: Vector[Bar], x: Double): Vector[Int] =
    val edges = bars.flatMap(b => Vector(b.x, b.x + b.w))
    edges.zip(edges.tail).map { (a, b) =>
      val w = (b - a) / x
      w shouldBe (math.round(w).toDouble +- 1e-6) // every edge falls on a whole module
      math.round(w).toInt
    }

  private def side(widths: Seq[Int]): (Int, Char) =
    val s = widths.mkString
    val l = Widths.indexOf(s)
    if l >= 0 then (l, 'L')
    else
      val g = Widths.indexOf(s.reverse)
      withClue(s"no digit has the widths $s: ")(g should be >= 0)
      (g, 'G')

  private def main(d: Drawing, x: Double): Vector[Bar] = d.rects.tail.filter(_.x < 107 * x)
  private def addon(d: Drawing, x: Double): Vector[Bar] = d.rects.tail.filter(_.x > 107 * x)

  private def read(d: Drawing, x: Double = X): String =
    val rs = runs(main(d, x), x)
    rs should have length 59
    rs.sum shouldBe 95
    rs.take(3) shouldBe Vector(1, 1, 1)
    rs.slice(27, 32) shouldBe Vector(1, 1, 1, 1, 1)
    rs.drop(56) shouldBe Vector(1, 1, 1)
    val left  = rs.slice(3, 27).grouped(4).map(side).toVector
    val right = rs.slice(32, 56).grouped(4).map(ws => Widths.indexOf(ws.mkString)).toVector
    right.foreach(_ should be >= 0)
    val first = Lead.indexOf(left.map(_._2).mkString)
    first should be >= 0
    (first +: left.map(_._1)).mkString + right.mkString

  private def readFive(d: Drawing, x: Double = X): String =
    val rs = runs(addon(d, x), x)
    rs.sum shouldBe 47
    rs.take(3) shouldBe Vector(1, 1, 2)
    // four widths to a digit, and a one-module space and bar between digits
    val ds = (0 until 5).map(i => side(rs.slice(3 + 6 * i, 7 + 6 * i))).toVector
    for i <- 1 until 5 do rs.slice(1 + 6 * i, 3 + 6 * i) shouldBe Vector(1, 1)
    val n = ds.map(_._1)
    Five((3 * (n(0) + n(2) + n(4)) + 9 * (n(1) + n(3))) % 10) shouldBe ds.map(_._2).mkString
    n.mkString

  // ---- The published examples ------------------------------------------------------

  "the worked example of the standard, 4003994155486, is encoded module for module" in {
    draw("\\ean{4003994155486}").bits("eanvalue") shouldBe
      "101" + "0001101" + "0100111" + "0111101" + "0001011" + "0010111" + "0011101" + "01010" +
      "1100110" + "1001110" + "1001110" + "1011100" + "1001000" + "1010000" + "101"
  }

  "the worked example of the add-on, 54495, is encoded module for module" in {
    // its checksum is 159, so the pattern is that of 9: L L G L G
    draw("\\ean[addon:54495]{4003994155486}").bits("eanaddonvalue") shouldBe
      "1011" + "0110001" + "01" + "0100011" + "01" + "0011101" + "01" + "0001011" + "01" + "0111001"
  }

  // ---- Read back from the bars ------------------------------------------------------

  "the bars read back as the number" - {
    "an ISBN" in {
      read(draw("\\isbn{978-1-4028-9462-6}")) shouldBe "9781402894626"
    }
    "every first digit, which has no bars of its own" in {
      for d <- 0 to 9 do
        val twelve = s"${d}12345678906".take(12)
        val sum    = twelve.map(_.asDigit).zipWithIndex.map((v, i) => if i % 2 == 0 then v else 3 * v).sum
        read(draw(s"\\ean{$twelve}")) shouldBe twelve + (10 - sum % 10) % 10
    }
    "at 80 per cent, with the module that much smaller" in {
      read(draw("\\isbn[scale:0.8]{978-1-4028-9462-6}"), 0.8 * X) shouldBe "9781402894626"
    }
    "with an add-on for each of its ten checksums" in {
      val seen = (0 to 9).map { d =>
        val five = s"9000$d"
        readFive(draw(s"\\isbn[addon:$five]{978-1-4028-9462-6}")) shouldBe five
        (3 * (9 + d)) % 10
      }
      seen.toSet should have size 10
    }
    "an add-on that begins with a 0, as a price in pounds does" in {
      readFive(draw("\\isbn[addon:00999]{978-1-4028-9462-6}")) shouldBe "00999"
    }
    "the main symbol is the same beside an add-on" in {
      read(draw("\\isbn[addon:90000]{978-1-4028-9462-6}")) shouldBe "9781402894626"
    }
  }

  // ---- The check digit ---------------------------------------------------------------

  "the check digit" - {
    "is worked out when it is left off, and joins the printed number with a hyphen" in {
      val d = draw("\\isbn{978-0-306-40615}")
      read(d) shouldBe "9780306406157"
      d.labels.map(_.text) should contain("ISBN 978-0-306-40615-7")
    }
    "joins a number that ends in its hyphen without another" in {
      draw("\\isbn{978-0-306-40615-}").labels.map(_.text) should contain("ISBN 978-0-306-40615-7")
    }
    "joins with a space where the number is spaced, and with nothing where it is solid" in {
      draw("\\isbn{978 0 306 40615}").labels.map(_.text) should contain("ISBN 978 0 306 40615 7")
      draw("\\isbn{978030640615}").labels.map(_.text) should contain("ISBN 9780306406157")
    }
    "joins the number as it is written, not as the add-on is" in {
      draw("\\isbn[addon:90000]{978-0-306-40615}").labels.map(_.text) should contain("ISBN 978-0-306-40615-7")
    }
    "may be 0" in {
      // 9+3·7+8+0+0+0+0+0+0+0+0+3·4 = 50
      read(draw("\\isbn{978-0-00-000004}")) shouldBe "9780000000040"
    }
    "that is wrong stops the document, and says what it should be" in {
      val e = error("\\isbn{978-1-4028-9462-7}")
      e should include("check digit of 978-1-4028-9462-7 is 7")
      e should include("make it 6")
    }
    "is checked for \\ean too" in {
      error("\\ean{5901234123456}") should include("make it 7")
    }
  }

  // ---- What is refused ----------------------------------------------------------------

  "a number that is not one" - {
    "too few or too many digits" in {
      error("\\isbn{978-1-4028-94}") should include("has 10 digits")
      error("\\isbn{978-1-4028-9462-66}") should include("has 14 digits")
      error("\\isbn{}") should include("has 0 digits")
    }
    "a letter in it" in {
      error("\\isbn{978-1-4O28-9462-6}") should include("'O' is not a digit")
    }
    "an ISBN that does not begin with 978 or 979, which \\ean takes" in {
      error("\\isbn{5901234123457}") should include("978 or 979")
      read(draw("\\ean{5901234123457}")) shouldBe "5901234123457"
      read(draw("\\isbn{979-10-90636-07-1}")) shouldBe "9791090636071"
    }
    "an add-on that is not five digits" in {
      error("\\isbn[addon:9000]{978-1-4028-9462-6}") should include("five digits")
    }
    "an option there is not" in {
      error("\\isbn[size:2]{978-1-4028-9462-6}") should include("no option 'size'")
      error("\\isbn[0.8]{978-1-4028-9462-6}") should include("not written name:value")
    }
  }

  // ---- What is drawn --------------------------------------------------------------------

  "the drawing" - {
    "is the symbol and its quiet zones wide: 11 modules, 95 of bars, 7 more" in {
      val d = draw("\\isbn{978-1-4028-9462-6}")
      d.pic.width shouldBe (113 * X +- 1e-6)
      main(d, X).head.x shouldBe (11 * X +- 1e-6)
    }
    "with the add-on, has a gap of 9 modules, 47 of bars and 5 more" in {
      val d = draw("\\isbn[addon:90000]{978-1-4028-9462-6}")
      d.pic.width shouldBe (167 * X +- 1e-6)
      addon(d, X).head.x shouldBe (115 * X +- 1e-6)
    }
    "has bars 22.85mm long, the three pairs of guards five modules longer, all with one top" in {
      val bars = main(draw("\\isbn{978-1-4028-9462-6}"), X)
      val long = bars.zipWithIndex.collect { case (b, i) if b.h > 22.85 * 72 / 25.4 + X => i }
      long shouldBe Vector(0, 1, 14, 15, 28, 29)
      bars(5).h shouldBe (22.85 * 72 / 25.4 +- 1e-6)
      bars(0).h shouldBe (22.85 * 72 / 25.4 + 5 * X +- 1e-6)
      all(bars.map(b => b.y + b.h)) shouldBe (bars.head.y + bars.head.h +- 1e-6)
    }
    "takes a bar length of its own" in {
      main(draw("\\isbn[height:0.5in]{978-1-4028-9462-6}"), X)(5).h shouldBe (36.0 +- 1e-6)
    }
    "sets each digit under its own bars, the first out at the left" in {
      val ds = draw("\\isbn{978-1-4028-9462-6}").labels.filter(_.text.length == 1).sortBy(_.x)
      ds.map(_.text).mkString shouldBe "9781402894626"
      ds.head.x should be < 11 * X
      // the gap from one digit to the next is the seven modules of its bars
      (ds(2).x - ds(1).x) shouldBe (7 * X +- 1e-6)
      (ds(8).x - ds(7).x) shouldBe (7 * X +- 1e-6)
      // and across the middle guard, five more
      (ds(7).x - ds(6).x) shouldBe (12 * X +- 1e-6)
    }
    "has the ISBN over the bars, and \\ean has nothing there" in {
      val d = draw("\\isbn{978-1-4028-9462-6}")
      val l = d.labels.find(_.text.startsWith("ISBN")).get
      l.text shouldBe "ISBN 978-1-4028-9462-6"
      l.x shouldBe (58.5 * X +- 1e-6)
      val top = main(d, X).map(b => b.y + b.h).max
      l.y should be > top
      val e = draw("\\ean{9781402894626}")
      e.labels.filter(_.text.startsWith("ISBN")) shouldBe empty
      e.pic.height should be < d.pic.height
    }
    "is black on white, whatever the pen colour, since a pale symbol does not scan" in {
      val d = draw("\\color{white}\\isbn{978-1-4028-9462-6}")
      d.rects.head.fill shouldBe Some(Color("white"))
      all(d.rects.tail.map(_.fill)) shouldBe Some(Color("black"))
    }
    "takes other colours, and light:none paints no background" in {
      val d = draw("\\isbn[dark:navy light:none]{978-1-4028-9462-6}")
      d.rects should have length 30
      all(d.rects.map(_.fill)) shouldBe Some(Color("navy"))
    }
  }

  "the document variables set the default, and an option overrides one" in {
    val set = "\\set isbnscale {0.8}\\set isbnaddon {90000}"
    draw(s"$set\\isbn{978-1-4028-9462-6}").pic.width shouldBe (167 * 0.8 * X +- 1e-6)
    draw(s"$set\\isbn[scale:1]{978-1-4028-9462-6}").pic.width shouldBe (167 * X +- 1e-6)
  }

  "one symbol leaves nothing behind for the next" in {
    val ds = run("\\isbn[scale:0.8 addon:90000]{978-0-306-40615}\n\n\\isbn{978-1-4028-9462-6}")
    ds should have size 2
    ds(1).pic.width shouldBe (113 * X +- 1e-6)
    read(ds(1)) shouldBe "9781402894626"
  }

  "the number may come from a macro or a variable" in {
    read(draw("\\def bookisbn {978-1-4028-9462-6}\\isbn{\\bookisbn}")) shouldBe "9781402894626"
    read(draw("\\set bookisbn {978-1-4028-9462-6}\\isbn{\\bookisbn}")) shouldBe "9781402894626"
    val solid = draw("\\set bookisbn {9781402894626}\\isbn{\\bookisbn}")
    read(solid) shouldBe "9781402894626"
    solid.labels.map(_.text) should contain("ISBN 9781402894626")
  }

  "a number that begins with 0 keeps it, written at the call or in a macro" in {
    read(draw("\\ean{0012345678905}")) shouldBe "0012345678905"
    read(draw("\\def code {0012345678905}\\ean{\\code}")) shouldBe "0012345678905"
  }

  "it sets no space of its own in a line" in {
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.process("\\use{isbn}\\setbox probe \\hbox{\\isbn{978-1-4028-9462-6}}\\global\\set w {\\wd probe}")
    Value.number(handler.get("w")).get shouldBe (113 * X +- 1e-6)
  }

  "it goes on a back cover" in {
    noException should be thrownBy
      run("\\use{book}\\mainmatter body\n\n\\backcover[navy]{\\at anchor:southeast {200 36}{\\isbn{978-1-4028-9462-6}}}")
  }
