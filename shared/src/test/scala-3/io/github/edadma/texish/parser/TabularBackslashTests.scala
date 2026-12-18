package io.github.edadma.texish.parser

import io.github.edadma.texish.HeadlessTypesetter
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer

/** A literal backslash in a table: `\textbackslash` (and `\backslash`) by name anywhere, and `\\` inside a braced
  * group of a cell — `\mono{C:\\dir}` — which is the cell's text, not the end of the row. */
class TabularBackslashTests extends AnyFreeSpec with Matchers:

  private class Recording extends HeadlessTypesetter:
    val drawn = ArrayBuffer[String]()
    override def drawString(text: String, x: Double, y: Double): Unit = drawn += text

  private def drawn(src: String): String =
    val t       = new Recording
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    Console.withOut(new java.io.ByteArrayOutputStream) {
      proc.process("\\use{document}\n" + src + "\n")
      t.end()
    }
    t.drawn.mkString

  "\\\\ inside a braced group of a cell is a backslash, not a row end" in {
    val out = drawn("\\noindent\\tabular{ll}{raw & \\mono{raw\"C:\\\\dir\"} \\\\ next & row}")
    out should include("raw\"C:\\dir\"")
    out should include("next")
  }

  "\\textbackslash and \\backslash set a backslash in a cell and in running text" in {
    drawn("\\noindent\\tabular{l}{C:\\textbackslash dir \\\\ D:\\backslash x}") should (include("C:\\dir") and include("D:\\x"))
    drawn("\\noindent a\\textbackslash b") should include("a\\b")
  }

  "\\backslash still sets in math" in {
    noException should be thrownBy drawn("$A \\backslash B$")
  }

  "a \\\\ outside braces still ends the row" in {
    val out = drawn("\\noindent\\tabular{l}{one \\\\ two}")
    out should not include "\\"
  }
