package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.texish.{HeadlessTypesetter, TexishException}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Errors raised by the host engine while handling a token are reported at that token's source position, the same way
  * language-level errors are — a failure from deep in the engine should still point at the script line that triggered
  * it.
  *
  * The engine raises a `TexishException` for a fault in the document. Anything else that escapes it is a defect in
  * texish, and is reported as such rather than as the author's mistake; see the last test.
  */
class ErrorReportingTests extends AnyFreeSpec with Matchers:

  def fixture(): (HeadlessTypesetter, Processor) =
    val t       = new HeadlessTypesetter
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  "engine errors gain the position of the token that triggered them" in {
    val (_, proc) = fixture()
    proc.registerPrimitive(
      "boom",
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          throw io.github.edadma.texish.TexishException("engine failure")
      },
    )
    val e = intercept[TexishException](proc.process("first line\n\\boom"))
    e.getMessage should include("engine failure")
    e.getMessage should not include "internal error" // the document is at fault, and is told so plainly
    e.pos should not be null
    e.pos.line shouldBe 2
  }

  "language errors keep their original position and are not re-wrapped" in {
    val (_, proc) = fixture()
    val e = intercept[TexishException](proc.process("\\vskip {nonsense}"))
    e.getMessage should include("\\vskip expects a dimension or glue")
    e.pos.line shouldBe 1
  }

  // A mistake in the document and a defect in texish are different failures and are reported differently. The
  // first is the author's to fix; the second is not, and blaming the document for it sends them hunting through
  // their source for a mistake that is not there.

  "an unexpected exception is reported as an internal error and keeps its cause" in {
    // Not a TexishException: this stands in for a defect in the engine — a null dereference in layout, say.
    val (_, proc) = fixture()
    val bug       = new IllegalStateException("index out of range")
    proc.registerPrimitive(
      "bug",
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit = throw bug
      },
    )
    val e = intercept[TexishException](proc.process("ok\n\\bug"))
    e.getMessage should include("internal error")
    e.getMessage should include("IllegalStateException") // the reader is told what actually failed
    e.getMessage should include("index out of range")
    e.pos.line shouldBe 2      // still located, so it is known which token provoked it
    e.getCause shouldBe bug    // and the stack trace that finds the bug is not thrown away
  }

  // \error is how a package refuses input in its own words: the message is expanded like \message's, the failure is
  // a document error (not an internal one), and it is located at the \error.

  "\\error stops with its expanded text as a document error at its position" in {
    val (_, proc) = fixture()
    val e = intercept[TexishException](proc.process("one\n\\set n {7}\\error{bad value \\n here}"))
    e.getMessage should include("bad value 7 here")
    e.getMessage should not include "internal error"
    e.pos.line shouldBe 2
  }

  "\\error inside a macro reports the macro's message, with the macro's argument expanded" in {
    val (_, proc) = fixture()
    val e = intercept[TexishException](
      proc.process("\\def check x {\\if {\\= {\\x} {ok}}\\else\\error{check: '\\x' is not ok}\\fi}\\check{ok}\\check{no}"),
    )
    e.getMessage should include("check: 'no' is not ok")
  }

  "\\error on a branch not taken does nothing" in {
    val (t, proc) = fixture()
    noException should be thrownBy proc.process("\\if {0}\\error{never}\\fi fine")
  }

  "a group never closed is an error at the brace that opened it" in {
    val (_, proc) = fixture()
    val e = intercept[TexishException](proc.process("first\nsecond {\\bfseries third\nfourth\nfifth"))
    e.getMessage should include("never closed")
    e.pos.line shouldBe 2
    e.pos.col shouldBe 8
  }

  "of several groups left open, the outermost is named" in {
    val (_, proc) = fixture()
    val e = intercept[TexishException](proc.process("a {b\n{c} {d\ne"))
    e.pos.line shouldBe 1
  }

  "an environment never ended is named" in {
    val (_, proc) = fixture()
    proc.process("\\newenvironment framed {[}{]}")
    val e = intercept[TexishException](proc.process("one\n\\begin{framed} two\nthree"))
    e.getMessage should include("\\begin{framed}")
    e.pos.line shouldBe 2
  }

  "balanced groups, and a group opened and closed inside a macro, are no error" in {
    val (_, proc) = fixture()
    noException should be thrownBy proc.process("\\def g x {{\\x}}a {b {c}} \\g{d} e")
  }

  "after an unclosed-group error the processor starts clean" in {
    val (_, proc) = fixture()
    an[TexishException] should be thrownBy proc.process("{ open")
    noException should be thrownBy proc.process("closed {x}")
  }
