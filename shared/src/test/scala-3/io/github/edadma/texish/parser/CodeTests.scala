package io.github.edadma.texish.parser

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.highlighter.Token as HlToken
import io.github.edadma.path.Path
import io.github.edadma.texish.{Box, CharBox, CodeHighlight, Color, HBox, HeadlessTypesetter, TexishException, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Syntax-highlighted code listings: `\code[lang]{…}`, the `code` environment, and the CodeHighlight bridge that
  * turns a language's tokens into coloured runs. Listings are set in the JetBrains Mono face; the default theme is
  * a light one (its ink reads on a white page).
  */
class CodeTests extends AnyFreeSpec with Matchers:

  private class Capture extends HeadlessTypesetter:
    val added = ArrayBuffer[Box]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)

  private def fixture(): (Capture, Processor) =
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    (t, proc)

  private def lineBoxes(t: Capture): Seq[HBox] = t.added.collect { case h: HBox => h }.toSeq

  "the CodeHighlight bridge" - {
    "bundles a starter set of grammars" in {
      CodeHighlight.availableLanguages should contain allOf ("scala", "python", "json", "bash", "texish")
    }

    "tokenizes a known language into coloured runs, keyword distinct from default" in {
      val Right(hl) = CodeHighlight.forLanguage("scala"): @unchecked
      val lines     = CodeHighlight.styledLines(hl, CodeHighlight.themes("onelight"), "val x = 42")
      lines.length shouldBe 1
      val texts = lines.head.map(_.text).mkString
      texts shouldBe "val x = 42" // run texts reproduce the source line
      val colours = lines.head.filter(_.text.trim.nonEmpty).map(_.color).distinct
      colours.length should be > 1 // not every token is the default colour
    }

    "reports an unknown language rather than guessing" in {
      CodeHighlight.forLanguage("no-such-lang").isLeft shouldBe true
    }
  }

  "tokenizer readOptionalRawBracket" - {
    "reads a [bracketed] argument and leaves the reader at the brace body" in {
      val tok = Tokenizer("[scala]{code}")
      tok.readOptionalRawBracket() shouldBe Some("scala")
      tok.readRawGroup() shouldBe Some("code")
    }

    "returns None when there is no opening bracket" in {
      Tokenizer("{code}").readOptionalRawBracket() shouldBe None
    }
  }

  "\\code without a language" - {
    "sets one plain line box per source line in the code face" in {
      val (t, proc) = fixture()
      proc.process("\\code{plain text}")
      val line = lineBoxes(t).head
      line.boxes.length shouldBe 1
      val cb = line.boxes.head.asInstanceOf[CharBox]
      cb.text shouldBe "plain text"
      cb.font.typeface shouldBe "jetbrains"
    }

    "keeps // literal in the body (read raw)" in {
      val (t, proc) = fixture()
      proc.process("\\code{a // b}")
      lineBoxes(t).head.boxes.head.asInstanceOf[CharBox].text shouldBe "a // b"
    }
  }

  "\\code with a language" - {
    "highlights, splitting the line into several coloured runs" in {
      val (t, proc) = fixture()
      proc.process("\\code[scala]{val x = 42}")
      val line = lineBoxes(t).head
      line.boxes.length should be > 1 // highlighting split the line into runs
      line.boxes.head.asInstanceOf[CharBox].font.typeface shouldBe "jetbrains"
    }

    "colours the keyword with the theme's keyword colour" in {
      val (t, proc) = fixture()
      proc.process("\\code[scala]{val x = 42}")
      val cbs = lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox])
      val valBox = cbs.find(_.text == "val").getOrElse(fail("no 'val' run"))
      valBox.color shouldBe Color("#a626a4") // OneLight keyword
    }

    "reports an unknown language as an error" in {
      val (_, proc) = fixture()
      a[TexishException] should be thrownBy proc.process("\\code[nope]{x}")
    }
  }

  "python" - {
    "colours a comment and a string by their own categories" in {
      val (t, proc) = fixture()
      proc.process("\\set codelang {python}\n\\begin{code}\n# a note\nx = \"hi\"\n\\end{code}")
      val theme = io.github.edadma.highlighter.Theme.OneLight
      val lines = lineBoxes(t).map(_.boxes.map(_.asInstanceOf[CharBox]))
      lines.head.filter(_.text.trim.nonEmpty).map(_.color).distinct shouldBe Seq(Color(theme.comment))
      lines(1).find(_.text.contains("hi")).getOrElse(fail("no 'hi' run")).color shouldBe Color(theme.string)
    }
  }

  "sysl" - {
    "is bundled" in {
      CodeHighlight.availableLanguages should contain("sysl")
    }

    "colours a string literal's quotes with the string, not as punctuation" in {
      val (t, proc) = fixture()
      proc.process("\\code[sysl]{print(\"Hello\")}")
      val cbs    = lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox])
      val string = Color(io.github.edadma.highlighter.Theme.OneLight.string)
      cbs.filter(_.text.contains("\"")).map(_.color).distinct shouldBe Seq(string)
      cbs.find(_.text.contains("Hello")).getOrElse(fail("no 'Hello' run")).color shouldBe string
    }

    "colours a declaration keyword with the theme's keyword colour" in {
      val (t, proc) = fixture()
      proc.process("\\code[sysl]{var width = 6}")
      val cbs = lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox])
      cbs.find(_.text == "var").getOrElse(fail("no 'var' run")).color shouldBe Color("#a626a4")
    }

    "keeps a nested block comment open until its outermost close" in {
      val (t, proc) = fixture()
      proc.process("\\code[sysl]{/* a /* b */ c */ var x}")
      val cbs     = lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox])
      val comment = Color(io.github.edadma.highlighter.Theme.OneLight.comment)
      cbs.find(_.text.contains("c")).getOrElse(fail("no 'c' run")).color shouldBe comment
      cbs.find(_.text == "var").getOrElse(fail("no 'var' run")).color shouldBe Color("#a626a4")
    }

    "colours the body of a text block as a string across lines" in {
      val (t, proc) = fixture()
      proc.process("\\code[sysl]{val s = \"\"\"\nhello\n\"\"\"}")
      val lines  = lineBoxes(t)
      val string = Color(io.github.edadma.highlighter.Theme.OneLight.string)
      val hello  = lines(1).boxes.map(_.asInstanceOf[CharBox]).find(_.text.contains("hello"))
      hello.getOrElse(fail("no 'hello' run")).color shouldBe string
    }
  }

  "avin" - {
    "is bundled" in {
      CodeHighlight.availableLanguages should contain("avin")
    }

    "distinguishes keywords, strings, interpolations and comments" in {
      val (t, proc) = fixture()
      proc.process("\\code[avin]{val s = s\"a${x}b\" // note\nwhile x do match}")
      val theme = io.github.edadma.highlighter.Theme.OneLight
      val first = lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox])
      val kw    = first.find(_.text == "val").getOrElse(fail("no 'val' run")).color
      val str   = first.find(_.text.contains("b")).getOrElse(fail("no string run")).color
      val com   = first.find(_.text.contains("note")).getOrElse(fail("no comment run")).color
      com shouldBe Color(theme.comment)
      kw should not be com
      str should not be kw
      first.find(_.text.contains("$")).getOrElse(fail("no interpolation run")).color should not be str
      val second = lineBoxes(t)(1).boxes.map(_.asInstanceOf[CharBox])
      second.find(_.text == "while").getOrElse(fail("no 'while'")).color shouldBe kw
      second.find(_.text == "match").getOrElse(fail("no 'match'")).color shouldBe kw
    }

    "colours every name a binding defines, and the word operators" in {
      val toks = tokensOf("avin", "var lo, hi = 0, 10\nval g, _ = f()\nif a and not b then x div y")
      for n <- Seq("lo", "hi", "g") do scopesOf(toks, n) should contain("variable.other.definition.avin")
      scopesOf(toks, "_") should contain("variable.language.placeholder.avin")
      for w <- Seq("and", "not", "div") do scopesOf(toks, w) should contain("keyword.operator.word.avin")
    }
  }

  /** Every token of `code` highlighted as `lang`, in source order across lines. */
  private def tokensOf(lang: String, code: String): Seq[HlToken] =
    val Right(hl) = CodeHighlight.forLanguage(lang): @unchecked
    hl.tokens(code).flatten

  /** The scope stack of the first token whose text is exactly `text`. */
  private def scopesOf(tokens: Seq[HlToken], text: String): List[String] =
    tokens.find(_.text == text).getOrElse(fail(s"no token '$text' in ${tokens.map(_.text).mkString("|")}")).scopes

  /** The grammar's load warnings other than an include of a grammar texish does not bundle: a regex the engine
    * could not compile, or an include naming an entry the grammar lacks. */
  private def ownLoadWarnings(lang: String): List[String] =
    val Right(hl) = CodeHighlight.forLanguage(lang): @unchecked
    hl.tokens("x")
    hl.loadWarnings.filterNot(_.matches("include skipped: .* no grammar with scope name .* is loaded"))

  "c" - {
    val kr =
      """#include <stdio.h>
        |
        |/* print Fahrenheit-Celsius table */
        |main()
        |{
        |    int fahr, celsius;
        |    int lower, upper, step;
        |
        |    lower = 0;
        |    upper = 300;
        |    step = 20;
        |
        |    fahr = lower;
        |    while (fahr <= upper) {
        |        celsius = 5 * (fahr-32) / 9;
        |        printf("%d\t%d\n", fahr, celsius);
        |        fahr = fahr + step;
        |    }
        |}""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("c")
      ownLoadWarnings("c") shouldBe empty
    }

    "scopes the K&R temperature loop" in {
      val toks = tokensOf("c", kr)
      scopesOf(toks, "include") should contain("keyword.control.directive.include.c")
      scopesOf(toks, "stdio.h") should contain("string.quoted.other.lt-gt.include.c")
      scopesOf(toks, " print Fahrenheit-Celsius table ") should contain("comment.block.c")
      scopesOf(toks, "main") should contain("entity.name.function.c")
      scopesOf(toks, "int") should contain("storage.type.built-in.primitive.c")
      scopesOf(toks, "while") should contain("keyword.control.c")
      scopesOf(toks, "300") should contain("constant.numeric.decimal.c")
      scopesOf(toks, "printf") should contain("entity.name.function.c")
    }

    "scopes printf's format specifiers and escapes inside its string" in {
      val toks   = tokensOf("c", "printf(\"%d\\t%d\\n\", fahr, celsius);")
      val inside = toks.dropWhile(_.text != "\"").drop(1).takeWhile(_.text != "\"")
      inside.map(_.text) shouldBe Seq("%d", "\\t", "%d", "\\n")
      inside.foreach(_.scopes should contain("string.quoted.double.c"))
      scopesOf(toks, "%d") should contain("constant.other.placeholder.c")
      scopesOf(toks, "\\t") should contain("constant.character.escape.c")
      scopesOf(toks, "\\n") should contain("constant.character.escape.c")
    }
  }

  "java" - {
    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("java")
      ownLoadWarnings("java") shouldBe empty
    }

    "scopes a call, its operands, a string and a trailing comment" in {
      val toks = tokensOf("java", "System.out.println(1 + 2 + \" apples\");    // 3 apples")
      scopesOf(toks, "println") should contain("entity.name.function.java")
      scopesOf(toks, "1") should contain("constant.numeric.decimal.java")
      scopesOf(toks, "+") should contain("keyword.operator.arithmetic.java")
      scopesOf(toks, " apples") should contain("string.quoted.double.java")
      scopesOf(toks, " 3 apples") should contain("comment.line.double-slash.java")
    }
  }

  "b" - {
    val hello =
      """main( ) {
        |  extrn a, b, c;
        |  putchar(a); putchar(b); putchar(c); putchar('!*n');
        |}
        |a 'hell';
        |b 'o, w';
        |c 'orld';""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("b")
      ownLoadWarnings("b") shouldBe empty
    }

    "scopes the tutorial's hello-world" in {
      val toks = tokensOf("b", hello)
      scopesOf(toks, "main") should contain("entity.name.function.b")
      scopesOf(toks, "extrn") should contain("storage.modifier.b")
      scopesOf(toks, "putchar") should contain("entity.name.function.b")
      scopesOf(toks, "hell") should contain("string.quoted.single.b")
      scopesOf(toks, "o, w") should contain("string.quoted.single.b")
      scopesOf(toks, "orld") should contain("string.quoted.single.b")
      scopesOf(toks, "!") should contain("string.quoted.single.b")
      scopesOf(toks, "*n") should (contain("constant.character.escape.b") and contain("string.quoted.single.b"))
    }

    "scopes keywords, comments, B's assignment operators, octal numbers and string escapes" in {
      val toks = tokensOf("b", "/* sum */ while (i) if (x) s =+ 010; else goto l; t = \"a*tb\";")
      scopesOf(toks, " sum ") should contain("comment.block.b")
      scopesOf(toks, "while") should contain("keyword.control.b")
      scopesOf(toks, "if") should contain("keyword.control.b")
      scopesOf(toks, "goto") should contain("keyword.control.b")
      scopesOf(toks, "=+") should contain("keyword.operator.assignment.compound.b")
      scopesOf(toks, "010") should contain("constant.numeric.integer.octal.b")
      scopesOf(toks, "*t") should (contain("constant.character.escape.b") and contain("string.quoted.double.b"))
      scopesOf(toks, "=") should contain("keyword.operator.assignment.b")
    }

    "does not take more than four characters for a character constant" in {
      val toks = tokensOf("b", "x = 'abcde';")
      toks.flatMap(_.scopes).filter(_.startsWith("string.")) shouldBe empty
    }
  }

  "scheme" - {
    val gcd =
      """(define (gcd a b)
        |  (if (= b 0)
        |      a
        |      (gcd b (remainder a b))))""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("scheme")
      ownLoadWarnings("scheme") shouldBe empty
    }

    "scopes SICP's gcd" in {
      val toks = tokensOf("scheme", gcd)
      scopesOf(toks, "define") should contain("keyword.control.definition.scheme")
      toks.find(_.text == "gcd").get.scopes should contain("entity.name.function.scheme")
      scopesOf(toks, "if") should contain("keyword.control.scheme")
      scopesOf(toks, "0") should contain("constant.numeric.scheme")
      scopesOf(toks, "remainder") should contain("support.function.scheme")
      scopesOf(toks, "(") should contain("punctuation.section.list.begin.scheme")
    }

    "colours it in the theme: keyword, function name and number distinct" in {
      val (t, proc) = fixture()
      proc.process(s"\\code[scheme]{$gcd}")
      val theme = io.github.edadma.highlighter.Theme.OneLight
      val lines = lineBoxes(t).map(_.boxes.map(_.asInstanceOf[CharBox]))
      lines.map(_.map(_.text).mkString) shouldBe gcd.linesIterator.toSeq
      lines.head.find(_.text == "define").get.color shouldBe Color(theme.keyword)
      lines.head.find(_.text == "gcd").get.color shouldBe Color(theme.function)
      lines(1).find(_.text == "0").get.color shouldBe Color(theme.number)
    }

    "makes a form a keyword only where it opens a list" in {
      val toks = tokensOf("scheme", "(map list do)")
      scopesOf(toks, "map") should contain("support.function.scheme")
      toks.filter(t => t.text.contains("list") || t.text.contains("do")).flatMap(_.scopes)
        .filter(s => s.startsWith("keyword.") || s.startsWith("support.")) shouldBe empty
    }

    "keeps digits glued to a name in the name" in {
      val toks = tokensOf("scheme", "(1+ x2 -1 1/2 #x1F 3.5e2)")
      toks.filter(t => t.text.contains("1+") || t.text.contains("x2")).flatMap(_.scopes)
        .filter(_.startsWith("constant.numeric")) shouldBe empty
      for n <- Seq("-1", "1/2", "3.5e2") do scopesOf(toks, n) should contain("constant.numeric.scheme")
      scopesOf(toks, "#x1F") should contain("constant.numeric.radix.scheme")
    }

    "scopes comments, strings, characters, booleans and quoted symbols" in {
      val toks = tokensOf(
        "scheme",
        "; note\n#| a #| nested |# still |# (display \"hi\\n\") #\\space #\\a #t #false 'sym `(a ,b ,@c) #;(skip)",
      )
      scopesOf(toks, " note") should contain("comment.line.semicolon.scheme")
      scopesOf(toks, " still ") should contain("comment.block.scheme")
      scopesOf(toks, "display") should contain("support.function.scheme")
      scopesOf(toks, "hi") should contain("string.quoted.double.scheme")
      scopesOf(toks, "\\n") should (contain("constant.character.escape.scheme") and contain("string.quoted.double.scheme"))
      scopesOf(toks, "#\\space") should contain("constant.character.scheme")
      scopesOf(toks, "#\\a") should contain("constant.character.scheme")
      scopesOf(toks, "#t") should contain("constant.language.boolean.scheme")
      scopesOf(toks, "#false") should contain("constant.language.boolean.scheme")
      scopesOf(toks, "sym") should contain("constant.other.symbol.scheme")
      scopesOf(toks, ",@") should contain("keyword.operator.quote.scheme")
      scopesOf(toks, "#;") should contain("comment.datum.scheme")
    }

    "names a variable bound by define without parentheses" in {
      val toks = tokensOf("scheme", "(define tolerance 0.001)")
      scopesOf(toks, "tolerance") should contain("variable.other.definition.scheme")
      scopesOf(toks, "0.001") should contain("constant.numeric.scheme")
    }
  }

  "lisp" - {
    val gcd =
      """(defun my-gcd (a b)
        |  "Euclid's algorithm."
        |  (if (zerop b)
        |      a
        |      (my-gcd b (mod a b))))""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("lisp")
      ownLoadWarnings("lisp") shouldBe empty
    }

    "scopes a defun" in {
      val toks = tokensOf("lisp", gcd)
      scopesOf(toks, "defun") should contain("keyword.control.definition.lisp")
      scopesOf(toks, "my-gcd") should contain("entity.name.function.lisp")
      scopesOf(toks, "Euclid's algorithm.") should contain("string.quoted.double.lisp")
      scopesOf(toks, "if") should contain("keyword.control.lisp")
      scopesOf(toks, "zerop") should contain("support.function.lisp")
      scopesOf(toks, "mod") should contain("support.function.lisp")
    }

    "matches operators and constants in any case, as the reader folds them" in {
      val toks = tokensOf("lisp", "(DEFUN F () (IF NIL T (Car x)))")
      scopesOf(toks, "DEFUN") should contain("keyword.control.definition.lisp")
      scopesOf(toks, "IF") should contain("keyword.control.lisp")
      scopesOf(toks, "NIL") should contain("constant.language.lisp")
      scopesOf(toks, "T") should contain("constant.language.lisp")
      scopesOf(toks, "Car") should contain("support.function.lisp")
    }

    "scopes keyword symbols, function quotes, characters, comments and format directives" in {
      val toks = tokensOf(
        "lisp",
        "; note\n#| a #| b |# c |# (mapcar #'1+ '(1 2)) (make-array 3 :initial-element #\\Space) (format t \"~a~%\" x)",
      )
      scopesOf(toks, " note") should contain("comment.line.semicolon.lisp")
      scopesOf(toks, " c ") should contain("comment.block.lisp")
      scopesOf(toks, "#'") should contain("keyword.operator.quote.function.lisp")
      scopesOf(toks, "1+") should contain("entity.name.function.lisp")
      scopesOf(toks, ":initial-element") should contain("constant.other.keyword.lisp")
      scopesOf(toks, "#\\Space") should contain("constant.character.lisp")
      scopesOf(toks, "~a~%") should contain("constant.other.placeholder.lisp") // adjacent equal scopes merge
      scopesOf(toks, "t") should contain("constant.language.lisp")
    }

    "names the variable of a defvar and the type of a defstruct" in {
      val toks = tokensOf("lisp", "(defvar *count* 0) (defstruct (point (:conc-name p-)) x y)")
      scopesOf(toks, "*count*") should contain("variable.other.definition.lisp")
      scopesOf(toks, "point") should contain("entity.name.type.lisp")
    }

    "does not take t inside a name, or a number glued to a name" in {
      val toks = tokensOf("lisp", "(let ((tt 1) (x2 t)) (1- tt))")
      scopesOf(toks, "1") should contain("constant.numeric.lisp")
      toks.filter(_.text.contains("tt")).flatMap(_.scopes).filter(_.startsWith("constant.")) shouldBe empty
      toks.filter(_.text.contains("x2")).flatMap(_.scopes).filter(_.startsWith("constant.")) shouldBe empty
      scopesOf(toks, "1-") should contain("support.function.lisp")
    }
  }

  "fortran" - {
    val fixed =
      """C     SUM THE SQUARES FROM 1 TO N
        |      INTEGER SUM
        |      SUM = 0
        |      DO 10 I = 1, 10
        |      IF (I .EQ. 5) GO TO 10
        |      SUM = SUM + I**2
        |   10 CONTINUE
        |      WRITE (6, 100) SUM
        |  100 FORMAT (7H SUM = , I6)
        |      STOP
        |      END""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("fortran")
      ownLoadWarnings("fortran") shouldBe empty
    }

    "scopes a fixed-form DO loop" in {
      val toks = tokensOf("fortran", fixed)
      toks.head.scopes should contain("comment.line.fixed.fortran")
      scopesOf(toks, "INTEGER") should contain("storage.type.fortran")
      scopesOf(toks, "DO") should contain("keyword.control.fortran")
      scopesOf(toks, "10") should contain("entity.name.label.fortran")
      scopesOf(toks, "I") should contain("variable.other.fortran")
      scopesOf(toks, ".EQ.") should contain("keyword.operator.word.fortran")
      scopesOf(toks, "GO TO") should contain("keyword.control.fortran")
      scopesOf(toks, "**") should contain("keyword.operator.fortran")
      scopesOf(toks, "CONTINUE") should contain("keyword.control.fortran")
      scopesOf(toks, "WRITE") should contain("keyword.control.io.fortran")
      scopesOf(toks, "7H SUM = ") should contain("string.unquoted.hollerith.fortran")
      scopesOf(toks, "I6") should contain("constant.other.format.fortran")
      scopesOf(toks, "END") should contain("keyword.control.fortran")
    }

    "scopes a loop built from jumps, its labels before statements that open with a name or IF" in {
      val toks = tokensOf(
        "fortran",
        "      N = 27\n   10 IF (N .EQ. 1) GO TO 30\n      IF (MOD(N, 2) .EQ. 0) GO TO 20\n   20 N = N / 2\n   30 PRINT 20, I\n   40 FORMAT (I4, I6)",
      )
      for l <- Seq("10", "20", "30", "40") do
        toks.find(_.text.trim == l).getOrElse(fail(s"no label $l")).scopes should contain("entity.name.label.fortran")
      scopesOf(toks, "IF") should contain("keyword.control.fortran")
      scopesOf(toks, "GO TO") should contain("keyword.control.fortran")
      scopesOf(toks, "MOD") should contain("support.function.fortran")
      scopesOf(toks, "PRINT") should contain("keyword.control.io.fortran")
      scopesOf(toks, "I4") should contain("constant.other.format.fortran")
    }

    "tells a comment's C from a variable named C and from a word that opens with one" in {
      val toks = tokensOf("fortran", "C\nC     A NOTE\nC = 1\nC(2) = 3\ncall f(c)\n* STAR")
      scopesOf(toks, "C     A NOTE") should contain("comment.line.fixed.fortran")
      scopesOf(toks, "* STAR") should contain("comment.line.fixed.fortran")
      scopesOf(toks, "call") should contain("keyword.control.fortran")
      toks.count(_.scopes.contains("comment.line.fixed.fortran")) shouldBe 3
    }

    "reads a keyword's word as a variable when it is assigned to" in {
      val toks = tokensOf("fortran", "      DO = 1\n      IF = DO\n      END IF")
      scopesOf(toks, "DO") should contain("variable.other.fortran")
      scopesOf(toks, "IF") should contain("variable.other.fortran")
      scopesOf(toks, "END IF") should contain("keyword.control.fortran")
    }

    "scopes FORTRAN II's input and output and its function names" in {
      val toks = tokensOf("fortran", "      READ INPUT TAPE 5, 501, IA\n      S = SQRTF(X)\n      IF (N) 10, 20, 30")
      scopesOf(toks, "READ INPUT TAPE") should contain("keyword.control.io.fortran")
      scopesOf(toks, "SQRTF") should contain("support.function.fortran")
    }

    "scopes free form: units, declarations, strings and comments, in any case" in {
      val toks = tokensOf(
        "fortran",
        "program squares ! a note\n  implicit none\n  integer :: i\n  Real(8) :: x\n  do i = 1, 10\n    print *, 'it''s', 1.5e-3, 1.eq.i\n  end do\nend program squares",
      )
      scopesOf(toks, "program") should contain("keyword.control.unit.fortran")
      scopesOf(toks, "squares") should contain("entity.name.function.fortran")
      scopesOf(toks, "! a note") should contain("comment.line.exclamation.fortran")
      scopesOf(toks, "implicit none") should contain("storage.modifier.fortran")
      scopesOf(toks, "Real") should contain("storage.type.fortran")
      scopesOf(toks, "do") should contain("keyword.control.fortran")
      scopesOf(toks, "'it''s'") should contain("string.quoted.single.fortran")
      scopesOf(toks, "1.5e-3") should contain("constant.numeric.fortran")
      scopesOf(toks, ".eq.") should contain("keyword.operator.word.fortran")
      scopesOf(toks, "end do") should contain("keyword.control.fortran")
      scopesOf(toks, "end program") should contain("keyword.control.unit.fortran")
    }

    "does not find a keyword inside a longer name" in {
      val toks = tokensOf("fortran", "      X = DOT + ENDING + IFX + REALLY")
      toks.flatMap(_.scopes).filter(s => s.startsWith("keyword.control") || s.startsWith("storage")) shouldBe empty
    }
  }

  "haskell" - {
    val quicksort =
      """-- | Sort a list.
        |quicksort :: Ord a => [a] -> [a]
        |quicksort [] = []
        |quicksort (p:xs) = quicksort [x | x <- xs, x < p] ++ [p] ++ rest'
        |  where rest' = quicksort (filter (>= p) xs)""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("haskell")
      ownLoadWarnings("haskell") shouldBe empty
    }

    "scopes a function with its signature" in {
      val toks = tokensOf("haskell", quicksort)
      scopesOf(toks, "-- | Sort a list.") should contain("comment.line.double-dash.haskell")
      toks.filter(_.text == "quicksort").count(_.scopes.contains("entity.name.function.haskell")) shouldBe 3
      scopesOf(toks, "::") should contain("keyword.operator.haskell")
      scopesOf(toks, "Ord") should contain("entity.name.type.haskell")
      scopesOf(toks, "=>") should contain("keyword.operator.haskell")
      scopesOf(toks, "<-") should contain("keyword.operator.haskell")
      scopesOf(toks, "where") should contain("keyword.control.haskell")
    }

    "keeps a prime in its name, and scopes characters, strings, escapes and backquotes" in {
      val toks = tokensOf("haskell", "f x' = foldl' g 'a' '\\n' \"hi\\t\" `div` '\\''")
      toks.filter(_.text.contains("foldl'")).flatMap(_.scopes).filter(_.startsWith("string")) shouldBe empty
      scopesOf(toks, "'a'") should contain("string.quoted.single.haskell")
      scopesOf(toks, "'\\n'") should contain("string.quoted.single.haskell")
      scopesOf(toks, "'\\''") should contain("string.quoted.single.haskell")
      scopesOf(toks, "hi") should contain("string.quoted.double.haskell")
      scopesOf(toks, "\\t") should contain("constant.character.escape.haskell")
      scopesOf(toks, "`div`") should contain("keyword.operator.function.haskell")
    }

    "tells a comment from an operator that holds dashes, and nests block comments" in {
      val toks = tokensOf("haskell", "a --> b\n{- x {- y -} z -} let n = 1 --- end")
      scopesOf(toks, "-->") should contain("keyword.operator.haskell")
      toks.find(_.text.contains("z")).get.scopes should contain("comment.block.haskell")
      scopesOf(toks, "let") should contain("keyword.control.haskell")
      scopesOf(toks, "--- end") should contain("comment.line.double-dash.haskell")
    }

    "scopes declarations and imports, whose words are names elsewhere" in {
      val toks = tokensOf(
        "haskell",
        "module Main where\nimport qualified Data.Map as M\ndata Tree a = Leaf | Node a deriving Show\nas = hiding",
      )
      scopesOf(toks, "module") should contain("keyword.other.haskell")
      scopesOf(toks, "import") should contain("keyword.control.import.haskell")
      scopesOf(toks, "qualified") should contain("keyword.control.import.haskell")
      scopesOf(toks, "Data.Map") should contain("entity.name.type.haskell")
      scopesOf(toks, "data") should contain("keyword.other.haskell")
      scopesOf(toks, "deriving") should contain("keyword.other.haskell")
      toks.filter(_.text.contains("hiding")).flatMap(_.scopes).filter(_.startsWith("keyword")) shouldBe empty
      toks.filter(_.text == "as").last.scopes should contain("entity.name.function.haskell")
    }

    "reads a range as two numbers and an operator" in {
      val toks = tokensOf("haskell", "xs = [1..10] ++ [0x1F, 2.5e3]")
      for n <- Seq("1", "10", "0x1F", "2.5e3") do scopesOf(toks, n) should contain("constant.numeric.haskell")
      scopesOf(toks, "..") should contain("keyword.operator.haskell")
    }
  }

  "the print theme" - {
    val source = "val s = \"hi\" // note"

    def runs(theme: String): Seq[CharBox] =
      val (t, proc) = fixture()
      proc.process(s"\\set codetheme {$theme}\\code[scala]{$source}")
      lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox])

    def run(cbs: Seq[CharBox], text: String): CharBox =
      cbs.find(_.text.contains(text)).getOrElse(fail(s"no run containing '$text'"))

    val black = Color("#000000")

    "sets a keyword in the real bold cut of the code face, in black" in {
      val kw = run(runs("print"), "val")
      kw.color shouldBe black
      kw.font.typeface shouldBe "jetbrains"
      kw.font.style should contain("bold")
      kw.font.syntheticBold shouldBe false // JetBrains Mono's own bold, not an emboldened regular
    }

    "sets a comment in italic grey and a string in regular grey, an identifier in regular black" in {
      val cbs     = runs("print")
      val comment = run(cbs, "note")
      comment.font.style should contain("italic")
      comment.font.style should not contain "bold"
      comment.color should not be black
      comment.color.red shouldBe comment.color.green
      comment.color.green shouldBe comment.color.blue

      val string = run(cbs, "hi")
      string.font.style should contain noneOf ("bold", "italic")
      string.color should not be black
      string.color.red shouldBe string.color.blue

      val ident = cbs.find(_.text.trim == "s").getOrElse(fail("no 's' run"))
      ident.font.style should contain noneOf ("bold", "italic")
      ident.color shouldBe black

      // keyword, identifier, string and comment are pairwise distinguishable in black ink alone
      val looks = Seq(run(cbs, "val"), ident, string, comment).map(cb => (cb.color, cb.font.style))
      looks.distinct.length shouldBe 4
    }

    "uses only greys no lighter than the print limit" in {
      val categories =
        Seq("keyword", "string", "comment", "number", "type", "function", "variable", "operator", "punctuation", "")
      for category <- categories do
        val c = CodeHighlight.themes("print")(category).color
        withClue(category) {
          c.red shouldBe c.green
          c.green shouldBe c.blue
          c.red should be <= CodeHighlight.printLightnessLimit
          c.alpha shouldBe 1.0
        }
    }

    "leaves the colour themes in the regular cut" in {
      for name <- CodeHighlight.colourThemes.keys do
        val styles = Seq("keyword", "string", "comment", "type", "").map(CodeHighlight.themes(name))
        withClue(name) { styles.exists(s => s.bold || s.italic) shouldBe false }

      val cbs = runs("onelight")
      cbs.map(_.font.style.intersect(Set("bold", "italic"))).distinct shouldBe Seq(Set.empty)
      cbs.map(_.font).distinct.length shouldBe 1 // one font for the whole line, the base listing font
      run(cbs, "val").color shouldBe Color("#a626a4")
    }
  }

  /** A grammar that colours only the word `zap`, as a keyword: enough to tell it apart from any bundled grammar. */
  private val zapGrammar =
    """{"scopeName": "source.zap", "patterns": [{"match": "\\bzap\\b", "name": "keyword.control.zap"}]}"""

  /** A fixture whose document directory is a fresh temp directory holding the given (name -> content) files. */
  private def withGrammars(files: (String, String)*)(body: (Capture, Processor) => Unit): Unit =
    val dir     = Path.createTempDirectory("texish-grammar-")
    val written = files.map((name, content) => { val p = dir / name; p.writeText(content); p })
    try
      val (t, proc) = fixture()
      proc.setBaseDir(dir.toPlatformString)
      body(t, proc)
    finally
      written.foreach(p => try p.delete() catch { case _: Exception => () })
      try dir.delete() catch { case _: Exception => () }

  private def colourOf(t: Capture, word: String): Color =
    lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox]).find(_.text == word).getOrElse(fail(s"no '$word' run")).color

  "a grammar file beside the document" - {
    "highlights a language texish does not bundle" in {
      withGrammars("zap.tmLanguage.json" -> zapGrammar) { (t, proc) =>
        proc.process("\\code[zap]{zap here}")
        colourOf(t, "zap") shouldBe Color("#a626a4")
      }
    }

    "is used by the code environment too" in {
      withGrammars("zap.tmLanguage.json" -> zapGrammar) { (t, proc) =>
        proc.process("\\set codelang {zap}\n\\begin{code}\nzap here\n\\end{code}")
        colourOf(t, "zap") shouldBe Color("#a626a4")
      }
    }

    "shadows the bundled grammar of the same name" in {
      withGrammars("scala.tmLanguage.json" -> zapGrammar) { (t, proc) =>
        proc.process("\\code[scala]{val zap}")
        colourOf(t, "zap") shouldBe Color("#a626a4")
        lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox]).exists(_.text.contains("val")) shouldBe true
        lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox]).filter(_.text.contains("val")).map(_.color) should
          not contain Color("#a626a4") // the bundled scala grammar would have made `val` a keyword
      }
    }

    "that cannot be compiled is an error naming the file" in {
      withGrammars("bad.tmLanguage.json" -> "{ not json") { (_, proc) =>
        val e = the[TexishException] thrownBy proc.process("\\code[bad]{x}")
        e.getMessage should include("bad.tmLanguage.json")
      }
    }
  }

  "an unknown language's error says where a grammar file would go" in {
    val (_, proc) = fixture()
    val e         = the[TexishException] thrownBy proc.process("\\code[nope]{x}")
    e.getMessage should include("nope.tmLanguage.json")
  }

  "the code environment" - {
    "highlights using the codelang variable" in {
      val (t, proc) = fixture()
      proc.process("\\set codelang {scala}\n\\begin{code}\nval n = 1\n\\end{code}")
      lineBoxes(t).head.boxes.length should be > 1
    }

    "is plain when codelang is unset" in {
      val (t, proc) = fixture()
      proc.process("\\begin{code}\njust text\n\\end{code}")
      lineBoxes(t).head.boxes.length shouldBe 1
    }
  }
