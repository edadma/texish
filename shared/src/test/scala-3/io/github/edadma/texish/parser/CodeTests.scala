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

    "colours a name in a ${…} hole as code, not as the string around it" in {
      val Right(hl) = CodeHighlight.forLanguage("sysl"): @unchecked
      val toks      = hl.tokens("val s = f\"sum ${total + 1}%5d\"").flatten
      def cat(word: String) = toks.filter(_.text.trim.split("\\s+").contains(word)).map(hl.categoryOf).distinct
      cat("total") shouldBe Seq("")
      cat("1") shouldBe Seq("number")
      cat("sum") shouldBe Seq("string")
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

    "contracts and the declarations that narrow a type" - {
      val contract = "keyword.other.contract.avin"

      def scopesAt(code: String, word: String): Seq[List[String]] = wordScopes(tokensOf("avin", code), word)
      def isKeyword(code: String, word: String): Unit =
        withClue(code) { for ss <- scopesAt(code, word) do ss should contain(contract) }
      def isPlain(code: String, word: String): Unit =
        withClue(code) {
          val toks = tokensOf("avin", code).filter(_.text.split("\\W+").contains(word))
          toks should not be empty
          for tok <- toks do tok.scopes should not contain contract
        }

      "the grammar loads without a warning" in {
        ownLoadWarnings("avin") shouldBe Nil
      }

      "require, ensure and invariant begin a clause" in {
        isKeyword("half(n: int) -> int\n  require n >= 0, s\"half of $n\"\n  n div 2", "require")
        isKeyword("half(n: int) -> int\n  ensure result * 2 <= n\n  n div 2", "ensure")
        isKeyword("data Span(lo: int, hi: int)\n  invariant lo <= hi", "invariant")
        isKeyword("  require (-n < 0)", "require")
        isKeyword("  require not s.isEmpty", "require")
        isKeyword("  ensure (result > 0)", "ensure")
      }

      "the clause words are ordinary names elsewhere" in {
        for w <- Seq("require", "ensure", "invariant") do
          isPlain(s"  $w(x)", w)
          isPlain(s"  $w = 3", w)
          isPlain(s"  $w + 1", w)
          isPlain(s"  $w is None", w)
          isPlain(s"  $w match", w)
          isPlain(s"  self.$w", w)
          isPlain(s"  val $w = 1", w)
          isPlain(s"data D($w: bool)", w)
      }

      "old( is a keyword inside an ensure clause and nowhere else" in {
        isKeyword("  ensure n == old(n) + 1", "old")
        isKeyword("  ensure n > 0, s\"was ${old(n)}\"", "old")
        isPlain("  require n == old(n)", "old")
        isPlain("  ensure n == old", "old")
        isPlain("  ensure n == Lib.old(n)", "old")
        isPlain("  val a = old(n)", "old")
      }

      "an ensure clause covers its continuation lines and ends at the body" in {
        isKeyword("  ensure n > 0\n    and n == old(n) + 1\n  n", "old")
        isKeyword("  ensure result match\n    Some(x) -> x == old(n)\n    None -> true\n  n", "old")
        isPlain("  ensure n > 0\n  old(n)", "old")
        isPlain("  ensure n > 0\n\n  old(n)", "old")
        isPlain("  ensure n > 0\n\nold(n)", "old")
        val next = tokensOf("avin", "  ensure n > 0\n  require m > 0\n  val k = 1")
        scopesOf(next, "require") should contain(contract)
        scopesOf(next, "val") should contain("keyword.declaration.avin")
      }

      "the message of an ensure clause is still a string with its escapes and holes" in {
        val toks = tokensOf("avin", "  ensure n > 0, s\"bad\\n $n of ${m}\"")
        wordScopes(toks, "bad").head should contain("string.quoted.double.interpolated.avin")
        scopesOf(toks, "\\n") should contain("constant.character.escape.avin")
        scopesOf(toks, "n") should not be empty
        toks.filter(_.text == "n").last.scopes should contain("variable.other.interpolated.avin")
      }

      "within and where follow the base of a type declaration" in {
        isKeyword("type Percent = int within 0..100", "within")
        isKeyword("type Small = long within -10..10", "within")
        isKeyword("type Lower = char within 'a'..'z'", "within")
        isKeyword("type Half = int within (7 mod 3)..9", "within")
        isKeyword("type Port = int within 1..65535 where self != 80", "within")
        isKeyword("type Port = int within 1..65535 where self != 80", "where")
        isKeyword("type Name = string where not self.isEmpty", "where")
        isKeyword("private type Name = string\n  where not self.isEmpty", "where")
        isKeyword("opaque type Port = int within 1..65535", "within")
      }

      "within and where are ordinary names elsewhere" in {
        isPlain("within(timeout)", "within")
        isPlain("f(within = 3)", "within")
        isPlain("val a = b within c", "within")
        val member = tokensOf("avin", "type Even = int where self.where")
        member.filter(_.text.trim == "where").map(_.scopes.contains(contract)) shouldBe Seq(true, false)
        isPlain("type T = int\nval a = x where y", "where")
      }

      "distinct and opaque are coloured before type, which keeps its colour and its name's" in {
        for w <- Seq("distinct", "opaque"); lead <- Seq("", "private ") do
          val toks = tokensOf("avin", s"$lead$w type Kilograms = real")
          withClue(s"$lead$w") {
            wordScopes(toks, w).head should contain("storage.modifier.avin")
            wordScopes(toks, "type").head should contain("keyword.declaration.avin")
            wordScopes(toks, "Kilograms").head should contain("entity.name.type.avin")
            wordScopes(toks, "real").head should contain("support.type.primitive.avin")
            if lead.nonEmpty then wordScopes(toks, "private").head should contain("storage.modifier.avin")
          }
          for code <- Seq(s"val $w = 1", s"  $w(x)", s"  $w + 1") do
            tokensOf("avin", code).filter(_.text.contains(w)).flatMap(_.scopes) should not contain "storage.modifier.avin"
      }

      "a plain alias, and the declaration after it, are as before" in {
        val toks = tokensOf("avin", "type Parsed[T] = Result[T, E]\nmain()\n  val x = 1")
        wordScopes(toks, "type").head should contain("keyword.declaration.avin")
        wordScopes(toks, "Parsed").head should contain("entity.name.type.avin")
        wordScopes(toks, "Result").head should contain("entity.name.type.avin")
        wordScopes(toks, "main").head should contain("entity.name.function.avin")
        wordScopes(toks, "val").head should contain("keyword.declaration.avin")
      }

      "the clause words take the theme's keyword colour on the page" in {
        val Right(hl) = CodeHighlight.forLanguage("avin"): @unchecked
        val code      = "distinct type A = real\ntype B = int within 0..9 where self != 3\n  require a\n  ensure b == old(b)"
        val toks      = hl.tokens(code).flatten
        for w <- Seq("distinct", "type", "within", "where", "require", "ensure", "old") do
          withClue(w) { toks.filter(_.text.trim == w).map(hl.categoryOf).distinct shouldBe List("keyword") }
      }
    }

    "members, and words that are keywords in one place only" - {
      /** The scopes of each occurrence of `word`, in order; plain names beside each other share a token. */
      def scopesOf(code: String, word: String): Seq[List[String]] =
        val found = tokensOf("avin", code).flatMap(tok => tok.text.split("[^\\p{L}\\p{M}\\p{N}_]+").toSeq.filter(_ == word).map(_ => tok.scopes.toList))
        withClue(s"$word in $code: ") { found should not be empty }
        found
      val function = "entity.name.function.avin"

      "a member without a parameter list is named as one, whatever its result and wherever its body" in {
        val ring =
          """class Ring[T](limit: int)
            |  size -> int = count
            |
            |  first -> T
            |    require size > 0, "the ring is empty"
            |    self(0)
            |  private last -> Option[T] // the newest
            |    None
            |  area -> real
            |    2.0
            |  pair -> (T, T)
            |    (first, first)
            |""".stripMargin
        for w <- Seq("size", "last", "area", "pair") do
          withClue(w) { scopesOf(ring, w).head should contain(function) }
        scopesOf(ring, "first").map(_.contains(function)) shouldBe Seq(true, false, false)
        scopesOf(ring, "Ring").head should contain("entity.name.type.avin")
        scopesOf(ring, "class").head should contain("keyword.declaration.avin")
        scopesOf(ring, "private").head should contain("storage.modifier.avin")
      }

      "so it is in a trait, an object, a data type and an impl, and after a header over several lines" in {
        for head <- Seq("trait Seq[T]", "private object Main", "data Tree[T]", "impl Show for Tree", "impl[T] Show for List[T]", "open class A(\n  x: int\n)") do
          withClue(head) { scopesOf(s"$head\n  first -> T\n    x", "first").head should contain(function) }
      }

      "a class whose constructor is private is declared as any other" in {
        for
          head <- Seq(
            "class Rational private (num: BigInt, den: BigInt) derives Eq, Hash",
            "open class Rational private (val num: int)",
            "abstract class Rational private ()",
            "private class Rational private (num: int): Sized",
            "class Rational[T] private (num: T)",
            "class Rational private (\n  num: int,\n)",
          )
        do
          withClue(head) {
            val code = head + "\n  half -> int\n    1"
            scopesOf(code, "class").head should contain("keyword.declaration.avin")
            scopesOf(code, "Rational").head should contain("entity.name.type.avin")
            all(scopesOf(code, "private")) should contain("storage.modifier.avin")
            scopesOf(code, "half").head should contain(function)
          }
        // still an ordinary name elsewhere
        scopesOf("val class = 1", "class").head should not contain "keyword.declaration.avin"
      }

      "a match arm is no member" in {
        val member = "class A\n  name(x: T) -> T = x match\n    other -> None\n  size -> int = 1"
        scopesOf(member, "other").head should not contain function
        scopesOf(member, "size").head should contain(function)
        val top = "class A\n  size -> int = 1\n\nname(x: T) -> T = x match\n  other -> None"
        scopesOf(top, "other").head should not contain function
      }

      "in is a keyword between a loop's names and what they range over" in {
        for code <- Seq("for x in xs", "for (a, b) in pairs do f(a)", "for x in [1, 2]", "for i in -1 ..< n", "  row in 0..<3", "for all x in xs: x > 0", "for c in \"abc\"") do
          withClue(code) { scopesOf(code, "in").head should contain("keyword.control.avin") }
        scopesOf("for x in in.rest", "in").map(_.contains("keyword.control.avin")) shouldBe Seq(true, false)
        scopesOf("for x in in[2]", "in").map(_.contains("keyword.control.avin")) shouldBe Seq(true, false)
      }

      "a name is coloured the same in any script" in {
        for
          code <- Seq(
            "data NAME", "class NAME(x: int)", "trait NAME[T]", "object NAME", "class A extends NAME(1)",
            "type NAME = int", "actor NAME(x: int)", "machine NAME", "val x: NAME = y", "def name(x: int) -> int = x",
            "name(x: int) -> int = x", "name() = 1", "  y = name(x)", "class A\n  name -> int = 1",
            "val name = 1", "val (name, b) = p", "val a, name = p", "name\"text\"", "s\"$name%d ${name}\"",
            "given name: A = b", "f(using name: A)", "end name", "  end NAME", "for name in names", "for x in name",
            "in name", "import name.NAME", "module name.b", "@name", "name[int](x)", "x: NAME[+T]", "state NAME",
            "require name > 0", "name.with", "name.select",
          )
          (name, title) <- Seq(("größe", "Größe"), ("élan", "Élan"), ("δx", "Δelta"), ("жук", "Жук"), ("x٣", "X٣"))
        do
          def shape(n: String, t: String) =
            val src = code.replace("NAME", t).replace("name", n)
            tokensOf("avin", src).map(k => (k.text.replace(t, "NAME").replace(n, "name"), k.scopes))
          withClue(s"$code with $name, $title: ") { shape(name, title) shouldBe shape("naame", "Naame") }
        scopesOf("class Größe", "Größe").head should contain("entity.name.type.avin")
        scopesOf("  y = größe(x)", "größe").head.exists(_.startsWith("entity.name.function")) shouldBe true
      }

      "a name in a script without capitals is a value's, and is declared like any other" in {
        scopesOf("data 名前", "名前").head should contain("entity.name.type.avin")
        scopesOf("  y = 名前(x)", "名前").head.exists(_.startsWith("entity.name.function")) shouldBe true
        scopesOf("val 名前 = 1", "名前").head should contain("variable.other.definition.avin")
        scopesOf("x: 名前", "名前").flatten.filter(_.startsWith("entity.name.type")) shouldBe Nil
      }

      "a keyword is no keyword inside a longer name" in {
        for code <- Seq("ifä = 1", "äif = 1", "x = forö", "x = öin", "inté = 1") do
          withClue(code) { tokensOf("avin", code).flatMap(_.scopes).filter(s => s.startsWith("keyword.control") || s.startsWith("support.type")) shouldBe Nil }
      }

      "in is an ordinary name anywhere else" in {
        for code <- Seq("in.skip(at)", "f(in, x)", "val in = 1", "parse(in: Input) -> int = 1", "x + in", "return in", "if in then 1", "in(3)") do
          withClue(code) { scopesOf(code, "in").head.filter(_.startsWith("keyword")) shouldBe Nil }
      }

      "end is a keyword only where it closes a block by name" in {
        for code <- Seq("  end while", "end choose", "  end match // the end") do
          withClue(code) { scopesOf(code, "end").head should contain("keyword.control.avin") }
        for code <- Seq("val end: Parser[unit]", "  end = live", "  end -= 1", "  end.close()", "  end()", "  end", "s.slice(at, end)", "x end") do
          withClue(code) { scopesOf(code, "end").head.filter(_.startsWith("keyword")) shouldBe Nil }
      }

      "with is a keyword only before the fields a copy changes" in {
        for code <- Seq("p with {x = 3}", "p with{x = 3}") do
          withClue(code) { scopesOf(code, "with").head should contain("keyword.operator.word.avin") }
        for code <- Seq("m.with(b -> f(b))", "h.with", "val with = 1", "f(i, with, c)", "class H(val with: int)") do
          withClue(code) { scopesOf(code, "with").head.filter(_.startsWith("keyword")) shouldBe Nil }
        scopesOf("class C[T]\n  with(y: T) -> C[T] = self", "with").head should contain(function)
      }
    }

    "actors and state machines" - {
      /** Whether each occurrence of `word` in `code`, in order, is coloured as a keyword. */
      def keywords(code: String, word: String): Seq[Boolean] =
        val Right(hl) = CodeHighlight.forLanguage("avin"): @unchecked
        hl.tokens(code).flatten.flatMap { tok =>
          tok.text.split("\\W+").toSeq.filter(_ == word).map(_ => hl.categoryOf(tok) == "keyword")
        }

      val connection =
        """actor Connection(log: Channel[string]) receives ConnMsg
          |  var tries = 0
          |
          |  state Idle
          |    Open -> Connecting
          |    _ -> stay
          |  state Ready(socket: Socket) // open
          |    enter
          |      log.send("up")
          |    leave
          |      socket.close()
          |    Send(b) ->
          |      socket.write(b)
          |      stay
          |  receive
          |    Close -> if tries > 0 then stay else Idle
          |  stopping
          |    log.close()
          |""".stripMargin

      "every word of an actor's declaration and body is a keyword" in {
        for w <- Seq("actor", "receives", "enter", "leave", "receive", "stopping") do
          withClue(w) { keywords(connection, w) shouldBe Seq(true) }
        keywords(connection, "state") shouldBe Seq(true, true)
        keywords(connection, "stay") shouldBe Seq(true, true, true)
        wordScopes(tokensOf("avin", connection), "Connection").head should contain("entity.name.type.avin")
      }

      "a machine takes the same words, and either may be private or generic" in {
        val machine = "private machine Door[T] receives Event\n  state Closed\n    enter\n      x()\n    _ -> stay"
        for w <- Seq("private", "machine", "receives", "state", "enter", "stay") do
          withClue(w) { keywords(machine, w) shouldBe Seq(true) }
        keywords("actor Cache[K: Hash](limit: int) receives Msg[K, V]", "receives") shouldBe Seq(true)
        keywords("actor Pair receives (int, string)", "receives") shouldBe Seq(true)
      }

      "a header over several lines is one declaration" in {
        val code = "actor Log(\n  out: Channel[string],\n  name: string\n) receives string\n  receive\n    s -> out.send(s)"
        keywords(code, "receives") shouldBe Seq(true)
        keywords(code, "receive") shouldBe Seq(true)
      }

      "inside a body the words are ordinary names in any other position" in {
        def body(line: String): String = s"actor A receives int\n  $line"
        for w <- Seq("state", "receive", "enter", "leave", "stopping", "stay") do
          for line <- Seq(s"$w = 9", s"$w(x)", s"self.$w", s"$w.join()", s"val $w = 1", s"f($w)") do
            withClue(line) { keywords(body(line), w) shouldBe Seq(false) }
        keywords(body("state match"), "state") shouldBe Seq(false)
        keywords(body("receives = 9"), "receives") shouldBe Seq(true, false)
      }

      "outside a body they are ordinary names, and the body ends with its indentation" in {
        for w <- Seq("receive", "enter", "leave", "stopping", "stay") do
          withClue(w) {
            keywords(s"main()\n  $w", w) shouldBe Seq(false)
            keywords(s"actor A receives int\n  receive\n    _ -> f()\n\nmain()\n  $w", w).last shouldBe false
          }
        keywords("main()\n  state Closed", "state") shouldBe Seq(false)
        for w <- Seq("actor", "machine"); code <- Seq(s"$w(x: int) -> int = x", s"  val $w = 1", s"  $w + 1", s"f(p.$w)") do
          withClue(code) { keywords(code, w) shouldBe Seq(false) }
      }

      "the code of a body, and what follows it, is coloured as before" in {
        val toks = tokensOf("avin", connection + "\nmain()\n  val c = 1")
        wordScopes(toks, "var").head should contain("keyword.declaration.avin")
        wordScopes(toks, "tries").head should contain("variable.other.definition.avin")
        wordScopes(toks, "Socket").head should contain("entity.name.type.avin")
        wordScopes(toks, "up").head should contain("string.quoted.double.avin")
        wordScopes(toks, "main").head should contain("entity.name.function.avin")
        keywords("actor A receives int\n  bump()\n    ensure n == old(n) + 1", "old") shouldBe Seq(true)
      }

      "derive and select are keywords where they begin their forms" in {
        keywords("derive Describe for T", "derive") shouldBe Seq(true)
        keywords("derive(x: int) -> int = x", "derive") shouldBe Seq(false)
        keywords("  derive + 1", "derive") shouldBe Seq(false)
        keywords("  select\n    ch.receive() as Some(v) -> v", "select") shouldBe Seq(true)
        keywords("  val v = select // first\n    x -> v", "select") shouldBe Seq(true)
        for code <- Seq("  xs.select", "  select(xs)", "  val select = 1") do
          withClue(code) { keywords(code, "select") shouldBe Seq(false) }
      }
    }

    "code in a ${…} hole is coloured as code, not as a variable or as the string" - {
      val Right(hl) = CodeHighlight.forLanguage("avin"): @unchecked
      val toks      = hl.tokens("val s = f\"total ${\"#\" repeat n} of ${count + 1}\"").flatten
      def cat(word: String): Seq[String] =
        toks.filter(_.text.trim.split("\\s+").contains(word)).map(hl.categoryOf).distinct

      "a plain name in a hole is plain, as it is outside one" in {
        cat("repeat") shouldBe Seq("")
        cat("n") shouldBe Seq("")
        cat("count") shouldBe Seq("")
      }

      "a string, a number and an operator in a hole keep their own categories" in {
        cat("#") shouldBe Seq("string")
        toks.filter(_.text == "\"").map(hl.categoryOf).distinct shouldBe List("string")
        cat("1") shouldBe Seq("number")
        cat("+") should not be Seq("string")
      }

      "the string's own text and the hole's braces are unchanged" in {
        cat("total") shouldBe Seq("string")
        cat("of") shouldBe Seq("string")
        toks.filter(_.text == "${").map(hl.categoryOf).distinct shouldBe List("punctuation")
      }

      "a name in braces nested in a hole is plain too" in {
        val nested = hl.tokens("val s = f\"${xs.map({ x => x + 1 })}\"").flatten
        nested.filter(_.text.trim == "x").map(hl.categoryOf).distinct shouldBe List("")
      }

      "the $name short form is still a variable" in {
        val short = hl.tokens("val s = f\"a $name b\"").flatten
        short.filter(_.text == "name").map(hl.categoryOf) shouldBe List("variable")
      }

      "the rendered name in a hole takes the theme's default ink, not the variable red" in {
        val (t, proc) = fixture()
        proc.process("\\code[avin]{val s = f\"${\"#\" repeat n}\"}")
        val theme  = io.github.edadma.highlighter.Theme.OneLight
        val repeat = lineBoxes(t).head.boxes.map(_.asInstanceOf[CharBox]).find(_.text.contains("repeat"))
        val ink    = repeat.getOrElse(fail("no 'repeat' run")).color
        ink shouldBe Color(theme.default)
        ink should not be Color(theme.variable)
      }
    }
  }

  /** Every token of `code` highlighted as `lang`, in source order across lines. */
  private def tokensOf(lang: String, code: String): Seq[HlToken] =
    val Right(hl) = CodeHighlight.forLanguage(lang): @unchecked
    hl.tokens(code).flatten

  /** The scope stack of the first token whose text is exactly `text`. */
  private def scopesOf(tokens: Seq[HlToken], text: String): List[String] =
    tokens.find(_.text == text).getOrElse(fail(s"no token '$text' in ${tokens.map(_.text).mkString("|")}")).scopes

  /** The scope stacks of the tokens that are `word` once trimmed: a plain name merges with the spaces beside it. */
  private def wordScopes(tokens: Seq[HlToken], word: String): Seq[List[String]] =
    tokens.filter(_.text.trim == word).map(_.scopes).toList match
      case Nil => fail(s"no token '$word' in ${tokens.map(_.text).mkString("|")}")
      case ss  => ss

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
      scopesOf(toks, "I") should contain("meta.variable.fortran")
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
      scopesOf(toks, "DO") should contain("meta.variable.fortran")
      scopesOf(toks, "IF") should contain("meta.variable.fortran")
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

  "sml" - {
    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("sml")
      ownLoadWarnings("sml") shouldBe empty
    }

    "scopes a clausal function and the type the system answers with" in {
      val toks = tokensOf(
        "sml",
        "- fun map f [] = [] | map f (x::xs) = f x :: map f xs;\nval map = fn : ('a -> 'b) -> 'a list -> 'b list"
      )
      scopesOf(toks, "fun") should contain("keyword.other.sml")
      toks.filter(_.text == "map").count(_.scopes.contains("entity.name.function.sml")) shouldBe 2
      scopesOf(toks, "::") should contain("keyword.operator.sml")
      scopesOf(toks, "val") should contain("keyword.other.sml")
      scopesOf(toks, "fn") should contain("keyword.control.sml")
      scopesOf(toks, "'a") should contain("variable.other.type.sml")
      scopesOf(toks, "->") should contain("keyword.operator.sml")
      wordScopes(toks, "list").flatten.filterNot(_ == "source.sml") shouldBe empty
    }

    "nests comments, and reads escapes and #\"c\" characters" in {
      val toks = tokensOf("sml", "(* a (* b *) c *) val s = \"x\\n\\065\" ^ str #\"a\"")
      toks.find(_.text.contains("c *)")).get.scopes should contain("comment.block.sml")
      scopesOf(toks, "s") should contain("entity.name.function.sml")
      scopesOf(toks, "\\n\\065") should contain("constant.character.escape.sml")
      scopesOf(toks, "^") should contain("keyword.operator.sml")
      toks.find(_.text.contains("a\"")).get.scopes should contain("string.quoted.single.sml")
    }

    "names the type a datatype declares, and a structure path" in {
      val toks = tokensOf("sml", "datatype 'a tree = Leaf | Node of 'a tree * 'a * 'a tree\nstructure S = struct val m = List.map end")
      scopesOf(toks, "datatype") should contain("keyword.other.sml")
      scopesOf(toks, "tree") should contain("entity.name.type.sml")
      scopesOf(toks, "of") should contain("keyword.control.sml")
      scopesOf(toks, "S") should contain("entity.name.type.sml")
      scopesOf(toks, "struct") should contain("keyword.other.sml")
      scopesOf(toks, "List.") should contain("entity.name.type.sml")
      scopesOf(toks, "end") should contain("keyword.control.sml")
    }

    "reads ~ as a sign, and leaves a keyword inside a longer name alone" in {
      val toks = tokensOf("sml", "valid = ~1 + 0wx1F + 3.0e~2 + endx'")
      for n <- Seq("~1", "0wx1F", "3.0e~2") do scopesOf(toks, n) should contain("constant.numeric.sml")
      for n <- Seq("valid", "endx'") do wordScopes(toks, n).flatten.filterNot(_ == "source.sml") shouldBe empty
    }
  }

  "smalltalk" - {
    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("smalltalk")
      ownLoadWarnings("smalltalk") shouldBe empty
    }

    "scopes a keyword message, a block and its parameter" in {
      val toks = tokensOf("smalltalk", "3 + 4.\n#(1 2 3) do: [:x | Transcript show: x printString; cr]")
      scopesOf(toks, "3") should contain("constant.numeric.smalltalk")
      scopesOf(toks, "+") should contain("keyword.operator.smalltalk")
      scopesOf(toks, "#(") should contain("punctuation.section.array.begin.smalltalk")
      scopesOf(toks, "do:") should contain("entity.name.function.smalltalk")
      scopesOf(toks, ":x") should contain("variable.parameter.smalltalk")
      scopesOf(toks, "Transcript") should contain("entity.name.type.smalltalk")
      scopesOf(toks, "show:") should contain("entity.name.function.smalltalk")
      scopesOf(toks, ";") should contain("punctuation.separator.cascade.smalltalk")
    }

    "scopes a method's comment, temporaries, assignment and return" in {
      val toks = tokensOf(
        "smalltalk",
        """max: other
          |    "Answer the larger."
          |    | result |
          |    result := self > other ifTrue: [self] ifFalse: [other].
          |    ^result""".stripMargin
      )
      scopesOf(toks, "max:") should contain("entity.name.function.smalltalk")
      scopesOf(toks, "\"Answer the larger.\"") should contain("comment.block.smalltalk")
      toks.find(_.text.trim == "result").get.scopes should contain("variable.other.temporary.smalltalk")
      scopesOf(toks, ":=") should contain("keyword.operator.assignment.smalltalk")
      scopesOf(toks, "self") should contain("variable.language.smalltalk")
      scopesOf(toks, "ifTrue:") should contain("entity.name.function.smalltalk")
      scopesOf(toks, "^") should contain("keyword.control.return.smalltalk")
    }

    "reads symbols, characters, doubled quotes, radix numbers and literal arrays" in {
      val toks = tokensOf("smalltalk", "x := #foo -> #at:put: -> #+ -> $a -> 'it''s' -> 16r1F -> 2e10 -> #(foo #bar (1 nil))")
      for s <- Seq("#foo", "#at:put:", "#+", "foo") do scopesOf(toks, s) should contain("constant.other.symbol.smalltalk")
      scopesOf(toks, "$a") should contain("string.quoted.single.smalltalk")
      scopesOf(toks, "''") should contain("constant.character.escape.smalltalk")
      for n <- Seq("16r1F", "2e10", "1") do scopesOf(toks, n) should contain("constant.numeric.smalltalk")
      scopesOf(toks, "nil") should contain("constant.language.smalltalk")
    }
  }

  "simula" - {
    val point =
      """Begin
        |   Class Point(x, y); Real x, y;
        |   Begin
        |      Real Procedure Dist;
        |         Dist := Sqrt(x**2 + y**2);
        |   End of class Point;
        |   Ref(Point) p;
        |   p :- New Point(3, 4);
        |   OutFix(p.Dist, 2, 6); OutImage;
        |End""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("simula")
      ownLoadWarnings("simula") shouldBe empty
    }

    "scopes a class, its procedure and a reference to it" in {
      val toks = tokensOf("simula", point)
      scopesOf(toks, "Begin") should contain("keyword.other.simula")
      scopesOf(toks, "Class") should contain("keyword.other.simula")
      toks.filter(_.text == "Point").map(_.scopes) should have size 3
      toks.filter(_.text == "Point").foreach(_.scopes should contain("entity.name.type.simula"))
      scopesOf(toks, "Real") should contain("storage.type.simula")
      scopesOf(toks, "Dist") should contain("entity.name.function.simula")
      scopesOf(toks, "Sqrt") should contain("support.function.simula")
      scopesOf(toks, "**") should contain("keyword.operator.simula")
      scopesOf(toks, "Ref") should contain("storage.type.simula")
      scopesOf(toks, ":-") should contain("keyword.operator.simula")
      scopesOf(toks, "New") should contain("keyword.other.simula")
      scopesOf(toks, "OutFix") should contain("support.function.simula")
    }

    "makes the words after End a comment, up to the semicolon" in {
      val toks = tokensOf("simula", point)
      scopesOf(toks, "End") should contain("keyword.other.simula")
      scopesOf(toks, " of class Point") should contain("comment.block.end.simula")
      toks.filter(_.text == "End").last.scopes should contain("keyword.other.simula")
    }

    "reads both comment forms, characters and doubled quotes" in {
      val toks = tokensOf("simula", "! a remark; x := 1; comment another one; y := 'c'; t :- \"say \"\"hi\"\"\"")
      scopesOf(toks, "! a remark;") should contain("comment.block.simula")
      scopesOf(toks, "comment another one;") should contain("comment.block.simula")
      scopesOf(toks, "'c'") should contain("string.quoted.single.simula")
      scopesOf(toks, "\"\"") should contain("constant.character.escape.simula")
    }

    "takes keywords in any case, a prefixed class, & exponents, and no keyword inside a name" in {
      val toks = tokensOf("simula", "Shape CLASS Circle; INTEGER i; integer endx; IF i = 1&5 THEN x := 16R1F")
      scopesOf(toks, "Shape") should contain("entity.name.type.simula")
      scopesOf(toks, "Circle") should contain("entity.name.type.simula")
      scopesOf(toks, "INTEGER") should contain("storage.type.simula")
      scopesOf(toks, "integer") should contain("storage.type.simula")
      scopesOf(toks, "IF") should contain("keyword.control.simula")
      wordScopes(toks, "endx").flatten.filterNot(_ == "source.simula") shouldBe empty
      for n <- Seq("1&5", "16R1F") do scopesOf(toks, n) should contain("constant.numeric.simula")
    }

    "does not take a keyword after Is for a class" in {
      val toks = tokensOf("simula", "Virtual: Procedure print Is Procedure print;;")
      toks.filter(_.text == "Procedure").foreach(_.scopes should contain("storage.type.simula"))
      toks.flatMap(_.scopes) should not contain "entity.name.type.simula"
    }
  }

  "algol" - {
    val jensen =
      """real procedure Sum(k, l, u, ak);
        |   value l, u; integer k, l, u; real ak;
        |begin
        |   real s;
        |   s := 0;
        |   for k := l step 1 until u do
        |      s := s + ak;
        |   Sum := s
        |end;""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("algol")
      ownLoadWarnings("algol") shouldBe empty
    }

    "scopes Jensen's device" in {
      val toks = tokensOf("algol", jensen)
      scopesOf(toks, "real") should contain("storage.type.algol")
      scopesOf(toks, "procedure") should contain("storage.type.algol")
      scopesOf(toks, "Sum") should contain("entity.name.function.algol")
      scopesOf(toks, "value") should contain("storage.type.algol")
      for k <- Seq("for", "step", "until", "do") do scopesOf(toks, k) should contain("keyword.control.algol")
      scopesOf(toks, ":=") should contain("keyword.operator.algol")
      scopesOf(toks, "begin") should contain("keyword.other.algol")
      scopesOf(toks, "end") should contain("keyword.other.algol")
    }

    "reads stropped reserved words in either case" in {
      val toks = tokensOf("algol", "'REAL' 'PROCEDURE' SUM(K, AK); 'BEGIN' 'COMMENT' JENSEN; S := 0 'END'")
      scopesOf(toks, "'REAL'") should contain("storage.type.algol")
      scopesOf(toks, "SUM") should contain("entity.name.function.algol")
      scopesOf(toks, "'BEGIN'") should contain("keyword.other.algol")
      scopesOf(toks, "'COMMENT' JENSEN;") should contain("comment.block.algol")
      scopesOf(toks, "'END'") should contain("keyword.other.algol")
    }

    "reads the report's symbols, labels, nested strings and the comment after end" in {
      val toks = tokensOf(
        "algol",
        "if x ≤ y ∧ ¬b then z := 2⏨-3 × y ↑ 2 else goto L1;\nL1: z := ‘a ‘b’ c’;\nbegin x := 1 end of block; x := 2"
      )
      for op <- Seq("≤", "∧", "¬", "×", "↑") do scopesOf(toks, op) should contain("keyword.operator.algol")
      scopesOf(toks, "2⏨-3") should contain("constant.numeric.algol")
      scopesOf(toks, "goto") should contain("keyword.control.algol")
      scopesOf(toks, "L1") should contain("entity.name.label.algol")
      toks.find(_.text.contains("c’")).get.scopes should contain("string.quoted.other.algol")
      scopesOf(toks, " of block") should contain("comment.block.end.algol")
      wordScopes(toks, "x").last should not contain "comment.block.end.algol"
    }

    "leaves a reserved word inside a longer name alone" in {
      val toks = tokensOf("algol", "endx := beginning + format")
      for n <- Seq("endx", "beginning", "format") do wordScopes(toks, n).flatten.filterNot(_ == "source.algol") shouldBe empty
    }
  }

  "bnf" - {
    val report =
      """<unsigned integer> ::= <digit> | <unsigned integer> <digit>
        |<digit> ::= 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9
        |<relational operator> ::= < | ≤ | = | ≥ | > | ≠
        |<if clause> ::= if <Boolean expression> then | "goto" """.stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("bnf")
      ownLoadWarnings("bnf") shouldBe empty
    }

    "colours the name a rule defines apart from the names it uses" in {
      val toks = tokensOf("bnf", report)
      val ui   = toks.filter(_.text == "<unsigned integer>")
      ui.head.scopes should contain("entity.name.function.bnf")
      ui.last.scopes should contain("entity.name.type.bnf")
      toks.filter(_.text == "<digit>").map(_.scopes).head should contain("entity.name.type.bnf")
      toks.filter(_.text == "<digit>").map(_.scopes).last should contain("entity.name.function.bnf")
      scopesOf(toks, "::=") should contain("keyword.operator.definition.bnf")
      scopesOf(toks, "|") should contain("keyword.operator.alternative.bnf")
      scopesOf(toks, "<Boolean expression>") should contain("entity.name.type.bnf")
      toks.find(_.text.contains("goto")).get.scopes should contain("string.quoted.double.bnf")
    }

    "leaves a bare terminal plain, the less-than sign included" in {
      val toks = tokensOf("bnf", report)
      toks.filter(t => t.text.contains("<") && !t.text.contains("<r") && !t.text.matches("<[A-Za-z].*")).foreach { t =>
        t.scopes.filterNot(_ == "source.bnf") shouldBe empty
      }
      toks.filter(_.text.contains("7")).foreach(_.scopes.filterNot(_ == "source.bnf") shouldBe empty)
      toks.filter(_.text.contains("then")).foreach(_.scopes.filterNot(_ == "source.bnf") shouldBe empty)
    }
  }

  /** No scope but the grammar's own on any token that is `word` once trimmed. */
  private def plain(lang: String, toks: Seq[HlToken], word: String) =
    wordScopes(toks, word).flatten.filterNot(_ == s"source.$lang") shouldBe empty

  private def anyHas(toks: Seq[HlToken], text: String, scope: String) =
    withClue(s"'$text' as $scope: ") {
      toks.filter(_.text == text).exists(_.scopes.contains(scope)) shouldBe true
    }

  "go" - {
    val src =
      """package main
        |
        |import "fmt"
        |
        |// Dist is the distance between two points.
        |func (p *Point) Dist(q Point) float64 {
        |	return math.Sqrt(dx*dx + dy*dy)
        |}
        |
        |type Point struct{ X, Y int }
        |
        |func main() {
        |	ch := make(chan int)
        |	s := `raw \n`
        |	r := '\n'
        |	fmt.Printf("%d items\n", len(xs))
        |	for i := range xs {
        |		if x != nil {
        |			break
        |		}
        |	}
        |}""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("go")
      ownLoadWarnings("go") shouldBe empty
    }

    "colours declarations, keywords, predeclared names and calls" in {
      val toks = tokensOf("go", src)
      scopesOf(toks, "package") should contain("keyword.other.go")
      scopesOf(toks, "main") should contain("entity.name.namespace.go")
      anyHas(toks, "main", "entity.name.function.go")
      scopesOf(toks, "Dist") should contain("entity.name.function.go")
      anyHas(toks, "Point", "entity.name.type.go")
      scopesOf(toks, "float64") should contain("storage.type.go")
      scopesOf(toks, "Sqrt") should contain("entity.name.function.call.go")
      scopesOf(toks, "chan") should contain("keyword.other.go")
      scopesOf(toks, "make") should contain("support.function.builtin.go")
      scopesOf(toks, "len") should contain("support.function.builtin.go")
      scopesOf(toks, "range") should contain("keyword.control.go")
      scopesOf(toks, "nil") should contain("constant.language.go")
      scopesOf(toks, ":=") should contain("keyword.operator.go")
      toks.find(_.text.contains("Dist is")).get.scopes should contain("comment.line.double-slash.go")
    }

    "reads interpreted, raw and rune literals" in {
      val toks = tokensOf("go", src)
      scopesOf(toks, "fmt") should contain("string.quoted.double.go")
      val raw = toks.find(_.text.contains("raw")).get
      raw.scopes should contain("string.quoted.raw.go")
      raw.text should include("\\n") // a raw string has no escapes
      anyHas(toks, "\\n", "constant.character.escape.go")
      toks.filter(_.text == "\\n").exists(_.scopes.contains("string.quoted.single.go")) shouldBe true
      scopesOf(toks, "%d") should contain("constant.other.placeholder.go")
    }

    "reads every number form, and leaves a keyword inside a longer name plain" in {
      val toks = tokensOf("go", "ifx := 0x1F + 0o17 + 0b101 + 1_000 + 2.5e-3i + .5 + rangeOf + nilable")
      for n <- Seq("0x1F", "0o17", "0b101", "1_000", "2.5e-3i", ".5") do scopesOf(toks, n) should contain("constant.numeric.go")
      for n <- Seq("ifx", "rangeOf", "nilable") do plain("go", toks, n)
    }
  }

  "rust" - {
    val src =
      """//! A point.
        |#[derive(Debug, Clone)]
        |pub struct Point<'a> { name: &'a str, x: f64 }
        |
        |impl<'a> Point<'a> {
        |    pub fn new(name: &'a str) -> Self { Self { name, x: 0.0 } }
        |}
        |
        |fn main() {
        |    let mut v: Vec<i32> = vec![1, 2, 3];
        |    let s = r#"raw "quoted" \n"#;
        |    let c = '\n';
        |    println!("{} and {:>8.2}", v.len(), 1.5f32);
        |    match v.first() { Some(n) => {}, None => {} }
        |    /* outer /* inner */ still */
        |    let m = std::cmp::max(1u8, 2);
        |}""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("rust")
      ownLoadWarnings("rust") shouldBe empty
    }

    "colours declarations, keywords, types, macros and calls" in {
      val toks = tokensOf("rust", src)
      scopesOf(toks, "struct") should contain("keyword.other.rust")
      scopesOf(toks, "Point") should contain("entity.name.type.rust")
      scopesOf(toks, "new") should contain("entity.name.function.rust")
      scopesOf(toks, "main") should contain("entity.name.function.rust")
      scopesOf(toks, "Self") should contain("variable.language.self.rust")
      scopesOf(toks, "mut") should contain("keyword.other.rust")
      scopesOf(toks, "match") should contain("keyword.control.rust")
      scopesOf(toks, "i32") should contain("storage.type.rust")
      scopesOf(toks, "Vec") should contain("entity.name.type.rust")
      scopesOf(toks, "vec!") should contain("entity.name.function.macro.rust")
      scopesOf(toks, "println!") should contain("entity.name.function.macro.rust")
      scopesOf(toks, "len") should contain("entity.name.function.call.rust")
      scopesOf(toks, "max") should contain("entity.name.function.call.rust")
      scopesOf(toks, "std") should contain("entity.name.namespace.rust")
      scopesOf(toks, "Some") should contain("constant.language.rust")
      scopesOf(toks, "->") should contain("keyword.operator.rust")
      toks.find(_.text.contains("derive")).get.scopes should contain("meta.attribute.rust")
      toks.find(_.text.contains("A point")).get.scopes should contain("comment.line.documentation.rust")
    }

    "tells a lifetime from a character, and reads raw strings and nested comments" in {
      val toks = tokensOf("rust", src)
      scopesOf(toks, "'a") should contain("storage.modifier.lifetime.rust")
      toks.filter(_.text == "\\n").exists(_.scopes.contains("string.quoted.single.rust")) shouldBe true
      val raw = toks.find(_.text.contains("quoted")).get
      raw.scopes should contain("string.quoted.raw.rust")
      raw.text should include("\\n")
      toks.find(_.text.contains("still")).get.scopes should contain("comment.block.rust")
      scopesOf(toks, "{:>8.2}") should contain("constant.other.placeholder.rust")
    }

    "reads typed numbers, and leaves a keyword inside a longer name plain" in {
      val toks = tokensOf("rust", "let fnx = 1.5f32 + 1u8 + 0xFF_u32 + 1_000 + 0b1010 + matcher + selfish;")
      for n <- Seq("1.5f32", "1u8", "1_000", "0b1010") do scopesOf(toks, n) should contain("constant.numeric.rust")
      for n <- Seq("fnx", "matcher", "selfish") do plain("rust", toks, n)
    }
  }

  "erlang" - {
    val src =
      """-module(ring).
        |-export([start/1]).
        |-record(point, {x = 0, y = 0}).
        |
        |%% start a ring of N processes
        |start(N) when N > 0 ->
        |    Pids = [spawn(fun() -> loop(self()) end) || _ <- lists:seq(1, N)],
        |    io:format("~p pids~n", [length(Pids)]),
        |    P = #point{x = 1},
        |    C = $a,
        |    case N rem 2 of
        |        0 -> ok;
        |        _ -> {error, 'Odd one', 16#FF, ?MODULE}
        |    end.""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("erlang")
      ownLoadWarnings("erlang") shouldBe empty
    }

    "colours attributes, the function a clause defines, variables and calls" in {
      val toks = tokensOf("erlang", src)
      toks.find(_.text.contains("module")).get.scopes should contain("keyword.other.attribute.erlang")
      anyHas(toks, "start", "entity.name.function.erlang")
      scopesOf(toks, "when") should contain("keyword.control.erlang")
      scopesOf(toks, "N") should contain("variable.other.erlang")
      scopesOf(toks, "Pids") should contain("variable.other.erlang")
      scopesOf(toks, "spawn") should contain("support.function.builtin.erlang")
      scopesOf(toks, "fun") should contain("keyword.control.erlang")
      scopesOf(toks, "loop") should contain("entity.name.function.call.erlang")
      scopesOf(toks, "lists") should contain("entity.name.namespace.erlang")
      scopesOf(toks, "seq") should contain("entity.name.function.call.erlang")
      scopesOf(toks, "rem") should contain("keyword.operator.word.erlang")
      scopesOf(toks, "ok") should contain("constant.language.erlang")
      scopesOf(toks, "->") should contain("keyword.operator.erlang")
      toks.find(_.text.contains("start a ring")).get.scopes should contain("comment.line.percentage.erlang")
    }

    "reads strings, format directives, characters, records, macros and radix numbers" in {
      val toks = tokensOf("erlang", src)
      scopesOf(toks, "~p") should contain("constant.other.placeholder.erlang")
      scopesOf(toks, "~n") should contain("constant.other.placeholder.erlang")
      scopesOf(toks, "$a") should contain("constant.character.erlang")
      anyHas(toks, "point", "entity.name.type.record.erlang")
      scopesOf(toks, "?MODULE") should contain("entity.name.function.macro.erlang")
      scopesOf(toks, "16#FF") should contain("constant.numeric.erlang")
      toks.find(_.text.contains("Odd one")).get.scopes should contain("constant.other.symbol.quoted.erlang")
    }

    "leaves a plain atom and a keyword inside a longer name plain" in {
      val toks = tokensOf("erlang", "f() -> {whenever, ender, funny, okay}.")
      for n <- Seq("whenever", "ender", "funny", "okay") do plain("erlang", toks, n)
    }
  }

  "prolog" - {
    val src =
      """:- module(family, [parent/2]).
        |% facts
        |parent(tom, bob).
        |ancestor(X, Y) :- parent(X, Y).
        |ancestor(X, Y) :- parent(X, Z), ancestor(Z, Y).
        |len([], 0).
        |len([_|T], N) :- len(T, N0), N is N0 + 1, !.
        |greet :- format("Hello ~w~n", ['World']), \+ fail.
        |code(C) :- C = 0'a, X == 'it''s'.""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("prolog")
      ownLoadWarnings("prolog") shouldBe empty
    }

    "colours directives, the predicate a clause defines, goals and variables" in {
      val toks = tokensOf("prolog", src)
      scopesOf(toks, ":-") should contain("keyword.operator.directive.prolog")
      scopesOf(toks, "module") should contain("keyword.other.directive.prolog")
      anyHas(toks, "parent", "entity.name.function.prolog")
      anyHas(toks, "parent", "entity.name.function.call.prolog")
      anyHas(toks, "ancestor", "entity.name.function.prolog")
      anyHas(toks, "greet", "entity.name.function.prolog")
      anyHas(toks, ":-", "keyword.control.prolog")
      scopesOf(toks, "X") should contain("variable.other.prolog")
      scopesOf(toks, "_") should contain("variable.other.prolog")
      scopesOf(toks, "is") should contain("keyword.operator.word.prolog")
      scopesOf(toks, "!") should contain("keyword.control.prolog")
      scopesOf(toks, "\\+") should contain("keyword.control.prolog")
      scopesOf(toks, "fail") should contain("constant.language.prolog")
      scopesOf(toks, "format") should contain("support.function.builtin.prolog")
      toks.find(_.text.contains("facts")).get.scopes should contain("comment.line.percentage.prolog")
    }

    "reads strings, quoted atoms with doubled quotes, format directives and character codes" in {
      val toks = tokensOf("prolog", src)
      scopesOf(toks, "~w~n") should contain("constant.other.placeholder.prolog")
      scopesOf(toks, "0'a") should contain("constant.numeric.prolog")
      // the doubled quote is a quote inside the atom, not its end followed by a second atom
      scopesOf(toks, "''") should contain("constant.character.escape.prolog")
      scopesOf(toks, "s'") should contain("string.quoted.single.prolog")
      toks.find(_.text.contains("World")).get.scopes should contain("string.quoted.single.prolog")
      toks.find(_.text.contains("Hello")).get.scopes should contain("string.quoted.double.prolog")
    }

    "leaves a plain atom and a keyword inside a longer name plain" in {
      val toks = tokensOf("prolog", "f :- g(tom, isotope, failing, notable).")
      for n <- Seq("tom", "isotope", "failing", "notable") do plain("prolog", toks, n)
    }
  }

  "clojure" - {
    val src =
      """(ns example.core
        |  (:require [clojure.string :as str]))
        |
        |;; greet someone
        |(defn greet
        |  "Say hello."
        |  [name]
        |  (println (str "Hello, " name "!")))
        |
        |(def ^:private limit 10)
        |(defrecord Point [x y])
        |
        |(let [xs (map inc (range 10)) r #"\d+" c \a]
        |  (if-let [n (first xs)] (* n 22/7) nil))
        |
        |#_(ignored form)
        |(defn- helper [m] (assoc m :k 0xFF))""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("clojure")
      ownLoadWarnings("clojure") shouldBe empty
    }

    "colours def forms, the names they define, special forms and core functions" in {
      val toks = tokensOf("clojure", src)
      scopesOf(toks, "ns") should contain("keyword.control.definition.clojure")
      scopesOf(toks, "example.core") should contain("entity.name.namespace.clojure")
      scopesOf(toks, "defn") should contain("keyword.control.definition.clojure")
      scopesOf(toks, "greet") should contain("entity.name.function.clojure")
      scopesOf(toks, "limit") should contain("variable.other.definition.clojure")
      scopesOf(toks, "Point") should contain("entity.name.type.clojure")
      scopesOf(toks, "helper") should contain("entity.name.function.clojure")
      scopesOf(toks, "let") should contain("keyword.control.clojure")
      scopesOf(toks, "if-let") should contain("keyword.control.clojure")
      scopesOf(toks, "println") should contain("support.function.clojure")
      scopesOf(toks, "map") should contain("support.function.clojure")
      scopesOf(toks, ":require") should contain("constant.other.keyword.clojure")
      scopesOf(toks, ":k") should contain("constant.other.keyword.clojure")
      scopesOf(toks, "nil") should contain("constant.language.clojure")
      toks.find(_.text.contains("greet someone")).get.scopes should contain("comment.line.semicolon.clojure")
    }

    "reads strings, regexes, characters, ratios, radix numbers and the discard marker" in {
      val toks = tokensOf("clojure", src)
      toks.find(_.text.contains("Say hello")).get.scopes should contain("string.quoted.double.clojure")
      scopesOf(toks, "\\d") should contain("string.regexp.clojure")
      scopesOf(toks, "\\a") should contain("constant.character.clojure")
      scopesOf(toks, "22/7") should contain("constant.numeric.clojure")
      scopesOf(toks, "0xFF") should contain("constant.numeric.clojure")
      scopesOf(toks, "#_") should contain("comment.other.discard.clojure")
    }

    "colours a form's name only where it opens a list, and only when the whole symbol matches" in {
      val toks = tokensOf("clojure", "(if-letx 1) (mapper 2) (defn2 3) [map] [let]")
      for n <- Seq("if-letx", "mapper", "defn2", "map", "let") do plain("clojure", toks, n)
    }
  }

  "sql" - {
    val src =
      """-- the orders table
        |CREATE TABLE IF NOT EXISTS orders (
        |  id SERIAL PRIMARY KEY,
        |  customer_name VARCHAR(100) NOT NULL,
        |  total NUMERIC(10, 2) DEFAULT 0.00
        |);
        |select o.id, count(*) as n, coalesce(total, 0)
        |from orders o left join "Order Items" i on i.order_id = o.id
        |where o.customer_name like 'O''Brien%' and total >= $1
        |group by o.id order by n desc;
        |/* done */""".stripMargin

    "is bundled, and the engine compiles every pattern in it" in {
      CodeHighlight.availableLanguages should contain("sql")
      ownLoadWarnings("sql") shouldBe empty
    }

    "colours the name a CREATE defines, keywords in either case, types and functions" in {
      val toks = tokensOf("sql", src)
      toks.find(_.text.contains("CREATE")).get.scopes should contain("keyword.other.ddl.sql")
      scopesOf(toks, "orders") should contain("entity.name.type.sql")
      scopesOf(toks, "SERIAL") should contain("storage.type.sql")
      scopesOf(toks, "VARCHAR") should contain("storage.type.sql")
      scopesOf(toks, "PRIMARY") should contain("keyword.other.ddl.sql")
      scopesOf(toks, "NULL") should contain("constant.language.sql")
      scopesOf(toks, "select") should contain("keyword.other.dml.sql")
      scopesOf(toks, "from") should contain("keyword.other.dml.sql")
      scopesOf(toks, "desc") should contain("keyword.other.dml.sql")
      scopesOf(toks, "like") should contain("keyword.operator.word.sql")
      scopesOf(toks, "count") should contain("support.function.sql")
      scopesOf(toks, "coalesce") should contain("support.function.sql")
      scopesOf(toks, ">=") should contain("keyword.operator.sql")
      toks.find(_.text.contains("orders table")).get.scopes should contain("comment.line.double-dash.sql")
      toks.find(_.text.contains("done")).get.scopes should contain("comment.block.sql")
    }

    "reads strings with doubled quotes, quoted identifiers, numbers and parameters" in {
      val toks = tokensOf("sql", src)
      scopesOf(toks, "''") should contain("constant.character.escape.sql")
      toks.find(_.text.contains("Brien")).get.scopes should contain("string.quoted.single.sql")
      scopesOf(toks, "\"Order Items\"") should contain("variable.other.quoted.sql")
      scopesOf(toks, "0.00") should contain("constant.numeric.sql")
      scopesOf(toks, "$1") should contain("variable.parameter.sql")
    }

    "leaves a keyword inside a longer name plain" in {
      val toks = tokensOf("sql", "SELECT selected, order_id, endpoint, nullable FROM t")
      for n <- Seq("selected", "order_id", "endpoint", "nullable") do plain("sql", toks, n)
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
