package io.github.edadma.texish.parser

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

import scala.collection.mutable.ArrayBuffer

import io.github.edadma.texish.{Box, CharBox, CodeFile, CodeHighlight, Color, HBox, HeadlessTypesetter, ListingStrip, TexishException, Typesetter}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** Listings read from a file: `\codefile` and `\verbatimfile`, and the CodeFile selection behind them (line ranges,
  * `// tag::name[]` … `// end::name[]` regions, marker stripping, dedent). */
class CodeFileTests extends AnyFreeSpec with Matchers:

  private val source =
    """object Main:
      |  // tag::main[]
      |  def main(): Unit =
      |    // tag::body[]
      |    val x = 1
      |
      |    println(x)
      |    // end::body[]
      |    # tag::other[]
      |    done()
      |    # end::other[]
      |  // end::main[]
      |""".stripMargin

  // as \codefile selects: an excerpt (range or region) dedented, the whole file exact
  private def sel(range: Option[String] = None, region: Option[String] = None): Seq[String] =
    CodeFile.select(source, range, region, dedent = range.isDefined || region.isDefined).fold(msg => fail(msg), identity)

  private def err(text: String, range: Option[String] = None, region: Option[String] = None): String =
    CodeFile.select(text, range, region).fold(identity, ls => fail(s"expected an error, got $ls"))

  "CodeFile.select" - {
    "takes the whole file without its marker lines" in {
      sel() shouldBe Seq("object Main:", "  def main(): Unit =", "    val x = 1", "", "    println(x)", "    done()")
    }

    "takes an inclusive 1-based line range, numbered as in the file" in {
      sel(range = Some("5-7")) shouldBe Seq("val x = 1", "", "println(x)")
      sel(range = Some("1")) shouldBe Seq("object Main:")
    }

    "takes open-ended ranges" in {
      sel(range = Some("10-")) shouldBe Seq("done()")
      sel(range = Some("-1")) shouldBe Seq("object Main:")
    }

    "drops marker lines inside a range" in {
      sel(range = Some("3-6")) shouldBe Seq("def main(): Unit =", "  val x = 1")
    }

    "takes a region, dedented" in {
      sel(region = Some("body")) shouldBe Seq("val x = 1", "", "println(x)")
    }

    "strips the markers of nested and other regions from a region" in {
      sel(region = Some("main")) shouldBe Seq("def main(): Unit =", "  val x = 1", "", "  println(x)", "  done()")
    }

    "recognises # markers as well as //" in {
      sel(region = Some("other")) shouldBe Seq("done()")
    }

    "joins the pieces of a region tagged more than once" in {
      val text = "// tag::a[]\none\n// end::a[]\ntwo\n// tag::a[]\nthree\n// end::a[]\n"
      CodeFile.select(text, None, Some("a"), dedent = true) shouldBe Right(Seq("one", "three"))
    }

    "keeps a line that merely mentions a marker" in {
      CodeFile.marker("""println("// tag::x[]")""") shouldBe None
      CodeFile.marker("  // tag::x[]  ") shouldBe Some(("tag", "x"))
      CodeFile.marker("-- end::x.y-z[]") shouldBe Some(("end", "x.y-z"))
    }

    "dedents by the common leading whitespace only" in {
      CodeFile.dedent(Seq("    a", "      b", "", "    c")) shouldBe Seq("a", "  b", "", "c")
    }

    "tolerates CRLF line endings" in {
      CodeFile.select("a\r\n// tag::r[]\r\n  b\r\n// end::r[]\r\n", None, Some("r"), dedent = true) shouldBe Right(Seq("b"))
    }

    "reports an unknown region, naming the ones there are" in {
      val e = err(source, region = Some("nope"))
      e should include("no region 'nope'")
      e should include("main, body, other")
    }

    "reports an unclosed region" in {
      err("// tag::r[]\nx\n", region = Some("r")) should include("never closed")
    }

    "reports an empty region" in {
      err("// tag::r[]\n// end::r[]\n", region = Some("r")) should include("region 'r' is empty")
    }

    "reports an empty range" in {
      err(source, range = Some("7-5")) should include("empty line range")
      err(source, range = Some("40-50")) should include("empty line range")
      err(source, range = Some("x")) should include("bad line range")
    }

    "refuses a range and a region together" in {
      err(source, range = Some("1-2"), region = Some("main")) should include("not both")
    }
  }

  "CodeFile.expandTabs" - {
    "expands each tab to the next 8-column stop, as a terminal shows it" in {
      CodeFile.expandTabs("one\ttwo\tthree") shouldBe "one     two     three"
      CodeFile.expandTabs("\tx") shouldBe "        x"
      CodeFile.expandTabs("1234567\tx") shouldBe "1234567 x"
      CodeFile.expandTabs("12345678\tx") shouldBe "12345678        x"
      CodeFile.expandTabs("a\t\tb") shouldBe "a               b"
      CodeFile.expandTabs("no tabs") shouldBe "no tabs"
    }

    "is applied to a file's lines before dedenting, so the file's own columns are kept" in {
      CodeFile.select("\tif x:\n\t\ty\n", None, None, dedent = true) shouldBe Right(Seq("if x:", "        y"))
      CodeFile.select("  a\n\tb\n", None, None, dedent = true) shouldBe Right(Seq("a", "      b"))
      CodeFile.select("  a\n\tb\n", None, None) shouldBe Right(Seq("  a", "        b"))
    }
  }

  "CodeFile.languageFor" - {
    "takes the extension, mapping the few that differ from a grammar name" in {
      CodeFile.languageFor("programs/ch01/hello.avin") shouldBe "avin"
      CodeFile.languageFor("a/b.py") shouldBe "python"
      CodeFile.languageFor("Makefile") shouldBe ""
    }

    "maps the extensions of Fortran, Haskell, Standard ML, Smalltalk, Simula, ALGOL and BNF to their grammars" in {
      for ext <- Seq("f", "for", "f77", "f90", "f95", "f03", "f08") do CodeFile.languageFor(s"src/sum.$ext") shouldBe "fortran"
      CodeFile.languageFor("src/Main.hs") shouldBe "haskell"
      for ext <- Seq("sml", "sig", "fun") do CodeFile.languageFor(s"src/tree.$ext") shouldBe "sml"
      CodeFile.languageFor("src/Point.st") shouldBe "smalltalk"
      CodeFile.languageFor("src/point.sim") shouldBe "simula"
      for ext <- Seq("alg", "a60") do CodeFile.languageFor(s"src/jensen.$ext") shouldBe "algol"
      CodeFile.languageFor("grammar/algol.bnf") shouldBe "bnf"
    }

    "maps Scheme's and Common Lisp's extensions to their grammars" in {
      for ext <- Seq("scm", "ss", "sld", "sls", "sps") do CodeFile.languageFor(s"sicp/gcd.$ext") shouldBe "scheme"
      for ext <- Seq("lisp", "lsp", "cl", "asd") do CodeFile.languageFor(s"src/gcd.$ext") shouldBe "lisp"
    }

    "maps the extensions of SQL, Prolog, Erlang, Go, Rust and Clojure to their grammars" in {
      CodeFile.languageFor("db/schema.sql") shouldBe "sql"
      for ext <- Seq("pl", "pro", "prolog") do CodeFile.languageFor(s"src/family.$ext") shouldBe "prolog"
      for ext <- Seq("erl", "hrl") do CodeFile.languageFor(s"src/ring.$ext") shouldBe "erlang"
      CodeFile.languageFor("cmd/main.go") shouldBe "go"
      CodeFile.languageFor("src/main.rs") shouldBe "rust"
      for ext <- Seq("clj", "cljs", "cljc", "edn") do CodeFile.languageFor(s"src/core.$ext") shouldBe "clojure"
    }

    "every extension it maps names a bundled grammar" in {
      val exts = Seq("py", "sh", "sc", "h", "scm", "lsp", "f90", "hs", "sig", "st", "sim", "alg", "pl", "pro", "erl", "hrl",
        "rs", "clj", "cljs", "cljc", "edn", "sql", "go")
      for ext <- exts do CodeHighlight.availableLanguages should contain(CodeFile.languageFor(s"x.$ext"))
    }
  }

  // ---- the primitives ----

  private class Capture extends HeadlessTypesetter:
    val added = ArrayBuffer[Box]()
    override infix def add(box: Box): Typesetter =
      added += box
      super.add(box)

  private def lineTexts(t: Capture): Seq[String] =
    t.added.collect { case h: HBox => h.boxes.map(_.asInstanceOf[CharBox].text).mkString }.toSeq

  private val zapGrammar =
    """{"scopeName": "source.zap", "patterns": [{"match": "\\bzap\\b", "name": "keyword.control.zap"}]}"""

  /** A fixture whose document directory is a fresh temp directory holding the given (relative path -> content) files. */
  private def withFiles(files: (String, String)*)(body: (Capture, Processor) => Unit): Unit =
    val dir = Files.createTempDirectory("texish-codefile-")
    files.foreach { (name, content) =>
      val p = dir.resolve(name)
      Files.createDirectories(p.getParent)
      Files.write(p, content.getBytes(StandardCharsets.UTF_8))
    }
    val t       = new Capture
    val handler = new TypesetterHandler(t)
    val proc    = new Processor(handler)
    registerTypesettingPrimitives(proc, handler)
    proc.setBaseDir(dir.toString)
    body(t, proc)

  "\\codefile" - {
    "sets a whole file, one line box per line, in the code face" in {
      withFiles("hello.txt" -> "first\n  second\n") { (t, proc) =>
        proc.process("\\codefile{hello.txt}")
        lineTexts(t) shouldBe Seq("first", "  second")
        proc.process("\\code{x}")
        val fonts = t.added.collect { case h: HBox => h.boxes.head.asInstanceOf[CharBox].font }
        fonts.distinct.length shouldBe 1 // the face \code sets in
      }
    }

    "takes lines: and region: options" in {
      withFiles("p.txt" -> source) { (t, proc) =>
        proc.process("\\codefile lines:5-7 {p.txt}")
        lineTexts(t) shouldBe Seq("val x = 1", " ", "println(x)") // an empty line is set as one space
        t.added.clear()
        proc.process("\\codefile region:other {p.txt}")
        lineTexts(t) shouldBe Seq("done()")
        t.added.clear()
        proc.process("\\codefile lines:3 {p.txt}")
        lineTexts(t) shouldBe Seq("def main(): Unit =")
      }
    }

    "highlights by the file's extension when a grammar of that name is found" in {
      withFiles("zap.tmLanguage.json" -> zapGrammar, "a.zap" -> "zap here\n") { (t, proc) =>
        proc.process("\\codefile{a.zap}")
        val runs = t.added.collect { case h: HBox => h }.head.boxes.map(_.asInstanceOf[CharBox])
        runs.find(_.text == "zap").get.color shouldBe Color("#a626a4")
      }
    }

    "takes an explicit lang:" in {
      withFiles("zap.tmLanguage.json" -> zapGrammar, "a.txt" -> "zap here\n") { (t, proc) =>
        proc.process("\\codefile lang:zap {a.txt}")
        val runs = t.added.collect { case h: HBox => h }.head.boxes.map(_.asInstanceOf[CharBox])
        runs.find(_.text == "zap").get.color shouldBe Color("#a626a4")
      }
    }

    "an excerpt is coloured as its lines stand in the whole file" - {
      val theme = io.github.edadma.highlighter.Theme.OneLight

      def rows(t: Capture): Seq[Seq[CharBox]] =
        t.added.collect { case h: HBox => h.boxes.map(_.asInstanceOf[CharBox]) }.toSeq
      def ink(t: Capture, word: String): Color =
        rows(t).flatten.find(_.text.trim == word).getOrElse(fail(s"no run '$word' in ${rows(t).map(_.map(_.text))}")).color

      val hall =
        """actor Hall(seats: int) receives Msg
          |  var left = seats
          |
          |  // tag::arms[]
          |  receive
          |    Book(n) ->
          |      left -= n
          |
          |    _ -> stay
          |  // end::arms[]
          |
          |main() = run()
          |""".stripMargin

      "a line range from inside a declaration's body" in {
        withFiles("hall.avin" -> hall) { (t, proc) =>
          proc.process("\\codefile lines:5-9 {hall.avin}")
          lineTexts(t) shouldBe Seq("receive", "  Book(n) ->", "    left -= n", " ", "  _ -> stay")
          ink(t, "receive") shouldBe Color(theme.keyword)
          ink(t, "stay") shouldBe Color(theme.keyword)
        }
      }

      "a region, whose marker lines count for nothing" in {
        withFiles("hall.avin" -> hall) { (t, proc) =>
          proc.process("\\codefile region:arms {hall.avin}")
          lineTexts(t) shouldBe Seq("receive", "  Book(n) ->", "    left -= n", " ", "  _ -> stay")
          ink(t, "receive") shouldBe Color(theme.keyword)
        }
      }

      "with lang: given as the file's own language" in {
        withFiles("hall.avin" -> hall) { (t, proc) =>
          proc.process("\\codefile lang:avin lines:5 {hall.avin}")
          ink(t, "receive") shouldBe Color(theme.keyword)
        }
      }

      "one that starts inside a block comment, and the code after it" in {
        withFiles("a.c" -> "/* one\n   return two\n   three */\nreturn 0;\n") { (t, proc) =>
          proc.process("\\codefile lines:2-4 {a.c}")
          lineTexts(t) shouldBe Seq("   return two", "   three */", "return 0;")
          rows(t).head.map(_.color).distinct shouldBe Seq(Color(theme.comment))
          ink(t, "return") shouldBe Color(theme.keyword)
        }
      }

      "one that starts inside a multi-line string" in {
        withFiles("a.py" -> "s = \"\"\"one\n  return two\n\"\"\"\nreturn s\n") { (t, proc) =>
          proc.process("\\codefile lines:2 {a.py}")
          lineTexts(t) shouldBe Seq("return two")
          rows(t).head.map(_.color).distinct shouldBe Seq(Color(theme.string))
        }
      }

      "but alone where lang: is not the file's own language, which the rest of the file is not in" in {
        val doc = "/* prose, never closed\n\n    return 0;\n"
        withFiles("doc.md" -> doc, "doc.txt" -> doc) { (t, proc) =>
          for name <- Seq("doc.md", "doc.txt") do
            t.added.clear()
            proc.process(s"\\codefile lang:c lines:3 {$name}")
            lineTexts(t) shouldBe Seq("return 0;")
            ink(t, "return") shouldBe Color(theme.keyword)
        }
      }

      "the runs of every excerpt join to exactly its lines" in {
        val Right(hl) = CodeHighlight.forLanguage("avin"): @unchecked
        val n         = CodeFile.lines(hall).length
        for a <- 1 to n; b <- a to n; dedent <- Seq(true, false) do
          CodeFile.excerpt(hall, Some(s"$a-$b"), None, dedent).foreach { e =>
            val styled = CodeHighlight.styledLines(hl, CodeHighlight.themes("onelight"), e.context.mkString("\n"))
            withClue(s"$a-$b $dedent") { e.runs(styled).map(_.map(_.text).mkString) shouldBe e.lines }
          }
      }
    }

    "sets an unknown extension plain rather than failing" in {
      withFiles("a.qqq" -> "x y\n") { (t, proc) =>
        proc.process("\\codefile{a.qqq}")
        lineTexts(t) shouldBe Seq("x y")
      }
    }

    "resolves its path against the directory of the included file that holds it" in {
      withFiles(
        "chapters/ch01.texish" -> "\\codefile{../code/ch01/hello.txt}\n\\verbatimfile{hello.out}\n",
        "chapters/hello.out"   -> "chapter output\n",
        "hello.out"            -> "document output\n",
        "code/ch01/hello.txt"  -> "chapter code\n",
      ) { (t, proc) =>
        proc.process("\\include{chapters/ch01.texish}\n\\verbatimfile{hello.out}\n")
        lineTexts(t) shouldBe Seq("chapter code", "chapter output", "document output")
      }
    }

    "still resolves against the included file after a \\mono{// …} in it (0.34.9)" in {
      // before 0.34.9 the `//` opened a comment that swallowed the closing brace, the group ran on past the end of the
      // included file, and the listing after it resolved against the root file's directory
      withFiles(
        "chapters/ch01.texish" -> "The file starts \\mono{// avin.hocon} as a comment.\n\n\\verbatimfile{hello.out}\n",
        "chapters/hello.out"   -> "chapter output\n",
        "hello.out"            -> "document output\n",
      ) { (t, proc) =>
        proc.process("\\include{chapters/ch01.texish}\n")
        val listed = t.added.collect {
          case h: HBox if h.boxes.nonEmpty && h.boxes.forall(_.isInstanceOf[CharBox]) =>
            h.boxes.map(_.asInstanceOf[CharBox].text).mkString
        }
        listed should contain("chapter output")
        listed should not contain "document output"
      }
    }

    "reports a missing file" in {
      withFiles() { (_, proc) =>
        val e = the[TexishException] thrownBy proc.process("\\codefile{gone.avin}")
        e.getMessage should include("cannot read file 'gone.avin'")
      }
    }

    "reports an unknown region, an empty range and an unknown option" in {
      withFiles("p.txt" -> source) { (_, proc) =>
        (the[TexishException] thrownBy proc.process("\\codefile region:nope {p.txt}")).getMessage should
          include("no region 'nope'")
        (the[TexishException] thrownBy proc.process("\\codefile lines:9-2 {p.txt}")).getMessage should
          include("empty line range")
        (the[TexishException] thrownBy proc.process("\\codefile colour:red {p.txt}")).getMessage should
          include("unknown option 'colour:'")
      }
    }
  }

  "\\verbatimfile" - {
    "sets a file plain in the typewriter face, like the verbatim environment" in {
      withFiles("hello.out" -> "Hello, world!\n") { (t, proc) =>
        proc.process("\\verbatimfile{hello.out}")
        lineTexts(t) shouldBe Seq("Hello, world!")
      }
      withFiles() { (t, proc) =>
        proc.process("\\begin{verbatim}\nHello, world!\n\\end{verbatim}")
        val viaEnv = t.added.collect { case h: HBox => h }.head.boxes.head.asInstanceOf[CharBox]
        withFiles("hello.out" -> "Hello, world!\n") { (t2, proc2) =>
          proc2.process("\\verbatimfile{hello.out}")
          val viaFile = t2.added.collect { case h: HBox => h }.head.boxes.head.asInstanceOf[CharBox]
          viaFile.font shouldBe viaEnv.font
          viaFile.color shouldBe viaEnv.color
        }
      }
    }

    "takes the verbatim listing style, not the code one, exactly as the verbatim environment does" in {
      val styles = "\\set codebackground {#f2f2f2}\n\\set verbatimbar {#9a9a9a}\n"
      def strips(t: Capture) = t.added.collect { case s: ListingStrip => s }.toSeq
      withFiles("hello.out" -> "out\n") { (t, proc) =>
        proc.process(styles + "\\begin{verbatim}\nout\n\\end{verbatim}\n")
        val viaEnv = strips(t)
        viaEnv.length shouldBe 1
        viaEnv.head.inset shouldBe 2.0 + 4.0 // the verbatim bar and the default padding
        t.added.clear()
        proc.process("\\verbatimfile{hello.out}")
        val viaFile = strips(t)
        viaFile.length shouldBe 1
        viaFile.head.inset shouldBe viaEnv.head.inset // the bar, not the code tint (which would be 4.0)
      }
      withFiles("hello.out" -> "out\n") { (t, proc) =>
        proc.process("\\set codebackground {#f2f2f2}\n\\verbatimfile{hello.out}")
        strips(t) shouldBe empty // the code family does not reach a verbatim listing
      }
    }

    "accepts the region and line options as \\codefile does" in {
      withFiles("p.txt" -> source) { (t, proc) =>
        proc.process("\\verbatimfile region:other {p.txt}")
        lineTexts(t) shouldBe Seq("    done()") // output is never dedented, not even an excerpt
      }
    }

    "refuses lang:" in {
      withFiles("hello.out" -> "x\n") { (_, proc) =>
        (the[TexishException] thrownBy proc.process("\\verbatimfile lang:zap {hello.out}")).getMessage should
          include("unknown option 'lang:'")
      }
    }
  }

  "a tab in any listing expands to the next 8-column stop, not one space" - {
    val expanded = "one     two     three"

    "the verbatim environment" in {
      withFiles() { (t, proc) =>
        proc.process("\\begin{verbatim}\none\ttwo\tthree\n\\end{verbatim}\n")
        lineTexts(t) shouldBe Seq(expanded)
      }
    }

    "\\verbatimfile" in {
      withFiles("tabs.out" -> "one\ttwo\tthree\n") { (t, proc) =>
        proc.process("\\verbatimfile{tabs.out}")
        lineTexts(t) shouldBe Seq(expanded)
      }
    }

    "\\code and the code environment" in {
      withFiles() { (t, proc) =>
        proc.process("\\code{one\ttwo\tthree}")
        lineTexts(t) shouldBe Seq(expanded)
        t.added.clear()
        proc.process("\\begin{code}\none\ttwo\tthree\n\\end{code}\n")
        lineTexts(t) shouldBe Seq(expanded)
      }
    }

    "\\codefile, highlighted or plain" in {
      withFiles("zap.tmLanguage.json" -> zapGrammar, "a.zap" -> "zap\ttwo\n", "a.qqq" -> "one\ttwo\tthree\n") {
        (t, proc) =>
          proc.process("\\codefile{a.qqq}")
          lineTexts(t) shouldBe Seq(expanded)
          t.added.clear()
          proc.process("\\codefile{a.zap}")
          lineTexts(t) shouldBe Seq("zap     two")
      }
    }
  }
