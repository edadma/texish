package io.github.edadma.texish

/** Selecting the text of a listing read from a file (`\codefile`, `\verbatimfile`): the whole file, a line range, or
  * a named region, with every region-marker line removed. A whole file is set exactly as written; a `\codefile`
  * excerpt (region or line range) has its common leading indentation stripped, `\verbatimfile`'s never.
  *
  * A region is delimited by marker lines in the source, the convention Asciidoctor uses for its tagged includes:
  * {{{
  *   // tag::loop[]
  *   while i < 10 do
  *     i += 1
  *   // end::loop[]
  * }}}
  * A marker is a line whose first non-blank characters are a line-comment opener — `//`, `#`, `--` or `;` — followed
  * by `tag::NAME[]` or `end::NAME[]` and nothing else, so it is an ordinary comment in avin, Scala, Python, shell,
  * SQL, Haskell and Lisp alike. A name is letters, digits, `_`, `-` and `.`. Regions may nest or overlap; a name
  * may be tagged more than once, and its pieces are then joined in file order. Every marker line — of the region
  * selected and of any other — is left out of the result.
  *
  * Pure text in, lines out: the engine primitives read the file and report the `Left` as an error. */
object CodeFile:
  private val Marker = """^\s*(?://|#|--|;)\s*(tag|end)::([A-Za-z0-9_.\-]+)\[\]\s*$""".r

  /** A marker line's kind ("tag" or "end") and region name, or None for an ordinary line. */
  def marker(line: String): Option[(String, String)] =
    line match
      case Marker(kind, name) => Some((kind, name))
      case _                  => None

  /** The file's text as lines: CRLF tolerated, the final line ending not taken for an empty last line, and tabs
    * expanded (see [[expandTabs]]) — before any dedenting, so the columns are the file's own. */
  def lines(text: String): IndexedSeq[String] =
    val s = if text.endsWith("\r\n") then text.dropRight(2) else if text.endsWith("\n") then text.dropRight(1) else text
    s.split("\n", -1).toIndexedSeq.map(l => expandTabs(if l.endsWith("\r") then l.dropRight(1) else l))

  /** The width of a tab stop in a listing, in columns: 8, as a terminal shows tabs. */
  val TabWidth = 8

  /** One line with each tab replaced by the spaces that reach the next multiple-of-[[TabWidth]] column, as a terminal
    * shows it: `"one\ttwo"` is `"one     two"`. Every listing (verbatim, code, and both file commands) sets its lines
    * through this, so a tab never collapses to one space. A line with no tab is returned as it is. */
  def expandTabs(line: String): String =
    if line.indexOf('\t') < 0 then line
    else
      val sb = new StringBuilder
      line.foreach { c =>
        if c == '\t' then
          val n = TabWidth - sb.length % TabWidth
          sb ++= " " * n
        else sb += c
      }
      sb.toString

  /** Parse a `lines:` value — `N`, `A-B`, `A-` (to the end) or `-B` (from the start), 1-based and inclusive — into
    * (first, last) with `last` None for "to the end". */
  def parseRange(spec: String): Either[String, (Int, Option[Int])] =
    val s   = spec.trim
    val bad = Left(s"bad line range '$spec' (expected N, A-B, A- or -B, counting from 1)")
    def num(x: String): Option[Int] = x.trim.toIntOption.filter(_ >= 1)
    s.indexOf('-') match
      case -1 => num(s).map(n => (n, Some(n))).toRight(bad.value)
      case i =>
        val (a, b) = (s.substring(0, i), s.substring(i + 1))
        (a.trim.isEmpty, b.trim.isEmpty) match
          case (true, true)   => bad
          case (true, false)  => num(b).map(n => (1, Some(n))).toRight(bad.value)
          case (false, true)  => num(a).map(n => (n, None)).toRight(bad.value)
          case (false, false) =>
            (num(a), num(b)) match
              case (Some(x), Some(y)) => Right((x, Some(y)))
              case _                  => bad

  /** The lines a listing takes from a file, and the file they stand in. `source` is the file's lines without its
    * marker lines; `taken` the indices in it of the lines chosen, in order; `dedented` whether the leading whitespace
    * common to them is stripped. Keeping the file is what lets an excerpt that starts inside something — a block
    * comment, a multi-line string, a declaration's body — be coloured as it is there. */
  final case class Excerpt(source: IndexedSeq[String], taken: IndexedSeq[Int], dedented: Boolean):
    private val indent: Int = if dedented then commonIndent(taken.map(source)) else 0

    /** The chosen lines as text. */
    def lines: Seq[String] =
      val ls = taken.map(source)
      if dedented then dedent(ls) else ls

    /** The file as far as the last line chosen: all that can bear on how the chosen lines are coloured. */
    def context: Seq[String] = source.take(taken.last + 1)

    /** The chosen lines out of `styled`, the runs of [[context]] line by line, with the same whitespace stripped as
      * [[lines]] strips: the texts of a line's runs join to that line of [[lines]]. */
    def runs(styled: Seq[Seq[CodeRun]]): Seq[Seq[CodeRun]] =
      val all = styled.toIndexedSeq
      taken.map { i =>
        if dedented && source(i).trim.isEmpty then Nil else dropChars(all(i).toList, indent)
      }

    private def dropChars(runs: List[CodeRun], n: Int): List[CodeRun] =
      runs match
        case run :: rest if n > 0 =>
          if run.text.length <= n then dropChars(rest, n - run.text.length)
          else run.copy(text = run.text.substring(n)) :: rest
        case _ => runs

  /** Select from a file's text, as [[excerpt]] does, and answer the lines alone. */
  def select(
      text: String,
      range: Option[String],
      region: Option[String],
      dedent: Boolean = false,
  ): Either[String, Seq[String]] = excerpt(text, range, region, dedent).map(_.lines)

  /** Select from a file's text. `range` (a `lines:` spec) and `region` (a tag name) are both optional and may not be
    * given together; with neither the whole file is taken. Line numbers count every line of the file, markers
    * included, so they match what an editor shows. The result has marker lines removed and leading and trailing blank
    * lines trimmed; every other character is kept, leading spaces included, as LaTeX's `\verbatiminput` and
    * `\lstinputlisting` keep them. Only with `dedent` — `\codefile`'s excerpts, a region or a line range cut from
    * inside a function — is the common leading whitespace of the non-blank lines stripped. */
  def excerpt(
      text: String,
      range: Option[String],
      region: Option[String],
      dedent: Boolean = false,
  ): Either[String, Excerpt] =
    val all   = lines(text)
    val shown = all.indices.filter(i => marker(all(i)).isEmpty)
    val picked: Either[String, IndexedSeq[Int]] =
      (range, region) match
        case (Some(_), Some(_)) => Left("give lines: or region:, not both")
        case (Some(spec), None) =>
          parseRange(spec).flatMap { (first, last) =>
            val end = last.getOrElse(all.length) min all.length
            if last.exists(_ < first) then Left(s"empty line range '$spec': it ends before it starts")
            else if first > all.length then
              Left(s"empty line range '$spec': the file has only ${all.length} line${if all.length == 1 then "" else "s"}")
            else Right(shown.filter(i => i >= first - 1 && i < end))
          }
        case (None, Some(name)) => regionLines(all, name)
        case (None, None)       => Right(shown)
    picked.flatMap { ls =>
      def blank(i: Int) = all(i).trim.isEmpty
      val trimmed       = ls.dropWhile(blank).reverse.dropWhile(blank).reverse
      if trimmed.isEmpty then
        Left(
          region.map(r => s"region '$r' is empty").orElse(range.map(r => s"line range '$r' selects only blank lines"))
            .getOrElse("the file is empty"),
        )
      else
        val at = shown.zipWithIndex.toMap // a line's place in the file once its marker lines are gone
        Right(Excerpt(shown.map(all), trimmed.map(at), dedent))
    }

  /** The indices of the non-marker lines inside every `tag::name[]` … `end::name[]` pair, in file order. */
  private def regionLines(all: IndexedSeq[String], name: String): Either[String, IndexedSeq[Int]] =
    val out     = Vector.newBuilder[Int]
    var openAt  = 0 // 1-based line of the open tag, 0 when outside the region
    var found   = false
    var problem = Option.empty[String]
    for (line, i) <- all.zipWithIndex if problem.isEmpty do
      marker(line) match
        case Some(("tag", `name`)) =>
          if openAt > 0 then problem = Some(s"region '$name' is opened again at line ${i + 1} before it is closed")
          else
            openAt = i + 1
            found = true
        case Some(("end", `name`)) =>
          if openAt == 0 then problem = Some(s"region '$name' is closed at line ${i + 1} but was never opened")
          else openAt = 0
        case Some(_) => // another region's marker: never shown
        case None    => if openAt > 0 then out += i
    problem match
      case Some(p)                => Left(p)
      case None if !found         =>
        val names = all.flatMap(marker).collect { case ("tag", n) => n }.distinct
        Left(
          s"no region '$name'" +
            (if names.isEmpty then " (the file marks no regions)" else s" (it has: ${names.mkString(", ")})"),
        )
      case None if openAt > 0     => Left(s"region '$name' opened at line $openAt is never closed")
      case None                   => Right(out.result())

  /** Strip the common leading whitespace of the non-blank lines; a blank line becomes empty. */
  def dedent(ls: Seq[String]): Seq[String] =
    if ls.forall(_.trim.isEmpty) then ls
    else
      val indent = commonIndent(ls)
      ls.map(l => if l.trim.isEmpty then "" else l.substring(indent))

  /** The length of the leading whitespace common to the non-blank lines. */
  private def commonIndent(ls: Seq[String]): Int =
    ls.filter(_.trim.nonEmpty)
      .map(_.takeWhile(c => c == ' ' || c == '\t'))
      .reduceOption((a, b) => a.zip(b).takeWhile(_ == _).map(_._1).mkString)
      .fold(0)(_.length)

  /** Bundled-grammar names for file extensions that differ from the grammar's name (`.c`, `.java`, `.b`, `.avin`
    * and the rest are their grammar's name already). A C header is C; R7RS libraries and R6RS programs are Scheme,
    * and an ASDF system definition is Common Lisp. `.pl` is Prolog (texish bundles no Perl grammar), an `.hrl`
    * header is Erlang, and EDN is Clojure's data notation. */
  private val extensionLanguages = Map(
    "py"  -> "python",
    "sh"  -> "bash",
    "sc"  -> "scala",
    "h"   -> "c",
    "scm" -> "scheme",
    "ss"  -> "scheme",
    "sld" -> "scheme",
    "sls" -> "scheme",
    "sps" -> "scheme",
    "lsp" -> "lisp",
    "cl"  -> "lisp",
    "asd" -> "lisp",
    "f"   -> "fortran",
    "for" -> "fortran",
    "f77" -> "fortran",
    "f90" -> "fortran",
    "f95" -> "fortran",
    "f03" -> "fortran",
    "f08" -> "fortran",
    "hs"  -> "haskell",
    "sig" -> "sml",
    "fun" -> "sml",
    "st"  -> "smalltalk",
    "sim" -> "simula",
    "alg"  -> "algol",
    "a60"  -> "algol",
    "pl"   -> "prolog",
    "pro"  -> "prolog",
    "erl"  -> "erlang",
    "hrl"  -> "erlang",
    "rs"   -> "rust",
    "clj"  -> "clojure",
    "cljs" -> "clojure",
    "cljc" -> "clojure",
    "edn"  -> "clojure",
  )

  /** The language a file's extension suggests (`hello.avin` → `avin`, `x.py` → `python`), or "" if it has none. */
  def languageFor(path: String): String =
    val base = path.substring(path.lastIndexOf('/') + 1)
    val dot  = base.lastIndexOf('.')
    if dot <= 0 || dot == base.length - 1 then ""
    else
      val ext = base.substring(dot + 1)
      extensionLanguages.getOrElse(ext, ext)
