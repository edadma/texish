package io.github.edadma.texish

import scala.collection.immutable.VectorMap
import scala.collection.mutable

/** A reader for bibliography databases in BibTeX's `.bib` format — the engine half of the `bibliography` package.
  *
  * The engine only READS the file; everything about how an entry looks (the order of its parts, italics, quotes,
  * the citation labels, sorting) is the package's, written in the document language. So the reader turns the file
  * into plain data: one [[Bibtex.Entry]] per entry, each field's value decoded from BibTeX's TeX-flavoured markup to
  * the text it stands for, and the two name lists split into their parts the way BibTeX itself splits them.
  *
  * What is read, of the format: `@type{key, field = value, …}` (or with parentheses), values in braces, in double
  * quotes, bare numbers and `@string` abbreviations (plus the twelve month names BibTeX predefines), joined with `#`;
  * `@string`, `@preamble` and `@comment` blocks; and any text outside an entry, which BibTeX treats as a comment.
  * Field names and entry types are case-insensitive. A malformed entry is an error naming its line.
  *
  * Values are decoded once, here: the protective braces go, runs of white space close up, `~` becomes a no-break
  * space, `--` and `---` become the dashes, ``` `` ``` and `''` become curly quotes, the TeX accent commands
  * (`\"o`, `{\'e}`, `\c{c}`, `\v s`, …) and the special letters (`\ss`, `\o`, `\ae`, `\l`, …) become the Unicode
  * characters they name, `\&` and the other escaped specials become themselves, and any other command is dropped
  * with its argument kept (`\emph{x}` reads `x`) — `\TeX` and `\LaTeX` excepted, which read as their names. The
  * argument of `\url`, `\nolinkurl` or `\path` is an address and is kept exactly as written; a `~` that is meant to be
  * seen in prose is `\textasciitilde` or `\~{}`.
  */
object Bibtex:

  /** One name from an `author` or `editor` list, in BibTeX's four parts: "Donald E. Knuth" is first "Donald E.",
    * last "Knuth"; "Guido van Rossum" has von "van"; "Steele, Jr., Guy L." has jr "Jr.". A name braced whole —
    * `{World Wide Web Consortium}` — is a corporate name and is all `last`.
    */
  case class Name(first: String, von: String, last: String, jr: String)

  /** An entry: its key, its type as written (lowercased), and its fields as written (names lowercased), from which
    * [[fields]] decodes the text and [[names]] the name lists.
    */
  case class Entry(key: String, entryType: String, raw: VectorMap[String, String], line: Int):
    /** Every field decoded to text — except the ones that hold addresses (`url`, `doi`, …), which are kept as
      * written, since a `~` or a `--` in a URL is part of it.
      */
    lazy val fields: VectorMap[String, String] =
      raw.map((k, v) => k -> (if verbatimFields(k) then v.trim else decode(v)))

    /** A name-list field (`author`, `editor`) split into names; empty when the entry has no such field. */
    def names(field: String): Vector[Name] =
      raw.get(field).map(v => splitNames(finish(protectGroups(v)))).getOrElse(Vector.empty)

  private val verbatimFields = Set("url", "doi", "eprint", "file", "isbn", "issn")

  /** The kind an entry type is filed under, so a style needs one rule per kind rather than per BibTeX spelling. */
  def kindOf(entryType: String): String = entryType match
    case "phdthesis" | "mastersthesis" | "thesis"         => "thesis"
    case "online" | "www" | "electronic" | "webpage" | "url" => "web"
    case "conference" | "inproceedings"                    => "inproceedings"
    case "techreport" | "report"                           => "report"
    case other                                             => other

  private val months = VectorMap(
    "jan" -> "January",
    "feb" -> "February",
    "mar" -> "March",
    "apr" -> "April",
    "may" -> "May",
    "jun" -> "June",
    "jul" -> "July",
    "aug" -> "August",
    "sep" -> "September",
    "oct" -> "October",
    "nov" -> "November",
    "dec" -> "December",
  )

  /** Parse a whole `.bib` text. Entries come back in file order; a key seen twice keeps its first entry and the
    * second is reported through `warn`. A malformed entry throws [[Bibtex.ParseError]] naming its line.
    */
  def parse(text: String, warn: String => Unit = _ => ()): Vector[Entry] =
    new Parser(text, warn).entries()

  class ParseError(msg: String, val line: Int) extends Exception(s"line $line: $msg")

  private class Parser(s: String, warn: String => Unit):
    private var i       = 0
    private val strings = mutable.Map[String, String]() ++ months

    private def line(at: Int): Int = s.substring(0, math.min(at, s.length)).count(_ == '\n') + 1
    private def fail(msg: String, at: Int = i): Nothing = throw new ParseError(msg, line(at))
    private def eof: Boolean = i >= s.length
    private def skipWs(): Unit = while !eof && s(i).isWhitespace do i += 1

    private def identifier(): String =
      val start = i
      while !eof && !s(i).isWhitespace && !"{}(),=#\"@%".contains(s(i)) do i += 1
      if i == start then fail(s"expected a name, found ${if eof then "the end of the file" else s"'${s(i)}'"}")
      s.substring(start, i)

    private def expect(c: Char): Unit =
      skipWs()
      if eof || s(i) != c then fail(s"expected '$c'${if eof then " before the end of the file" else s", found '${s(i)}'"}")
      i += 1

    /** The text between a `{` at `i` and its matching `}`, raw; `i` ends after the `}`. */
    private def braced(): String =
      val start = i
      var depth = 0
      while
        if eof then fail("unbalanced braces: a '{' is never closed", start)
        s(i) match
          case '{' => depth += 1
          case '}' => depth -= 1
          case _   =>
        i += 1
        depth > 0
      do ()
      s.substring(start + 1, i - 1)

    /** A `"…"` value, raw: braces inside it are balanced, and a quote inside braces does not end it. */
    private def quoted(): String =
      val start = i
      i += 1
      var depth = 0
      while !eof && !(s(i) == '"' && depth == 0) do
        if s(i) == '{' then depth += 1 else if s(i) == '}' then depth -= 1
        i += 1
      if eof then fail("a quoted value is never closed", start)
      i += 1
      s.substring(start + 1, i - 1)

    /** A field value: pieces joined by `#`. */
    private def value(): String =
      val sb = new StringBuilder
      var more = true
      while more do
        skipWs()
        if eof then fail("expected a value before the end of the file")
        s(i) match
          case '{' => sb ++= braced()
          case '"' => sb ++= quoted()
          case c if c.isDigit =>
            val start = i
            while !eof && s(i).isDigit do i += 1
            sb ++= s.substring(start, i)
          case _ =>
            val at   = i
            val name = identifier().toLowerCase
            strings.get(name) match
              case Some(v) => sb ++= v
              case None    => fail(s"undefined abbreviation '$name' (define it with @string)", at)
        skipWs()
        if !eof && s(i) == '#' then i += 1 else more = false
      sb.toString

    def entries(): Vector[Entry] =
      val out  = Vector.newBuilder[Entry]
      val seen = mutable.Set[String]()
      while { i = s.indexOf('@', i); i >= 0 } do
        val at = i
        i += 1
        skipWs()
        val kind = identifier().toLowerCase
        skipWs()
        kind match
          case "comment" =>
            if !eof && s(i) == '{' then braced()
          case _ =>
            if eof || (s(i) != '{' && s(i) != '(') then fail(s"expected '{' after @$kind", at)
            val close = if s(i) == '{' then '}' else ')'
            i += 1
            kind match
              case "preamble" =>
                value()
                expect(close)
              case "string" =>
                skipWs()
                val name = identifier().toLowerCase
                expect('=')
                strings(name) = value()
                expect(close)
              case _ =>
                skipWs()
                val keyStart = i
                while !eof && s(i) != ',' && s(i) != close && !s(i).isWhitespace do i += 1
                val key = s.substring(keyStart, i)
                if key.isEmpty then fail(s"@$kind entry has no key", at)
                val fields = VectorMap.newBuilder[String, String]
                var done   = false
                while !done do
                  skipWs()
                  if eof then fail(s"entry '$key' is never closed", at)
                  if s(i) == close then
                    i += 1
                    done = true
                  else if s(i) == ',' then i += 1
                  else
                    val name = identifier().toLowerCase
                    expect('=')
                    fields += name -> value()
                val e = Entry(key, kind, fields.result(), line(at))
                if seen(key) then warn(s"bibliography: key '$key' is defined twice (line ${e.line}); the first is kept")
                else
                  seen += key
                  out += e
            end match
      out.result()
  end Parser

  // ---- Names -------------------------------------------------------------------------------------------------

  /** Split a raw `author`/`editor` value into names on the word `and` at brace depth 0. The value given here is
    * already decoded, so braces are gone; [[decode]] keeps a whole-name brace group as one word by turning its
    * spaces into no-break spaces first (see [[protectGroups]]).
    */
  def splitNames(decoded: String): Vector[Name] =
    val words = decoded.split(" +").toVector.filter(_.nonEmpty)
    val groups = mutable.ArrayBuffer(mutable.ArrayBuffer[String]())
    for w <- words do if w.equalsIgnoreCase("and") then groups += mutable.ArrayBuffer[String]() else groups.last += w
    groups.toVector.filter(_.nonEmpty).map(g => parseName(g.mkString(" "))).filter(_ != NoName)

  /** What a name with nothing in it but commas and spaces is read as; a list leaves it out. */
  private val NoName = Name("", "", "", "")

  /** One name, in any of BibTeX's three forms: "First von Last", "von Last, First", "von Last, Jr, First". */
  def parseName(name: String): Name =
    def unprotect(x: String) = x.replace(Protected, ' ').replace(ProtectedComma, ',').trim
    def isVon(w: String)     = w.headOption.exists(_.isLower)
    val parts = name.split(",").map(_.trim).toVector
    val result = parts.length match
      case 0 => NoName // nothing but commas
      case 1 =>
        val ws = parts(0).split(" ").toVector.filter(_.nonEmpty)
        if ws.length <= 1 then Name("", "", ws.mkString, "")
        else
          // von starts at the first lowercase word before the last, and runs to the last lowercase word before it
          val body   = ws.init
          val vonAt  = body.indexWhere(isVon)
          if vonAt < 0 then Name(body.mkString(" "), "", ws.last, "")
          else
            val vonEnd = body.lastIndexWhere(isVon) + 1
            Name(ws.take(vonAt).mkString(" "), ws.slice(vonAt, vonEnd).mkString(" "), ws.drop(vonEnd).mkString(" "), "")
      case n =>
        val ws     = parts(0).split(" ").toVector.filter(_.nonEmpty)
        val vonEnd = if ws.length > 1 then ws.init.lastIndexWhere(isVon) + 1 else 0
        val first  = parts.last
        val jr     = if n >= 3 then parts(1) else ""
        Name(first, ws.take(vonEnd).mkString(" "), ws.drop(vonEnd).mkString(" "), jr)
    Name(unprotect(result.first), unprotect(result.von), unprotect(result.last), unprotect(result.jr))

  /** Marks a space inside a brace group of a name list, so the group stays one word while names are split. */
  private val Protected = '\u0001'

  /** Marks a comma inside a brace group of a name list (`{Barnes and Noble, Inc.}`), so it does not split parts. */
  private val ProtectedComma = '\u0002'

  // ---- Decoding TeX markup -----------------------------------------------------------------------------------

  private val accented: Map[Char, (String, String)] = Map(
    '"'  -> ("aeiouyAEIOUY", "äëïöüÿÄËÏÖÜŸ"),
    '\'' -> ("aeiouycnszlrgAEIOUYCNSZLR", "áéíóúýćńśźĺŕǵÁÉÍÓÚÝĆŃŚŹĹŔ"),
    '`'  -> ("aeiouAEIOU", "àèìòùÀÈÌÒÙ"),
    '^'  -> ("aeiouAEIOU", "âêîôûÂÊÎÔÛ"),
    '~'  -> ("anoANO", "ãñõÃÑÕ"),
    '='  -> ("aeiouAEIOU", "āēīōūĀĒĪŌŪ"),
    '.'  -> ("zeZI", "żėŻİ"),
    'c'  -> ("csCS", "çşÇŞ"),
    'v'  -> ("cszrneCSZRNE", "čšžřňěČŠŽŘŇĚ"),
    'H'  -> ("ouOU", "őűŐŰ"),
    'u'  -> ("agAG", "ăğĂĞ"),
    'r'  -> ("auAU", "åůÅŮ"),
  )

  // the combining mark each accent falls back to for a letter the table does not have
  private val combining: Map[Char, Char] = Map(
    '"' -> '̈', '\'' -> '́', '`' -> '̀', '^' -> '̂', '~' -> '̃', '=' -> '̄',
    '.' -> '̇', 'c' -> '̧', 'v' -> '̌', 'H' -> '̋', 'u' -> '̆', 'r' -> '̊',
  )

  private val letters: Map[String, String] = Map(
    "ss" -> "ß", "o" -> "ø", "O" -> "Ø", "aa" -> "å", "AA" -> "Å", "ae" -> "æ", "AE" -> "Æ", "oe" -> "œ",
    "OE" -> "Œ", "l" -> "ł", "L" -> "Ł", "i" -> "ı", "j" -> "ȷ", "TeX" -> "TeX", "LaTeX" -> "LaTeX",
    "BibTeX" -> "BibTeX", "textendash" -> "–", "textemdash" -> "—", "ldots" -> "…", "dots" -> "…",
    "textasciitilde" -> "~",
  )

  /** The commands whose argument is an address, kept as written: a `~`, a `--` or a `%` in it is part of it. */
  private val addressCommands = Set("url", "nolinkurl", "path")

  private def accent(mark: Char, base: String): String =
    if base.length == 1 then
      accented.get(mark).flatMap((from, to) => Some(from.indexOf(base(0))).filter(_ >= 0).map(k => to(k).toString))
        .getOrElse(base + combining(mark))
    else if base.isEmpty && mark == '~' then "~" // `\~{}`, an accent over nothing, is the character itself
    else base

  /** Decode a raw field value to the text it stands for (see the object's comment for what is decoded). */
  def decode(raw: String): String = finish(raw)

  /** Turn the spaces and commas inside every brace group of a name list into [[Protected]] and [[ProtectedComma]]
    * markers, so `{World Wide Web Consortium}` stays one word and one part when the list is split into names.
    */
  private def protectGroups(raw: String): String =
    val sb    = new StringBuilder
    var depth = 0
    for c <- raw do
      c match
        case '{' => depth += 1; sb += c
        case '}' => depth -= 1; sb += c
        case c if c.isWhitespace && depth > 0 => sb += Protected
        case ',' if depth > 0                  => sb += ProtectedComma
        case c => sb += c
    sb.toString

  private def finish(raw: String): String =
    val sb = new StringBuilder
    var i  = 0
    val n  = raw.length

    def skipSpaceAndBraceArg(): String =
      // an accent's argument: `{x}`, ` x` or `x`
      var j = i
      while j < n && (raw(j) == ' ' || raw(j) == Protected) do j += 1
      if j < n && raw(j) == '{' then
        val close = raw.indexOf('}', j)
        if close < 0 then { i = n; raw.substring(j + 1) }
        else
          i = close + 1
          finish(raw.substring(j + 1, close))
      else if j < n && raw(j) == '\\' then
        // \"\i — an accent on a dotless i
        var k = j + 1
        while k < n && raw(k).isLetter do k += 1
        i = k
        letters.getOrElse(raw.substring(j + 1, k), "")
      else if j < n then
        i = j + 1
        raw(j).toString
      else
        i = n
        ""

    /** The index of the `}` that closes the `{` at `open`, or `n` if there is none. */
    def closing(open: Int): Int =
      var depth = 0
      var j     = open
      while
        raw(j) match
          case '{' => depth += 1
          case '}' => depth -= 1
          case _   =>
        depth > 0 && j + 1 < n
      do j += 1
      if depth == 0 then j else n

    while i < n do
      raw(i) match
        case '\\' if i + 1 < n =>
          val c = raw(i + 1)
          if accented.contains(c) && (!c.isLetter || i + 2 >= n || !raw(i + 2).isLetter) then
            i += 2
            sb ++= accent(c, skipSpaceAndBraceArg())
          else if c.isLetter then
            var k = i + 1
            while k < n && raw(k).isLetter do k += 1
            val name = raw.substring(i + 1, k)
            i = k
            val arg = raw.indexWhere(!_.isWhitespace, k)
            if addressCommands(name) && arg >= 0 && raw(arg) == '{' then
              val close = closing(arg)
              sb ++= raw.substring(arg + 1, close).trim
              i = math.min(close + 1, n)
            else letters.get(name) match
              case Some(t) =>
                sb ++= t
                // a control word swallows the spaces after it, as in TeX — except a logo, which is a word in the
                // sentence: `\TeX book` reads "TeX book"
                if !name.endsWith("TeX") then while i < n && raw(i) == ' ' do i += 1
              case None => while i < n && raw(i) == ' ' do i += 1 // an unknown command: drop it, keep its argument
          else
            sb += c // \& \% \$ \# \_ \{ \} and \\
            i += 2
        case '{' | '}' => i += 1
        case '~'       => sb += '\u00A0'; i += 1
        case '-' if raw.startsWith("---", i) => sb += '—'; i += 3
        case '-' if raw.startsWith("--", i)  => sb += '–'; i += 2
        case '`' if raw.startsWith("``", i)  => sb += '“'; i += 2
        case '\'' if raw.startsWith("''", i) => sb += '”'; i += 2
        case c if c.isWhitespace =>
          if sb.nonEmpty && sb.last != ' ' then sb += ' '
          while i < n && raw(i).isWhitespace do i += 1
        case c =>
          sb += c
          i += 1
    sb.toString.trim
end Bibtex
