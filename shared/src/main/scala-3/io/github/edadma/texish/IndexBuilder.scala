package io.github.edadma.texish

import scala.collection.mutable

/** The gathering behind `\indexlist`: entries of a contents list, written in makeindex's syntax, turned into the
  * lines of an index.
  *
  * An entry's text reads `key@display!subkey@subdisplay|encap`, as makeindex reads it:
  *
  *   - `!` separates the levels of an entry — a main entry, its subentry, a sub-subentry, as deep as written;
  *   - `@` separates a level's sort key from what is printed for it. With no `@` the printed text is the key, and
  *     the key sorts by its plain text: its markup (a command name, a brace) is ignored, so `\ttfamily ADD` files
  *     under A, as `ADD` does, and prints in mono. A term is found by its key alone, so every spelling of a key
  *     is one entry, printed as its earliest spelling that differs from the bare key;
  *   - `|` introduces the page's encapsulator: `|name` sets the folio through the command `\name` (`|bold` for a
  *     principal page); `|(` opens an explicit page range and `|)` closes it, `|(name` setting the whole range
  *     through `\name`; and `|name{text}` — an encapsulator with an argument — is a cross-reference, set as
  *     `\name{text}` in place of a page, `|see{…}` and `|seealso{…}` being the usual two;
  *   - `"` quotes the character after it, so `"!`, `"@`, `"|` and `""` are literal; a special character inside
  *     braces is literal too.
  *
  * A term's pages are listed in the order they were printed, each folio once. A folio written both plainly and
  * through an encapsulator keeps the encapsulator. Consecutive folios with the same encapsulator merge into a
  * range — consecutive meaning the same prefix and a number one higher (`4-1`, `4-2`, `4-3` become `4-1–4-3`;
  * `ii`, `iii` become `ii–iii`), so a run never merges across a change of prefix such as a section boundary.
  * Pages printed inside an explicit range are absorbed by it.
  */
object IndexBuilder:

  /** Where a page reference stands: a plain or encapsulated page, the opening or closing of an explicit range, or
    * a cross-reference that names no page at all.
    */
  enum Encap:
    case Page(cmd: String)
    case Open(cmd: String)
    case Close
    case CrossRef(cmd: String, target: String)

  /** One level of an entry: the plain text it sorts by and the source text it prints as. */
  case class Level(key: String, display: String)

  case class Parsed(levels: Vector[Level], encap: Encap)

  /** One term or subterm of the finished index, as handed to the format macro. */
  case class Line(level: Int, number: String, display: String, pages: String, group: Option[String])

  /** A range dash between two folios. */
  val RangeDash = "–"

  /** The positions in `s` of characters that are syntax rather than text: not quoted by a preceding `"`, and not
    * inside braces. A `"` itself is quoting syntax unless it is written `\"`, which makeindex leaves alone.
    */
  private def active(s: String): (Array[Boolean], Array[Boolean]) =
    val special = new Array[Boolean](s.length) // a top-level, unquoted character
    val quote   = new Array[Boolean](s.length) // a `"` that quotes the next character, and is dropped
    var depth   = 0
    var i       = 0

    while i < s.length do
      val c = s(i)
      if c == '"' && !(i > 0 && s(i - 1) == '\\') then
        quote(i) = true
        i += 2
      else if c == '\\' && i + 1 < s.length && "{}\\".contains(s(i + 1)) then i += 2 // an escaped brace groups nothing
      else
        if c == '{' then depth += 1
        else if c == '}' then depth = math.max(0, depth - 1)
        else if depth == 0 then special(i) = true
        i += 1

    (special, quote)

  /** Parse an entry's text. */
  def parse(raw: String): Parsed =
    val (special, quote) = active(raw)

    def unquote(from: Int, until: Int): String =
      val sb = new StringBuilder
      for i <- from until until if !quote(i) do sb += raw(i)
      sb.toString.trim

    def find(c: Char, from: Int, until: Int): Int =
      (from until until).find(i => special(i) && raw(i) == c).getOrElse(-1)

    val bar  = find('|', 0, raw.length)
    val main = if bar < 0 then raw.length else bar

    // the levels, each split at its first `@`
    val bounds = Vector.newBuilder[(Int, Int)]
    var start  = 0
    var bang   = find('!', 0, main)
    while bang >= 0 do
      bounds += ((start, bang))
      start = bang + 1
      bang = find('!', start, main)
    bounds += ((start, main))

    val levels = bounds.result().map { (from, until) =>
      val at = find('@', from, until)
      if at < 0 then
        val text = unquote(from, until)
        Level(plain(text), text)
      else Level(plain(unquote(from, at)), unquote(at + 1, until))
    }

    val encap =
      if bar < 0 then Encap.Page("")
      else
        val e = raw.substring(bar + 1).trim
        if e.startsWith("(") then Encap.Open(e.drop(1).trim)
        else if e.startsWith(")") then Encap.Close
        else
          val brace = e.indexOf('{')
          if brace >= 0 && e.endsWith("}") then Encap.CrossRef(e.take(brace).trim, e.substring(brace + 1, e.length - 1))
          else Encap.Page(e)

    Parsed(levels, encap)

  /** The plain text of a piece of source: command names and braces dropped (a control symbol such as `\%` keeps its
    * character), runs of space closed up to one. A key that is nothing but markup keeps its source text, so it still
    * sorts somewhere stable.
    */
  def plain(source: String): String =
    val sb = new StringBuilder
    var i  = 0
    while i < source.length do
      val c = source(i)
      if c == '\\' && i + 1 < source.length then
        if source(i + 1).isLetter then
          i += 1
          while i < source.length && source(i).isLetter do i += 1
          if i < source.length && source(i) == ' ' then i += 1
        else
          sb += source(i + 1)
          i += 2
      else
        if c != '{' && c != '}' then sb += c
        i += 1

    val text = sb.toString.trim.replaceAll("\\s+", " ")
    if text.isEmpty then source.trim else text

  private def category(key: String): Int =
    if key.isEmpty then 0
    else if key.head.isLetter then 2
    else if key.head.isDigit then 1
    else 0

  /** The letter group a main entry files under: its initial for a word, and makeindex's two headings otherwise. */
  def group(key: String): String =
    category(key) match
      case 2 => key.head.toUpper.toString
      case 1 => "Numbers"
      case _ => "Symbols"

  private val leadingNumber = "^(\\d+)".r

  /** Symbols, then numbers (in numeric order), then words — folded to lower case, so a capital does not sort ahead
    * of every lower-case word, with the exact text and then the printed form breaking ties.
    */
  val ordering: Ordering[Level] = (a: Level, b: Level) =>
    def rank(l: Level) =
      val cat = category(l.key)
      val num = if cat == 1 then leadingNumber.findFirstIn(l.key).map(BigInt(_)).getOrElse(BigInt(0)) else BigInt(0)
      (cat, num)

    val (ca, na) = rank(a)
    val (cb, nb) = rank(b)
    if ca != cb then ca compare cb
    else if na != nb then na compare nb
    else
      val folded = a.key.toLowerCase compare b.key.toLowerCase
      if folded != 0 then folded
      else
        val exact = a.key compare b.key
        if exact != 0 then exact else a.display compare b.display

  private val numbered = "^(.*?)(\\d+)$".r
  private val romanLower = "^[ivxlcdm]+$".r
  private val romanUpper = "^[IVXLCDM]+$".r

  private def romanValue(s: String): Int =
    val digit = Map('i' -> 1, 'v' -> 5, 'x' -> 10, 'l' -> 50, 'c' -> 100, 'd' -> 500, 'm' -> 1000)
    val vs    = s.toLowerCase.map(digit)
    vs.indices.map(i => if i + 1 < vs.length && vs(i) < vs(i + 1) then -vs(i) else vs(i)).sum

  /** Whether folio `b` is the page after folio `a` as printed: the same prefix and a number one higher, or the next
    * roman numeral in the same case.
    */
  def follows(a: String, b: String): Boolean =
    (a, b) match
      case (numbered(pa, na), numbered(pb, nb)) => pa == pb && BigInt(nb) == BigInt(na) + 1
      case (romanLower(), romanLower()) | (romanUpper(), romanUpper()) => romanValue(b) == romanValue(a) + 1
      case _ => false

  /** A reference to one page of a term, in the order it was printed. */
  case class Ref(encap: Encap, folio: String, number: String, order: Int)

  private case class Item(order: Int, from: String, to: String, cmd: String, toOrder: Int):
    def render(link: Option[Int => String]): String =
      def folio(f: String, o: Int) = link.fold(f)(dest => s"\\hyperlink{${dest(o)}}{$f}")
      val text = if from == to then folio(from, order) else folio(from, order) + RangeDash + folio(to, toOrder)
      if cmd.isEmpty then text else s"\\$cmd{$text}"

  /** The page list of one term: its pages and ranges, comma-separated, followed by its cross-references. With
    * `link`, each folio is set as a `\hyperlink` to the destination `link` names for the reference's `order` — the
    * index mark on that page — and a range links each end to its own page.
    */
  def pages(refs: Seq[Ref], link: Option[Int => String] = None): String =
    val singles  = mutable.ArrayBuffer[(Int, String, String)]() // (order, folio, cmd)
    val explicit = mutable.ArrayBuffer[(Int, Int, String, String, String)]() // (open order, close order, from, to, cmd)
    val xrefs    = mutable.LinkedHashSet[(String, String)]()
    var open     = Option.empty[(Int, String, String)]

    for r <- refs.sortBy(_.order) do
      r.encap match
        case Encap.CrossRef(cmd, target) => xrefs += ((cmd, target))
        case Encap.Open(cmd)             => if open.isEmpty then open = Some((r.order, r.folio, cmd))
        case Encap.Close =>
          open match
            case Some((o, from, cmd)) =>
              explicit += ((o, r.order, from, r.folio, cmd))
              open = None
            case None => singles += ((r.order, r.folio, ""))
        case Encap.Page(cmd) => singles += ((r.order, r.folio, cmd))

    // a range opened and never closed is a reference to the page it was opened on
    open.foreach((o, folio, cmd) => singles += ((o, folio, cmd)))

    // a page inside an explicit range is already covered by it, unless it is set differently
    val loose = singles.filterNot((o, _, cmd) => explicit.exists((s, e, _, _, rc) => o >= s && o <= e && (cmd.isEmpty || cmd == rc)))

    // each folio once: the first time it was printed, and through an encapsulator if any reference to it had one
    val byFolio = loose.groupBy(_._2).toVector.map { (folio, rs) =>
      (rs.map(_._1).min, folio, rs.map(_._3).find(_.nonEmpty).getOrElse(""))
    }.sortBy(_._1)

    val items = mutable.ArrayBuffer[Item]()
    for (order, folio, cmd) <- byFolio do
      items.lastOption match
        case Some(last) if last.cmd == cmd && follows(last.to, folio) =>
          items(items.length - 1) = last.copy(to = folio, toOrder = order)
        case _ => items += Item(order, folio, folio, cmd, order)

    // the explicit ranges join the list where they were opened
    val all = (items ++ explicit.map((s, e, from, to, cmd) => Item(s, from, to, cmd, e))).sortBy(_.order)

    (all.map(_.render(link)) ++ xrefs.map((cmd, target) => s"\\$cmd{$target}")).mkString(", ")

  /** A term of the index, found by its sort key alone: every spelling of the key files here, whatever markup each
    * wrote around it. `spellings` are the printed forms in the order they were met.
    */
  private class Node(val key: String):
    val refs      = mutable.ArrayBuffer[Ref]()
    val spellings = mutable.ArrayBuffer[(Int, String)]()
    val children  = mutable.LinkedHashMap[String, Node]()

    /** What the term prints as: the earliest spelling that differs from the bare key — one with markup or an explicit
      * `key@display` — and the bare key when every spelling is plain. So `\index{\ttfamily ADD}` prints in mono
      * whether or not a plain `\index{ADD}` came first, and two differently marked spellings print as the first.
      */
    def level: Level =
      val ordered = spellings.sortBy(_._1).map(_._2)
      Level(key, ordered.find(_ != key).getOrElse(key))

  /** Gather entries — each its raw text and a reference to the page it was printed on — into index lines: every
    * term in order, each followed by its subterms, with a term that only has subterms listed with no pages.
    * With `link`, every folio links to its index mark (see [[pages]]).
    */
  def lines(entries: Seq[(String, Ref)], link: Option[Int => String] = None): Vector[Line] =
    val root = new Node("")

    for (raw, ref) <- entries do
      val p    = parse(raw)
      var node = root
      for l <- p.levels do
        node = node.children.getOrElseUpdate(l.key, new Node(l.key))
        node.spellings += ((ref.order, l.display))
      node.refs += ref.copy(encap = p.encap)

    val out = Vector.newBuilder[Line]

    def walk(node: Node, depth: Int): Unit =
      for child <- node.children.values.toVector.map(c => (c, c.level)).sortBy(_._2)(using ordering).map(_._1) do
        val number = child.refs.sortBy(_.order).headOption.map(_.number).getOrElse("")
        val grp    = if depth == 1 then Some(group(child.key)) else None
        out += Line(depth, number, child.level.display, pages(child.refs.toSeq, link), grp)
        walk(child, depth + 1)

    walk(root, 1)
    out.result()
