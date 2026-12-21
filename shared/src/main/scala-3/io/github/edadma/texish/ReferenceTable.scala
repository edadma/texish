package io.github.edadma.texish

import scala.collection.mutable

/** A resolved cross-reference, captured where the label was declared: the text a `\ref` prints (a section or figure
  * number) and the folio of the page the label landed on, filled in when that page ships. `kind` is the display word
  * a `\autoref` prefixes — "Section", "Figure" — and `name` is the title a `\nameref` prints; both are empty for a
  * bare `\label` declared with no surrounding sectioning or caption command to supply them.
  *
  * The page is kept twice: `page` is the page NUMBER (`pageno` when the page shipped) and `folio` is the page as
  * PRINTED — the expansion of `\thepage` at shipout, "iv" in roman front matter or "6-2" in a sectioned manual. A
  * `\pageref` prints the folio, as LaTeX's `\pageref` prints the `\thepage` its label wrote to the .aux file. The
  * folio is `None` until the page ships.
  */
case class RefEntry(text: String, page: Int, kind: String = "", name: String = "", folio: Option[String] = None)

/** One line of a contents list: how deep the entry sits, the number it shows, its title, and the page it starts on —
  * both as a number (`page`, the `pageno` it shipped with) and as printed (`folio`, the `\thepage` expansion at
  * shipout, which is what the list's format macro is handed). Collected as sectioning and caption commands ship and
  * replayed by `\tableofcontents` / `\listoffigures` / `\listoftables`, each of which reads its own named list.
  */
case class TocEntry(level: Int, number: String, title: String, page: Int, folio: String)

object TocEntry:
  /** An entry whose folio is its page number in arabic — the default `\thepage`. */
  def apply(level: Int, number: String, title: String, page: Int): TocEntry =
    TocEntry(level, number, title, page, page.toString)

/** The cross-reference store shared across the passes of one document run.
  *
  * Forward references — a `\ref` to a later `\label`, or a `\tableofcontents` to sections that follow it — cannot
  * be resolved while the document is read once top to bottom: the number or page is not known yet. So a document is
  * typeset more than once over a single table. Each pass *collects* into the pending side — a label declares its
  * text the moment it is read and gets its page when the page ships — while `\ref`/`\pageref`/`\tableofcontents`
  * *read* the resolved side, which is the previous pass's finished collection. [[commit]] promotes pending to
  * resolved between passes and reports whether anything moved, so the driver keeps running passes until the
  * references stop changing (a table of contents that grows a page shifts every folio after it, so one extra pass
  * is sometimes not enough — exactly the reason LaTeX asks you to "rerun").
  */
class ReferenceTable:
  private var resolvedRefs: Map[String, RefEntry]          = Map.empty
  private var resolvedLists: Map[String, Vector[TocEntry]] = Map.empty

  // insertion-ordered so a stable run produces byte-identical output across passes
  private val pendingRefs  = mutable.LinkedHashMap[String, RefEntry]()
  private val pendingLists = mutable.LinkedHashMap[String, mutable.ArrayBuffer[TocEntry]]()

  // Labels declared up front with \newlabel — for parts of a larger work this document does not contain (a fascicle
  // refers to chapters printed in another). They are the last resort of every lookup: a label the document's own
  // text declares always wins. Kept apart from the passes: every pass reads the same declarations again.
  private val externalRefs = mutable.LinkedHashMap[String, RefEntry]()

  /** Declare a label that lives outside this document: the reference text `\ref` prints, the kind word `\autoref`
    * prefixes, the title `\nameref` prints and the folio `\pageref` prints (empty when unknown).
    */
  def declareExternal(name: String, text: String, kind: String, refName: String, folio: String): Unit =
    externalRefs(name) = RefEntry(text, 0, kind, refName, Option(folio).filter(_.nonEmpty))

  /** Whether the label is declared by this document's own text (on this pass or the last) rather than only by a
    * `\newlabel` — so it has a destination in this document an internal link can jump to.
    */
  def isLocal(name: String): Boolean = pendingRefs.contains(name) || resolvedRefs.contains(name)

  /** The resolved labels as a labels file: one `\newlabel{key}{number}{kind}{title}{page}` line per label this
    * document declares, in document order — what `texish --write-labels` writes, for a document that holds only part
    * of the work to read back. Labels it only declared with `\newlabel` are not repeated.
    */
  def labelsFile: String =
    val sb = new StringBuilder
    for (name, e) <- resolvedRefs.toSeq.sortBy((n, e) => (e.page, n)) do
      sb ++= s"\\newlabel{$name}{${e.text}}{${e.kind}}{${e.name}}{${e.folio.getOrElse("")}}\n"
    sb.toString

  // Where each label was declared this pass: the source positions of its \label and of the tokens naming it.
  private val pendingSites = mutable.HashMap[String, Vector[AnyRef]]()

  /** Whether this pass already declared the label somewhere else than `site` — two `\label`s of one name, of which
    * every reference can print only one. A site is compared by identity, position for position, so the same `\label`
    * run twice in a pass (material measured and then set) is one site. An empty site is not known, and matches none.
    */
  def declaredElsewhere(name: String, site: Vector[AnyRef]): Boolean =
    pendingSites.get(name).exists(prior => prior.isEmpty || site.isEmpty || !prior.corresponds(site)(_ eq _))

  /** The reference text this pass declared for the label, if it declared it. */
  def declaredText(name: String): Option[String] = pendingRefs.get(name).map(_.text)

  /** Record a label's reference text — and, when a sectioning or caption command supplies them, the display word
    * `\autoref` prefixes and the title `\nameref` prints — the moment the label is declared, at `site` (see
    * [[declaredElsewhere]]). Its page is unknown
    * until the page ships, so it starts at zero and is filled in by [[setPage]]; a backward `\ref` in the same pass
    * already sees the text here.
    */
  def declare(name: String, text: String, kind: String = "", refName: String = "", site: Vector[AnyRef] = Vector.empty): Unit =
    pendingSites(name) = site
    val prior = pendingRefs.get(name)
    pendingRefs(name) = RefEntry(text, prior.map(_.page).getOrElse(0), kind, refName, prior.flatMap(_.folio))

  /** Set a label's page — its number and its printed folio — once the page carrying its [[LabelBox]] is shipped. */
  def setPage(name: String, page: Int, folio: String): Unit =
    val e = pendingRefs.getOrElse(name, RefEntry("", 0))
    pendingRefs(name) = e.copy(page = page, folio = Some(folio))

  /** [[setPage]] with the default folio, the page number in arabic. */
  def setPage(name: String, page: Int): Unit = setPage(name, page, page.toString)

  /** Append a line to a named contents list as its sectioning or caption command ships — `"toc"` for the table of
    * contents, `"lof"` for the list of figures, `"lot"` for the list of tables — and answer its index in the list,
    * which names the destination its page number links to (see [[entryDest]]).
    */
  def recordList(list: String, level: Int, number: String, title: String, page: Int, folio: String): Int =
    val entries = pendingLists.getOrElseUpdate(list, mutable.ArrayBuffer[TocEntry]())
    entries += TocEntry(level, number, title, page, folio)
    entries.length - 1

  /** [[recordList]] with the default folio, the page number in arabic. */
  def recordList(list: String, level: Int, number: String, title: String, page: Int): Int =
    recordList(list, level, number, title, page, page.toString)

  /** Append a table-of-contents line: the common case of [[recordList]] into the `"toc"` list. */
  def recordToc(level: Int, number: String, title: String, page: Int): Int =
    recordList("toc", level, number, title, page)

  /** The reference text for `\ref`: the current pass's value if the label is already declared (a backward
    * reference), otherwise the value the previous pass resolved (a forward reference).
    */
  def refText(name: String): Option[String] =
    pendingRefs
      .get(name)
      .map(_.text)
      .filter(_.nonEmpty)
      .orElse(resolvedRefs.get(name).map(_.text))
      .orElse(externalRefs.get(name).map(_.text))

  /** The display word `\autoref` prefixes ("Section", "Figure"), resolved like [[refText]] across passes. Empty for
    * a label declared with no sectioning/caption context, in which case `\autoref` falls back to a bare number.
    */
  def refKind(name: String): Option[String] =
    if isLocal(name) then
      pendingRefs.get(name).map(_.kind).filter(_.nonEmpty).orElse(resolvedRefs.get(name).map(_.kind).filter(_.nonEmpty))
    else externalRefs.get(name).map(_.kind).filter(_.nonEmpty)

  /** The title `\nameref` prints, resolved like [[refText]] across passes. */
  def refName(name: String): Option[String] =
    if isLocal(name) then
      pendingRefs.get(name).map(_.name).filter(_.nonEmpty).orElse(resolvedRefs.get(name).map(_.name).filter(_.nonEmpty))
    else externalRefs.get(name).map(_.name).filter(_.nonEmpty)

  /** The page for `\pageref`: a real (non-zero) folio from either side, preferring the resolved value because a
    * label declared earlier this pass may sit on a page that has not shipped yet.
    */
  def refPage(name: String): Option[Int] =
    resolvedRefs.get(name).map(_.page).filter(_ > 0).orElse(pendingRefs.get(name).map(_.page).filter(_ > 0))

  /** The folio `\pageref` prints — the page as printed, the `\thepage` expansion when the label's page shipped —
    * resolved like [[refPage]]: the previous pass's value first, then this pass's once the page has shipped.
    */
  def refFolio(name: String): Option[String] =
    if isLocal(name) then resolvedRefs.get(name).flatMap(_.folio).orElse(pendingRefs.get(name).flatMap(_.folio))
    else externalRefs.get(name).flatMap(_.folio)

  /** A named contents list as its `\tableofcontents` / `\listoffigures` / `\listoftables` replays it: the previous
    * pass's collection, in document order. An unseen list is empty.
    */
  def list(name: String): Vector[TocEntry] = resolvedLists.getOrElse(name, Vector.empty)

  /** The destination a contents line's page number links to: the line's [[TocMarkBox]], named by its list and its
    * index in that list.
    */
  def entryDest(list: String, index: Int): String = s"$list:$index"

  /** The table of contents `\tableofcontents` replays: the previous pass's `"toc"` collection, in document order. */
  def toc: Vector[TocEntry] = list("toc")

  /** Promote this pass's collection to the resolved set the next pass will read, and report whether it differs
    * from what was resolved before — i.e. whether another pass could still change the output.
    */
  def commit(): Boolean =
    val newRefs  = pendingRefs.toMap
    val newLists = pendingLists.map((k, v) => k -> v.toVector).toMap
    val changed  = newRefs != resolvedRefs || newLists != resolvedLists

    resolvedRefs = newRefs
    resolvedLists = newLists
    pendingRefs.clear()
    pendingLists.clear()
    pendingSites.clear()
    changed

/** An invisible point that is also a destination: when it draws, it marks a named destination (see
  * [[Typesetter.anchor]]) for internal links and outline items to jump to. A vertical list draws it at the top of the
  * line before it — the heading a label follows, or the line a label was written in and migrated out of — so a jump
  * shows that line rather than starting just below it; anywhere else it marks a line's height above its baseline.
  * Its name is `null` until the page it ships on is known, for the kinds named then.
  */
trait AnchorBox extends MigratingBox:
  val isSpace: Boolean = false

  def anchorName: String | Null

  /** Mark the destination with its top at `top` (and add any outline item). */
  def drawAnchor(t: Typesetter, x: Double, top: Double): Unit =
    val n = anchorName
    if n ne null then t.anchor(n, x, top)

  override def draw(t: Typesetter, x: Double, y: Double): Unit = drawAnchor(t, x, y - AnchorBox.rise)

object AnchorBox:
  /** How far above its baseline an anchor drawn outside a vertical list is placed: about one line. */
  val rise: Double = 12

  /** The destination name of a label — what `\ref` and its kin link to. */
  def labelDest(name: String): String = s"ref:$name"

  /** An outline item's text: the number, when there is one, before the title. */
  def outlineTitle(number: String, title: String): String = if number.isEmpty then title else s"$number $title"

  /** The characters that would be read as syntax where a recorded title is set again. */
  private val specials = "$~{}\\"

  /** Text a command such as `\$` stands for, as it is written in a recorded title. A title is recorded as source,
    * since the contents lists replay it and its formulas are kept as `$…$`, so a character that is syntax there is
    * written escaped: `Costs \$5` is recorded as it was typed, and never opens math when it is printed again. */
  def escape(literal: String): String =
    literal.flatMap(c => if specials.contains(c) then s"\\$c" else c.toString)

  /** One stretch of a recorded title: a formula, as its `$…$` source, or text, its escapes read. */
  enum TitlePiece:
    case Formula(source: String)
    case Words(text: String)

  /** A recorded title read back as its text and its formulas. A `$` that nothing closes is the character. */
  def titlePieces(title: String): Vector[TitlePiece] =
    val out   = Vector.newBuilder[TitlePiece]
    val words = new StringBuilder
    var i     = 0

    def closing(delim: String, from: Int): Int =
      var j = from
      while j < title.length && !title.startsWith(delim, j) do j += (if title(j) == '\\' then 2 else 1)
      if j < title.length then j + delim.length else -1

    while i < title.length do
      val c = title(i)
      if c == '\\' && i + 1 < title.length && specials.contains(title(i + 1)) then
        words += title(i + 1)
        i += 2
      else
        val end =
          if c != '$' then -1
          else
            val display = if title.startsWith("$$", i) then closing("$$", i + 2) else -1
            if display >= 0 then display else closing("$", i + 1)
        if end >= 0 then
          if words.nonEmpty then out += TitlePiece.Words(words.toString)
          words.clear()
          out += TitlePiece.Formula(title.substring(i, end))
          i = end
        else
          words += c
          i += 1
    if words.nonEmpty then out += TitlePiece.Words(words.toString)
    out.result()

  /** A recorded title as a value — what `\set x {\the\firstmark}` stores: its characters, its formulas as source. */
  def titleValue(title: String): String =
    titlePieces(title).map {
      case TitlePiece.Formula(source) => source
      case TitlePiece.Words(text)     => text
    }.mkString

  /** A title as plain text, for a PDF outline item, which cannot set math: each formula is reduced to the characters
    * written in it — commands, braces and script markers dropped — so `Roots of $\sqrt{2}$` reads "Roots of 2", as
    * the outline read before formulas were kept. A tie is a plain space, there being no line for it to hold. */
  def plainTitle(title: String): String =
    titlePieces(title).map {
      case TitlePiece.Formula(source) => source.replaceAll("""\\[a-zA-Z]+|[${}^_\\]""", "").trim
      case TitlePiece.Words(text)     => text
    }.mkString.replace('\u00A0', ' ')

/** An invisible point in the vertical list that binds a label name to the page it lands on. Like a [[MarkBox]] it
  * migrates out of a paragraph to the enclosing vertical list and draws nothing; when its page ships, the page
  * builder records the label's folio in the [[ReferenceTable]]. In PDF output it is the destination a `\ref` to the
  * label links to.
  */
class LabelBox(val name: String) extends AnchorBox:
  def anchorName: String | Null = AnchorBox.labelDest(name)

  override def toString: String = s"LabelBox($name)"

/** An invisible point that records a contents line for the page it lands on, in the list named by `list` ("toc",
  * "lof", "lot"). Emitted by a sectioning or caption command so the entry's page is the page its heading or float
  * actually starts.
  *
  * It is also the destination the contents line's page number links to, named `list:index` when its page ships and
  * the line's place in the list is known; and a "toc" line no deeper than `outlined` allows becomes an outline item.
  */
class TocMarkBox(val list: String, val level: Int, val number: String, val title: String, val outlined: Boolean = false)
    extends AnchorBox:
  var anchorName: String | Null = null
  var seq: Int                  = 0

  override def drawAnchor(t: Typesetter, x: Double, top: Double): Unit =
    super.drawAnchor(t, x, top)
    val n = anchorName
    if outlined && (n ne null) then
      t.outlineEntry(seq, level, AnchorBox.outlineTitle(number, AnchorBox.plainTitle(title)), n)

  override def toString: String = s"TocMarkBox($list, $level, $number, $title)"

/** An outline item with no contents line — `\pdfbookmark`, which an unnumbered chapter issues so the PDF viewer's
  * sidebar lists it although the contents does not. Named and ordered when its page ships, like a [[TocMarkBox]].
  */
class BookmarkBox(val level: Int, val title: String) extends AnchorBox:
  var anchorName: String | Null = null
  var seq: Int                  = 0

  override def drawAnchor(t: Typesetter, x: Double, top: Double): Unit =
    super.drawAnchor(t, x, top)
    val n = anchorName
    if n ne null then t.outlineEntry(seq, level, AnchorBox.plainTitle(title), n)

  override def toString: String = s"BookmarkBox($level, $title)"

/** A named destination the document places itself, `\hypertarget`, for a `\hyperlink` to jump to. */
class TargetBox(val name: String) extends AnchorBox:
  def anchorName: String | Null = name

  override def toString: String = s"TargetBox($name)"
