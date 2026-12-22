package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import scala.collection.mutable
import io.github.edadma.texish.{AnchorBox, Box, Builder, CharBox, CodeFile, CodeHighlight, CodeRun, CodeStyle, Color, Font, Glue, HBox, HSpaceBox, HorizontalMode, LinkBox, ListingStrip, MathMode, MathStyle, Mode, ParagraphMode, Penalty, PictureMode, TexishException, Typesetter, VerticalMode}

/** Handler that connects the parser language layer to a Typesetter.
  *
  * Variables live in the typesetter's scope, which stores Value directly — the parser and the layout engine read and
  * write the same map with no translation. Text, spaces and newlines are routed into the current typesetting mode.
  */
class TypesetterHandler(val typesetter: Typesetter) extends Handler:
  private var newlineCount: Int   = 0
  private var suppressed: Boolean = false

  // The paragraph a pending single newline belongs to. A lone newline is a deferred interword space, added
  // when the next text arrives — but only if it is the *same* paragraph. If that paragraph has since closed
  // (a vertical command, or a group/environment ending), the deferred space is stale and must be dropped, or
  // it opens the next paragraph one space too far in. Identity, not "still horizontal", is the test: the new
  // paragraph after the close is horizontal too, so a class check would wrongly keep the stale space.
  private var pendingNewlineMode: Mode | Null = null

  override def sourceAt(file: String | Null, line: Int): Unit = typesetter.sourceAt(file, line)

  override def warnHere(msg: String, pos: CharReader): Unit = typesetter.warnAt(msg, typesetter.sourceLocation)

  def text(s: String): Unit =
    // A NO-BREAK SPACE typed in the source is a tie, exactly like ~, so the text is set in runs around it.
    val tieAt = if capturing || suppressed then -1 else s.indexOf(Handler.Tie)
    if tieAt >= 0 then
      if tieAt > 0 then text(s.substring(0, tieAt))
      tie()
      if tieAt + 1 < s.length then text(s.substring(tieAt + 1))
    else if capturing then captureSink.nn.append(s)
    else if !suppressed then
      typesetter.mode match
        case m: MathMode =>
          // in math, each character is a symbol classified into its own atom — not a string to shape. Walk by
          // code point so an astral symbol (the math alphanumerics live beyond the BMP) is one atom, not two
          // meaningless surrogate halves.
          var i = 0
          while i < s.length do
            val cp = s.codePointAt(i)
            m.addChar(cp)
            i += Character.charCount(cp)
        case _: PictureMode =>
          // a picture body is drawing commands, not prose; stray text between them is insignificant
          ()
        case _ =>
          // A single pending newline is an interword space, but only while we are still in the paragraph it
          // was seen in (see pendingNewlineMode). A vertical command or a closing group/environment that ended
          // that paragraph makes the space stale; the new paragraph is horizontal too, so identity is the test.
          pendingSpace()
          typesetter.start add s
          newlineCount = 0
          pendingNewlineMode = null

  /** A value's text set word by word: each run of spaces (or line breaks) between its words is one interword space,
    * at which the line may break, exactly as if the words had been typed. Without this a value was one word with
    * spaces inside it — never broken there, and hyphenated across its space ("standard-" / " input") when the line
    * breaker needed a break inside it. Captured, suppressed and math text are passed through whole, as typed text
    * is. */
  override def valueText(s: String): Unit =
    if capturing || suppressed || typesetter.mode.isInstanceOf[MathMode] || !s.exists(c => c == ' ' || c == '\n') then
      text(s)
    else
      val words = s.split("[ \n]+", -1)
      for (w, i) <- words.zipWithIndex do
        if i > 0 then space()
        if w.nonEmpty then text(w)

  def space(): Unit =
    if capturing then captureSink.nn.append(" ")
    else if !suppressed then
      // spaces are ignored in math (atom spacing is computed, not typed) and in a picture body (drawing commands,
      // not prose); otherwise add a space unless in vertical mode (halign cells are not HorizontalMode but accept
      // spaces)
      if typesetter.mode.isInstanceOf[MathMode] || typesetter.mode.isInstanceOf[PictureMode] then ()
      else if !typesetter.mode.isInstanceOf[VerticalMode] && newlineCount == 0 then interwordSpace()

  /** A tie, as TeX's `~` (`\penalty10000\ `): the current font's interword glue — stretching and shrinking with
    * the line, and never widened to a sentence space — at which the line may not break. Unlike a typed space it is
    * kept at the start of a paragraph, and in vertical mode it begins one, as a character would. In math it is a
    * rigid space of the same width; in a picture body it sets nothing.
    */
  override def tie(): Unit =
    if capturing then captureSink.nn.append(Handler.Tie)
    else if !suppressed then
      typesetter.mode match
        case _: PictureMode => ()
        case _: MathMode    => typesetter add HSpaceBox(typesetter.getGlue("spaceskip").naturalSize)
        case _ =>
          if newlineCount == 1 && (typesetter.mode eq pendingNewlineMode) then interwordSpace()
          typesetter.start.noBreakSpace
          newlineCount = 0
          pendingNewlineMode = null

  /** Set one interword space into the current mode — for a Space token, and for a single line break when the
    * space it stands for is finally set. A space at the very start of a paragraph — nothing on the line yet but
    * the optional indent box — is a leading space and is discarded, so a paragraph opened by a command that emits
    * nothing (\noindent, \indent, a group, a macro argument, …) and then a space or a line break starts flush
    * rather than one interword space in. */
  /** Set the space a pending line break stands for, if it is still due: one line break is pending and it was seen
    * in the current list. A line break straight after a box's opening brace, with nothing set in the box yet, is
    * layout and sets nothing — `\centerline{{` at the end of a line does not push its content a space over. */
  private def pendingSpace(): Unit =
    if newlineCount == 1 && (typesetter.mode eq pendingNewlineMode) then
      typesetter.mode match
        case b: Builder if b.isEmpty => ()
        case _                       => interwordSpace()

  private def interwordSpace(explicit: Boolean = false): Unit =
    typesetter.mode match
      case pm: ParagraphMode if !pm.hasContent => ()
      case b: Builder if !explicit && lastSpaceStillLast(b) => ()
      case b: Builder =>
        if spacesTied then typesetter.noBreakSpace else typesetter add " "
        if b.nonEmpty then
          lastSpaceMode = b
          lastSpaceBox = b.last
          lastSpaceLength = b.length
      case _ => typesetter add " "

  /** Whether a typed space is set as a tie — the same glue, but no line break at it. On while a short span that
    * must not break inside is set: a `\mono` span up to `monobreaklimit` characters, a shape span up to
    * `shapebreaklimit` (see [[withShortSpanTied]]). */
  private var spacesTied = false

  /** Run `body` — the setting of a span whose source tokens are `tokens` — with its spaces tied when the span is
    * at most the limit in the variable `limitVar` (characters, counting each space as one; 0 turns it off), so a
    * short span such as `\mono{x != 0}` is never broken across lines. A longer span breaks at its spaces as usual. */
  def withShortSpanTied[A](tokens: Seq[Token], limitVar: String, default: Double)(body: => A): A =
    val limit = typesetter.get(limitVar).flatMap(Value.number).getOrElse(default)
    val length = tokens.iterator.map {
      case Token.Text(s, _)                      => s.codePointCount(0, s.length)
      case Token.Space(_, _) | Token.Newline(_)  => 1
      case Token.Active(_, _)                    => 1
      case Token.ControlSeq(_, _)                => 1
      case _                                     => 0
    }.sum
    if spacesTied || limit <= 0 || length > limit then body
    else
      spacesTied = true
      try body
      finally spacesTied = false

  // The interword space most recently set, identified by the list it went into, the glue box itself and the list's
  // length just after it. While that glue is still the last thing on that list, nothing has been set since it — only
  // commands that set nothing (a declaration such as \itshape or \small, an assignment, a brace) — so a second typed
  // space there would only double the first, and is not set. This is what makes `aa {\itshape bb}` and
  // `aa \bfseries bb` space like `aa bb`. A control item set since then (a \label, \mark, \penalty) draws nothing and
  // leaves the glue effectively last, so `aa \label{x} bb` sets one space too — what LaTeX's \@bsphack/\@esphack
  // around \label achieve.
  private var lastSpaceMode: Builder | Null = null
  private var lastSpaceBox: Box | Null      = null
  private var lastSpaceLength: Int          = -1

  private def lastSpaceStillLast(b: Builder): Boolean =
    (b eq lastSpaceMode) && lastSpaceLength >= 1 && b.length >= lastSpaceLength &&
      (b.boxAt(lastSpaceLength - 1) eq lastSpaceBox) && b.onlyControlFrom(lastSpaceLength)

  /** `\space`: always set, even straight after another space — it is how a deliberate extra space is written —
    * and, like any space, it makes a typed space right after it redundant, so `\TeX\space is` sets one space. */
  override def explicitSpace(): Unit =
    if capturing then captureSink.nn.append(" ")
    else if !suppressed then
      if typesetter.mode.isInstanceOf[MathMode] || typesetter.mode.isInstanceOf[PictureMode] then ()
      else if !typesetter.mode.isInstanceOf[VerticalMode] then
        pendingSpace()
        newlineCount = 0
        pendingNewlineMode = null
        interwordSpace(explicit = true)

  /** `\ `, as in TeX (TeXbook ch. 12 and ch. 25): the current font's interword glue as though the space factor were
    * 1000 — `Mr.\ Smith` takes an ordinary space where a typed one would widen to a sentence space. It is a
    * horizontal command, so it is kept at the start of a paragraph and in vertical mode begins one, like `~`; it is
    * set even straight after another space, and a typed space right after it is redundant, as after `\space`. In
    * math it is a rigid space of the same width; in a picture body it sets nothing. */
  override def controlSpace(): Unit =
    if capturing then captureSink.nn.append(" ")
    else if !suppressed then
      typesetter.mode match
        case _: PictureMode => ()
        case _: MathMode    => typesetter add HSpaceBox(typesetter.getGlue("spaceskip").naturalSize)
        case _ =>
          pendingSpace()
          newlineCount = 0
          pendingNewlineMode = null
          typesetter.start add typesetter.getGlue("spaceskip")
          typesetter.mode match
            case b: Builder if b.nonEmpty =>
              lastSpaceMode = b
              lastSpaceBox = b.last
              lastSpaceLength = b.length
            case _ =>

  // Whether a token other than whitespace has been read since the last line break. A second line break is a blank
  // line — a paragraph break — only when the line it ends held nothing; a line holding only a command that sets
  // nothing (`\set foo {3}`, `\def`, `\stepcounter`, `\noindent`) is an ordinary line, as in TeX.
  private var lineHasContent: Boolean = false

  override def lineContent(): Unit = lineHasContent = true

  def newline(): Unit =
    if capturing then captureSink.nn.append("\n")
    else if !suppressed then
      typesetter.mode match
        case _: VerticalMode if afterBlock > 0 =>
          // After a block that is part of the paragraph around it (a list, a listing — see `endParEnv`): the first
          // break ends the block's own source line. A blank line after it makes the text that follows a new
          // paragraph, indented. A line that set nothing and left the vertical list alone (a \label, a \vskip)
          // keeps the watch; a paragraph opened since the block ends it — text (the HorizontalMode case below), or
          // one opened and closed within the line, as a heading's \noindent\par is, whose flush start must stand.
          if typesetter.paragraphsStarted != afterBlockParagraphs then afterBlock = 0
          else if afterBlock == 1 then afterBlock = 2
          else if !lineHasContent then
            typesetter.indentParagraph = true
            afterBlock = 0
        case _: HorizontalMode if newlineCount == 0 || !(typesetter.mode eq pendingNewlineMode) =>
          // the first line break in this paragraph: one pending from a paragraph that has since closed (a box
          // body's last line, say) is stale and says nothing about whether this line is blank
          afterBlock = 0
          newlineCount = 1
          pendingNewlineMode = typesetter.mode
        case _: HorizontalMode if newlineCount == 1 && lineHasContent =>
          // The line just ended held only commands that set nothing: it is not blank, so this break is one more
          // interword space, not a paragraph break. One space is pending already and stands for both, so only its
          // paragraph is brought up to date — it now belongs to the paragraph this break was seen in.
          pendingNewlineMode = typesetter.mode
        case _: HorizontalMode if newlineCount == 1 =>
          newlineCount += 1
          typesetter.paragraph()
        case _ =>
        // ignore newlines in vertical mode or after paragraph
      lineHasContent = false

  def get(name: String): Value = typesetter.get(name).getOrElse(Value.Undefined)

  def set(name: String, value: Value): Unit = typesetter.set(name, value)

  def setGlobal(name: String, value: Value): Unit = typesetter.setGlobal(name, value)

  /** Open a group `{`. Besides the variable scope every group opens, a group inside math begins a sub-formula:
    * a `{…}` in math is a self-contained math list set as a single ordinary atom, exactly as in TeX — so font
    * or class changes inside it stay inside, and an infix `\over`/`\atop` is scoped to the braces. The nested
    * mode inherits the enclosing style and the root base font, so its size cascades correctly. */
  def enterScope(): Unit =
    typesetter.enter()
    typesetter.mode match
      case parent: MathMode =>
        typesetter.push(new MathMode(typesetter, parent.baseMathFont, parent.style, grouped = true))
      case _ =>

  /** Close a group `}`. A grouped math sub-formula is laid out and dropped into its parent list as one ordinary
    * atom before the variable scope is closed; any other mode just closes its scope. */
  def exitScope(): Unit =
    typesetter.mode match
      case m: MathMode if m.grouped =>
        val box = m.exit // pop the sub-formula's mode and lay its list out

        typesetter.exit()
        if box ne null then typesetter add box // enters the parent math list as an Ord atom
      case _ => typesetter.exit()

  override def endParagraph(): Unit = typesetter.paragraph()

  /** The built-in raw-capture environments: `verbatim` (set literally) and `code` (set as a syntax-highlighted
    * listing, language from `\set codelang`). Both capture their body straight from the input. */
  override def rawEnvironment(name: String): Boolean = name == "verbatim" || name == "code"

  /** Set the body of a raw-capture environment. `verbatim` is set line for line in the typewriter face; `code`
    * is set as a highlighted listing using the language named by the `codelang` variable. */
  override def rawEnvironmentBody(name: String, body: String, from: String): Unit =
    if !suppressed then
      name match
        case "code" => placeCode(varString("codelang"), body, null, from)
        case _ =>
          // verbatim: the typewriter role of the current family (or `verbatimfont`), one uncoloured run per line
          placeLines(verbatimFace, verbatimLines(body).map(line => Seq(plainRun(line))), "verbatim")

  /** The face a listing family is set in: the typeface named by the variable `fontVar` when it is set — `codefont`
    * for `\code`, `\codefile` and the `code` environment; `verbatimfont` for `verbatim` and `\verbatimfile` — or
    * `default` when it is not. So a book can set its program output in the same face as its code
    * (`\set verbatimfont {jetbrains}`). A name that is not a loaded typeface is an error. */
  private def listingFace(fontVar: String, default: => Font): () => Unit =
    () =>
      varString(fontVar).trim match
        case ""                                   => default
        case name if typesetter.hasTypeface(name) => typesetter.typeface(name)
        case name                                 => error(s"$fontVar: typeface '$name' is not loaded", null)
      ()

  private def codeFace: () => Unit     = listingFace("codefont", typesetter.typeface("jetbrains"))
  private def verbatimFace: () => Unit = listingFace("verbatimfont", typesetter.mono())

  /** Typeset a code listing: each source line on its own output line, set in the JetBrains Mono code face with
    * leading and interior spaces preserved and no line breaking. With a `lang` the body is syntax-highlighted
    * using that language's grammar — a `lang.tmLanguage.json` found from `from` (the directory of the file
    * asking), else the bundled one — and the current code theme (`codetheme`, defaulting to a light theme that
    * reads on a white page); with an empty `lang` it is set plain. An unknown language is an error. */
  def placeCode(lang: String, body: String, pos: CharReader, from: String = "."): Unit =
    if !suppressed then placeLines(codeFace, styledCode(lang, verbatimLines(body), pos, from))

  /** Typeset the lines `\codefile` took from a file, as [[placeCode]] sets a body. With `inContext` they are coloured
    * as they stand in the file, so an excerpt that starts inside a block comment, a multi-line string or a
    * declaration's body is coloured as it is there; without it, as if they were the whole of the source. */
  def placeCodeFile(
      lang: String,
      taken: CodeFile.Excerpt,
      inContext: Boolean,
      pos: CharReader,
      from: String = ".",
  ): Unit =
    if !suppressed then
      placeLines(
        codeFace,
        if inContext then taken.runs(styledCode(lang, taken.context, pos, from))
        else styledCode(lang, taken.lines, pos, from),
      )

  /** Source lines as styled runs, line for line: coloured by the grammar of `lang` under the current code theme, or
    * plain where `lang` is empty. */
  private def styledCode(lang: String, lines: Seq[String], pos: CharReader, from: String): Seq[Seq[CodeRun]] =
    if lang.isEmpty then lines.map(line => Seq(plainRun(line)))
    else
      CodeHighlight.forLanguage(lang, from) match
        case Right(hl) =>
          val themeName = varString("codetheme")
          val theme     = CodeHighlight.themes.getOrElse(
            if themeName.isEmpty then CodeHighlight.defaultTheme else themeName,
            CodeHighlight.themes(CodeHighlight.defaultTheme),
          )
          CodeHighlight.styledLines(hl, theme, lines.mkString("\n"))
        case Left(msg) => error(msg, pos)

  /** Set lines exactly as the `verbatim` environment sets its body: the typewriter role of the current family, one
    * uncoloured run per line, in the `verbatim…` listing style (not `code…` — a program's output is styled apart from
    * its code). Used by `\verbatimfile`. */
  def placeVerbatim(lines: Seq[String]): Unit =
    if !suppressed then
      placeLines(verbatimFace, lines.map(line => Seq(plainRun(CodeFile.expandTabs(line)))), "verbatim")

  /** A run of unhighlighted text: the running ink, the regular cut. */
  private def plainRun(text: String): CodeRun = CodeRun(text, CodeStyle(typesetter.currentColor))

  /** A listing's look, read from document variables when it is set, under a prefix naming the family: `code…`
    * for `\code` and the `code` environment, `verbatim…` for the `verbatim` environment (so program output can be
    * styled apart from the code that prints it). The families are independent — nothing falls back from one to
    * the other. Every setting is unset by default, and with all of them unset a listing is set as it always was: at
    * the running size, nothing around it. A per-listing look is a group: `{\set codebackground … \code{…}}`.
    *
    * `size` the listing face's size in points (default: the running size); `leading` its baseline-to-baseline
    * distance (default 1.2 × the listing size); `above`/`below` extra space before and after; `background`,
    * `frame`, `bar` decoration colours (`none` or unset: off); `framewidth` (0.4pt), `barwidth` (2pt), `padding`
    * (4pt when decorated) their geometry; `minlines` the fewest non-blank lines a page break may leave of a listing at
    * either end (default 1: no control) — a blank line does not count, so `import x`, a blank line and the rest never
    * breaks after the blank line with only the import above it; `keeplines` the longest listing, in lines, that is
    * never broken at all (default 0: off), as LaTeX's listings keep a short listing whole; `linepenalty` the penalty
    * for a page break between two lines of the listing and `blankpenalty` the one for a break straight after a blank
    * line (both default 0: no penalty), so a negative `blankpenalty` and a positive `linepenalty` make the page
    * breaker prefer a blank line — the gap between two functions — to stranding a doc comment at the foot of a page
    * away from the function it documents. */
  private case class ListingStyle(
      size: Option[Double],
      leading: Option[Double],
      above: Double,
      below: Double,
      background: Color | Null,
      frame: Color | Null,
      frameWidth: Double,
      bar: Color | Null,
      barWidth: Double,
      padding: Double,
      minLines: Int,
      keepLines: Int,
      linePenalty: Int,
      blankPenalty: Int,
  ):
    def decorated: Boolean = background != null || frame != null || bar != null

    /** The text's distance from the strip's left and right edges. */
    def leftInset: Double =
      if !decorated then 0
      else (if bar != null then barWidth else if frame != null then frameWidth else 0.0) + padding
    def rightInset: Double = if !decorated then 0 else (if frame != null then frameWidth else 0.0) + padding

  private def listingStyle(family: String): ListingStyle =
    def opt(name: String): Option[Double] = typesetter.get(family + name).flatMap(Value.number)
    def colour(name: String): Color | Null =
      varString(family + name) match
        case "" | "none" => null
        case c           => Color(c)
    val background = colour("background")
    val frame      = colour("frame")
    val bar        = colour("bar")
    val decorated  = background != null || frame != null || bar != null
    ListingStyle(
      size = opt("size"),
      leading = opt("leading"),
      above = opt("above").getOrElse(0),
      below = opt("below").getOrElse(0),
      background = background,
      frame = frame,
      frameWidth = opt("framewidth").getOrElse(0.4),
      bar = bar,
      barWidth = opt("barwidth").getOrElse(2.0),
      padding = opt("padding").getOrElse(if decorated then 4.0 else 0.0),
      minLines = opt("minlines").fold(1)(_.round.toInt),
      keepLines = opt("keeplines").fold(0)(_.round.toInt),
      linePenalty = opt("linepenalty").fold(0)(_.round.toInt),
      blankPenalty = opt("blankpenalty").fold(0)(_.round.toInt),
    )

  /** What selecting the listing face (and its `leading`) sets, and so what a listing restores when it ends:
    * `selectFont` re-derives the leading and the interword glue from the face it selects. */
  private val ListingFaceVars = Seq("baselineskip", "spaceskip", "xspaceskip")

  /** The watch for a blank line after a block that belongs to the paragraph around it (see [[endParEnv]]): 0 none,
    * 1 the block's own source line has not ended yet, 2 it has — a blank line now turns the following paragraph's
    * indent back on. */
  private var afterBlock = 0

  /** The typesetter's count of paragraphs opened when the watch began, so a paragraph opened since ends it. */
  private var afterBlockParagraphs = 0L

  /** End a block that is part of the paragraph around it — a list, a listing — the way LaTeX's `\@endparenv` does:
    * the open paragraph is broken and the indent is left off, so text written straight after the block carries the
    * surrounding paragraph on, flush; but a blank line after it starts a new paragraph, indented. A blank line is not
    * a token the macro layer can see, so the handler — which does see it — keeps the watch. `\endparenv` is this
    * as a primitive, for the packages' list environments. */
  def endParEnv(): Unit =
    typesetter.paragraph()
    resetNewlineCount()
    typesetter.indentParagraph = false
    afterBlock = 1
    afterBlockParagraphs = typesetter.paragraphsStarted

  /** An environment is ending (`\end`): a block that ended its body — a listing, a list — no longer has a
    * surrounding paragraph to carry on, because the environment's end is itself the end of that paragraph. So the
    * watch is closed and the indent is put back on, as any finished paragraph leaves it: what follows the
    * environment opens indented or flush exactly as it would after an environment ending in text. (Without this the
    * listing's flush start leaked past the `\end`, and a note set after an exercise ending in code opened flush.)
    * Called before the end-code runs, so an environment that is itself such a block (`\end{itemize}`, whose end-code
    * is `\endparenv`) still opens a watch of its own. */
  override def closeBlockWatch(): Unit =
    if afterBlock > 0 && typesetter.paragraphsStarted == afterBlockParagraphs then typesetter.indentParagraph = true
    afterBlock = 0

  /** The listing face's bold/italic cuts, made on demand from `base`. */
  private def cutsOf(base: Font): CodeStyle => Font =
    val t    = typesetter
    val cuts = mutable.Map[(Boolean, Boolean), Font]()
    style =>
      if !style.bold && !style.italic then base
      else
        cuts.getOrElseUpdate(
          (style.bold, style.italic),
          t.makeFont(
            base.typeface,
            base.size,
            base.style ++ Option.when(style.bold)("bold") ++ Option.when(style.italic)("italic"),
          ),
        )

  /** One line's runs as boxes in the listing face; an empty line is a single space so it still occupies a line. */
  private def lineContent(runs: Seq[CodeRun], base: Font, fontFor: CodeStyle => Font): Seq[Box] =
    val nonEmpty = runs.filter(_.text.nonEmpty)
    if nonEmpty.isEmpty then Seq(new CharBox(typesetter, " ", base, typesetter.currentColor))
    else nonEmpty.map(run => new CharBox(typesetter, run.text, fontFor(run.style), run.color))

  /** Warn, as an overfull \hbox does, when a listing line is wider than the room it has. Warning only. */
  private def checkOverfull(index: Int, runs: Seq[CodeRun], content: Seq[Box], room: Double): Unit =
    val by = content.map(_.width).sum - room
    if by > 0.01 then
      val text = runs.map(_.text).mkString
      val shown = if text.length > 40 then text.take(40) + "…" else text
      typesetter.warnAt(f"""overfull listing line ${index + 1} ($by%.2fpt too wide): "$shown"""", null)

  /** Stack a block of pre-styled lines onto the vertical list, in the look its `family` settings ask for (see
    * [[ListingStyle]]). With no setting in force: one natural-height HBox per line, spaced by the listing face's own
    * leading, no space or decoration around it.
    *
    * Everything the face switch sets — the leading, the rigid monospace interword glue — is put back when the
    * listing ends; before, they leaked into every later paragraph of the enclosing group, which then set its spaces
    * at the code face's rigid width. The face is sized and led as asked;
    * `above` space goes before; decorated lines become [[ListingStrip]]s spanning the measure, strutted to exactly
    * one leading so their slices touch; a listing of at most `keeplines` lines is not broken at all, breaks that
    * would leave fewer than `minlines` non-blank lines at either end are forbidden by penalties, and any other break
    * takes `blankpenalty` after a blank line and `linepenalty` elsewhere (a blank line being one with nothing but
    * spaces); then `below` space. A run styled bold or italic is set in that cut of the listing face. No line
    * breaking — one input line is one output line, set as literal fixed-width runs so leading spaces survive; a line
    * wider than the measure (less the decoration's insets) is reported as an overfull listing line.
    *
    * A listing is part of the paragraph around it, as in LaTeX's listings: text written straight after it carries
    * on, flush; after a blank line it is a new paragraph, indented (see [[endParEnv]]).
    *
    * Line numbers and a caption, when they come, belong here: a number is one more box at the head of each line's
    * content (inside the inset), a caption a box before or after the stack, kept to it by a penalty like the ones
    * `minlines` adds. */
  private def placeLines(selectFont: () => Unit, lines: Seq[Seq[CodeRun]], family: String = "code"): Unit =
    val style = listingStyle(family)
    val t     = typesetter
    t.paragraph() // close any open paragraph: the block rides the vertical list
    resetNewlineCount()
    // The space around a listing is glue, as `\vskip` and the listings package's aboveskip/belowskip are. It was a
    // VSpaceBox, which the page builder never breaks at and which, being discardable, made the glue after it no
    // breakpoint either — so a listing with `above`/`below` space was welded to the text on BOTH sides, and once the
    // listing itself was unbreakable (`keeplines`) a run of them could leave no legal break on a page at all. Now a page
    // may break at the space below a listing. The space above stays unbreakable, as TeX's \predisplaypenalty keeps a
    // display: the line that introduces a listing ("and here is what it prints:") is never left at the foot of a page.
    // It is `\nobreak\vskip`, a penalty and then glue, rather than glue flagged nobreak, because a vbox turns its glue
    // into fixed space and the flag with it — and inside a box that breaks across pages (\vsplit) the line would part.
    if style.above != 0 then
      t add new Penalty(Penalty.Inhibit)
      t add Glue(style.above)
    // Not a group (t.enter/exit): a page can ship out while the lines are added, and what its head and foot set
    // would be lost when the group closed. Only what the face switch sets is put back.
    val savedFont = t.currentFont
    val savedVars = ListingFaceVars.map(n => n -> t.get(n))
    selectFont()
    for size <- style.size do t.selectFont(t.currentFont.typeface, size, t.currentFont.style)
    for lead <- style.leading do t.set("baselineskip", Glue(lead))
    val base    = t.currentFont
    val fontFor = cutsOf(base)
    val hsize   = t.getNumber("hsize")
    val room    = hsize - style.leftInset - style.rightInset
    val n       = lines.length
    val keep    = style.minLines max 1
    // Non-blank lines before each line, so `minlines` counts real lines at either end of a break: a blank line in
    // the first or last few is no line of code, and counting it let a blank-line bonus strand a lone first line.
    val realBefore = lines.scanLeft(0)((c, l) => if blank(l) then c else c + 1)
    val real       = realBefore(n)
    val whole      = style.keepLines > 0 && n <= style.keepLines
    val edge    = if style.decorated then style.padding + (if style.frame != null then style.frameWidth else 0.0) else 0.0
    val strut   = t.strut

    for (runs, i) <- lines.zipWithIndex do
      val content = lineContent(runs, base, fontFor)
      checkOverfull(i, runs, content, room)
      if i > 0 then
        val p =
          if whole || keep > 1 && (realBefore(i) < keep || real - realBefore(i) < keep) then Penalty.Inhibit
          else if blank(lines(i - 1)) && !blank(runs) then style.blankPenalty
          else style.linePenalty
        if p != 0 then t add new Penalty(p)
      if style.decorated then
        val inner = new HBox(content)
        t add new ListingStrip(
          inner,
          hsize,
          style.leftInset,
          strut.ascent,
          strut.descent,
          if i == 0 then edge else 0.0,
          if i == n - 1 then edge else 0.0,
          style.background,
          style.frame,
          style.frameWidth,
          style.bar,
          style.barWidth,
          first = i == 0,
          last = i == n - 1,
          blank = blank(runs),
          padding = style.padding,
        )
      else t add new HBox(content)

    t.currentFont = savedFont // the running font, leading and interword glue again
    for case (name, Some(v)) <- savedVars do t.set(name, v)
    if style.below != 0 then t add Glue(style.below)
    endParEnv()

  /** Whether a listing line sets nothing but spaces. */
  private def blank(runs: Seq[CodeRun]): Boolean = runs.forall(_.text.forall(_ == ' '))

  /** A variable's value as a trimmed string, or "" if it is unset — for reading the `codelang` / `codetheme`
    * selections that a `\code` block consults. */
  private def varString(name: String): String =
    get(name) match
      case Value.Undefined => ""
      case v               => Value.display(v).trim

  /** Split a raw verbatim/code body into its source lines: drop the newline that follows `\begin{…}` and the one
    * just before `\end{…}` (neither is part of the content), keep every interior blank line, and tolerate CRLF
    * endings. A tab is expanded to the next 8-column stop (`CodeFile.expandTabs`), as a terminal shows it, rather
    * than set as one space. */
  private def verbatimLines(body: String): Seq[String] =
    var s = body
    if s.startsWith("\r\n") then s = s.substring(2)
    else if s.startsWith("\n") then s = s.substring(1)
    if s.endsWith("\r\n") then s = s.dropRight(2)
    else if s.endsWith("\n") then s = s.dropRight(1)
    s.split("\n", -1).toIndexedSeq.map(l => CodeFile.expandTabs(if l.endsWith("\r") then l.dropRight(1) else l))

  def suppressOutput(suppress: Boolean): Unit = suppressed = suppress

  override def outputSuppressed: Boolean = suppressed

  override def fontUnit(unit: String): Option[Double] =
    val font = typesetter.currentFont

    if font == null then None
    else
      unit match
        case "em" => Some(font.size)
        case "ex" => Some(font.xHeight)
        case _    => None

  def command(name: String, args: Seq[Value], pos: CharReader): Value =
    typesetter.mode match
      case m: MathMode =>
        // in math, an unknown control sequence is looked up in the math symbol tables before it is an error
        if m.addCommand(name) then Value.Nil
        else error(s"Unknown math symbol: \\$name", pos)
      case _ =>
        // Typesetting commands are registered as Primitives; unknown commands are errors
        error(s"Unknown command: \\$name", pos)

  /** Toggle math at a `$` (inline) or `$$` (display); the active-character handler has already recognised and
    * consumed the second `$` of a display delimiter and passes `display` accordingly. Entering inline flushes
    * any pending interword space (a newline just before the `$` is a space, as in text) and clears the
    * pending-newline state so the math box joins the line cleanly; entering display ends the paragraph and
    * sets the formula on its own line. Exiting lays the math list out and places the resulting box.
    *
    * Only a list a `$` opened may be closed by one. Met inside a nested list — a matrix cell, a script, a fraction
    * part, a braced group — a `$` would pop that list out from under the construct building it, which then pops
    * a mode it never pushed (in 0.34.0, `\cases{ a & if $b = 0$ }` crashed in `ParagraphMode.result`); so it is
    * an error, at the `$`, as TeX's "Display math should end with $$" / "Missing } inserted" are. Text inside
    * math (`\text{…}`, `\hbox{…}`, `\cases`'s second column) is not math, so a `$` there opens a new formula. */
  def toggleMath(display: Boolean, pos: CharReader = null): Unit =
    typesetter.mode match
      case m: MathMode if !m.shifted =>
        error(
          s"a ${if display then "$$" else "$"} cannot open or close math inside a sub-formula (a matrix or array cell, " +
            "a script, a fraction part or a {…} group in a formula); to set words with math in a formula, use \\text{…}",
          pos,
        )
      case _: MathMode if suppressed =>
        // a formula met while output is suppressed (an expression being evaluated) sets nothing: drop it
        typesetter.mode.exit
        newlineCount = 0
      case m: MathMode =>
        typesetter.exitMath()
        newlineCount = 0
        // A display is part of the paragraph around it, as in TeX: text written straight after `$$…$$` continues the
        // sentence and sets flush, while a blank line after the display starts a new paragraph, indented. That is
        // what a list's end does (endParEnv), so a display ends the same way.
        if m.style.isDisplay then endParEnv()
      case _ =>
        if !display then pendingSpace()
        newlineCount = 0
        typesetter.enterMath(display)

  /** Capture a formula as its source, `$…$` (or `$$…$$`), when a `$` opens one while text is being captured — a
    * caption's or heading's text filed for `\nameref` and the contents lists. Answers whether it did.
    *
    * Before 0.34.8 the formula was entered as math as usual. Its characters went to the capture buffer, since text
    * is captured in math as anywhere else, but every box a math command builds itself — a radical's surd, a
    * fraction's rule — went to the typesetter, and the formula's box was set on the page wherever the capture
    * happened. A float's caption is captured twice (for `currentlabelname` and the contents entry), so a
    * `$\sqrt{2}$` in one drew two root signs at the top of the float, and the captured text read "2". Captured as
    * source, nothing reaches the page and the entry sets the formula when the list replays it. */
  def captureMath(proc: Processor, display: Boolean, pos: CharReader): Boolean =
    if !capturing || typesetter.mode.isInstanceOf[MathMode] then false
    else
      val delim = if display then "$$" else "$"
      val body  = proc.collectMathBody(display, pos)

      captureSink.nn.append(delim).append(proc.expandToSource(body, pos, math = true)).append(delim)
      true

  /** Set a recorded title — what `\nameref` prints, and a running head's `\the\firstmark` — as the heading set it:
    * the words as text, its escaped characters as themselves, and each formula in it, kept as its `$…$` source by
    * [[captureMath]], set as math (the contents lists, which replay their entries as source, need nothing of this).
    * Read into another title, it stays the source it is. */
  def titleText(proc: Processor, title: String): Unit =
    if capturing && proc.readingTitle then text(title)
    else
      AnchorBox.titlePieces(title).foreach {
        case AnchorBox.TitlePiece.Formula(source) => proc.processContent(source)
        case AnchorBox.TitlePiece.Words(words)    => text(words)
      }

  /** Typeset a math sub-formula — a script field, a fraction numerator, a radicand — by running its tokens
    * through a nested [[MathMode]] at the given style (so it is set at the right smaller size), and return
    * the laid-out box. Must be called with a math mode on top, which it scales from. The body must leave that
    * nested mode on top, as it found it; if it did not, closing "the sub-formula" would pop someone else's mode,
    * so that is reported here, at the construct, rather than surfacing later as a mode-stack crash. */
  def mathSubFormula(proc: Processor, style: MathStyle, body: Vector[Token]): Box | Null =
    typesetter.mode match
      case parent: MathMode =>
        val sub = new MathMode(typesetter, parent.baseMathFont, style)
        typesetter.push(sub)
        proc.processTokenList(body)
        if typesetter.mode ne sub then
          throw TexishException("a math sub-formula ended in a different mode than it began in (an unbalanced $ or group)")
        typesetter.mode.exit // pop the sub-formula's mode and lay its list out
      case _ => null

  /** Attach a super- or subscript at a `^` / `_`. Inside math, the script field (the next group or token) is
    * read, typeset by a nested math mode one style smaller, and attached to the most recent atom. Outside
    * math the marker is just its literal character, so prose containing `^` or `_` is left untouched. */
  def mathScript(proc: Processor, superscript: Boolean, pos: CharReader): Unit =
    if !suppressed then
      typesetter.mode match
        case parent: MathMode =>
          val field = proc.readScriptField(pos)
          val box   = mathSubFormula(proc, parent.scriptStyle(superscript), field)

          if box ne null then parent.addScript(superscript, box)
        case _ =>
          text(if superscript then "^" else "_")

  /** Add a Box directly to the current mode */
  def addBox(box: Box): Unit =
    if !suppressed then
      pendingSpace()
      typesetter add box
      newlineCount = 0

  /** Begin a paragraph for horizontal material met in vertical mode, as [[link]] does — but not while output is
    * suppressed or captured, where nothing is set and a paragraph opened would be empty. */
  def leaveVmode(): Unit =
    if !suppressed && !capturing then typesetter.leaveVmode

  /** Set what `emit` produces as a hyperlink: in a box of its own, wrapped in a [[LinkBox]] to `target` — a URI, or
    * with `internal` the name of a destination in this document — and drawn in `color` when there is one (the
    * surrounding colour otherwise). Where a box cannot go — output suppressed while an expression is evaluated, text
    * being captured, math — `emit` simply runs, so the text is what a non-link would have produced.
    */
  def link(target: String, internal: Boolean, color: Option[Color])(emit: => Unit): Unit =
    if suppressed || capturing || typesetter.mode.isInstanceOf[MathMode] then emit
    else
      if typesetter.mode.isInstanceOf[VerticalMode] then typesetter.leaveVmode
      flushPendingSpace()
      typesetter.hbox(null)
      typesetter.enter()
      color.foreach(typesetter.currentColor = _)
      emit
      typesetter.exit()
      val box = typesetter.mode.exit
      if box ne null then addBox(new LinkBox(box, target, internal))

  /** The colour a link is drawn in, from the variable `name` (`linkcolor` for internal links, `urlcolor` for
    * `\href` and `\url`): unset gives `default`, an empty value the surrounding colour, anything else that colour.
    */
  def linkColor(name: String, default: Option[Color]): Option[Color] =
    typesetter.get(name) match
      case None                                             => default
      case Some(v) if Value.display(v).trim.isEmpty         => None
      case Some(v)                                          => Some(Color(Value.display(v).trim))

  /** Emit a pending interword space (from a source newline before this point) into the current paragraph now.
    * A primitive that builds a sub-box — \href, \url, \underline — pushes a fresh hbox mode and typesets its
    * body into it; the body text would otherwise clear the pending-newline state in the wrong mode, so the
    * space before the box is dropped. Calling this while still in the paragraph (before the hbox is pushed)
    * flushes that space first. With no space pending it is a no-op. */
  def flushPendingSpace(): Unit =
    if !suppressed then
      pendingSpace()
      newlineCount = 0
      pendingNewlineMode = null

  /** Output a numeric value as text */
  def outputNumber(d: Double): Unit =
    val s = if d % 1 == 0 then d.toInt.toString else d.toString
    text(s)

  /** Reset newline count (useful after certain operations) */
  def resetNewlineCount(): Unit = newlineCount = 0

  /** A kind word tied to what follows it — "Chapter~4", "page~84": the word as an unhyphenated box of its own, then a
    * tie (stretching like any interword space, but no break), then the rest, as LaTeX's `Chapter~\ref{…}`. Captured
    * as a value, or in math, it is the two words with a plain space, as it always was. */
  def tiedText(kind: String, rest: String): Unit =
    if capturing || suppressed || typesetter.mode.isInstanceOf[MathMode] then text(s"$kind $rest")
    else
      unhyphenatedText(kind)
      tie()
      text(rest)

  /** Set a word that must never be hyphenated — the kind word `\autoref` puts before a number — as an LR box of
    * its own, as `\mbox{…}` would set it. Captured, suppressed or math text is passed on as plain text. */
  def unhyphenatedText(s: String): Unit =
    if capturing || suppressed || typesetter.mode.isInstanceOf[MathMode] || s.isEmpty then text(s)
    else
      typesetter.leaveVmode
      flushPendingSpace()
      typesetter.hbox(null)
      uncaptured(text(s))
      typesetter.mode.exit match
        case b: Box => typesetter add b
        case null   =>
      newlineCount = 0
      pendingNewlineMode = null

  /** Run out-of-band material (running headers, footers) with a clean inline state: a newline pending in the
    * document at shipout time must not leak a space into the header, and building the header must not disturb
    * the document's own pending state.
    */
  def isolated[A](body: => A): A =
    val saved        = newlineCount
    val savedContent = lineHasContent

    newlineCount = 0

    try body
    finally
      newlineCount = saved
      lineHasContent = savedContent
