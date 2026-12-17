package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import scala.collection.mutable

import io.github.edadma.texish.{Box, Builder, CharBox, CodeHighlight, CodeRun, CodeStyle, Font, HBox, HSpaceBox, HorizontalMode, MathMode, MathStyle, Mode, ParagraphMode, PictureMode, Typesetter, VerticalMode}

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
        typesetter add " "
        if b.nonEmpty then
          lastSpaceMode = b
          lastSpaceBox = b.last
          lastSpaceLength = b.length
      case _ => typesetter add " "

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
        case _: HorizontalMode if newlineCount == 0 || !(typesetter.mode eq pendingNewlineMode) =>
          // the first line break in this paragraph: one pending from a paragraph that has since closed (a box
          // body's last line, say) is stale and says nothing about whether this line is blank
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
          // verbatim: the typewriter role of the current family, one uncoloured run per source line
          placeLines(() => typesetter.mono(), verbatimLines(body).map(line => Seq(plainRun(line))))

  /** Typeset a code listing: each source line on its own output line, set in the JetBrains Mono code face with
    * leading and interior spaces preserved and no line breaking. With a `lang` the body is syntax-highlighted
    * using that language's grammar — a `lang.tmLanguage.json` found from `from` (the directory of the file
    * asking), else the bundled one — and the current code theme (`codetheme`, defaulting to a light theme that
    * reads on a white page); with an empty `lang` it is set plain. An unknown language is an error. */
  def placeCode(lang: String, body: String, pos: CharReader, from: String = "."): Unit =
    if !suppressed then
      val lines = verbatimLines(body)
      val styled: Seq[Seq[CodeRun]] =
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
      placeLines(() => typesetter.typeface("jetbrains"), styled)

  /** Set lines exactly as the `verbatim` environment sets its body: the typewriter role of the current family, one
    * uncoloured run per line. Used by `\verbatimfile`. */
  def placeVerbatim(lines: Seq[String]): Unit =
    if !suppressed then placeLines(() => typesetter.mono(), lines.map(line => Seq(plainRun(line))))

  /** A run of unhighlighted text: the running ink, the regular cut. */
  private def plainRun(text: String): CodeRun = CodeRun(text, CodeStyle(typesetter.currentColor))

  /** Stack a block of pre-styled lines onto the vertical list as fixed-line boxes: close any open paragraph,
    * select the listing font, then add one HBox per line of runs (an empty line gets a single space so it still
    * occupies a line), and restore the running font. A run styled bold or italic is set in that cut of the listing
    * font's family, at its size; where the family has no such cut the font substitution falls back to the nearest
    * one it has. No line breaking — one input line is one output line; leading spaces survive because each run is
    * set as a literal fixed-width string. */
  private def placeLines(selectFont: () => Unit, lines: Seq[Seq[CodeRun]]): Unit =
    val t = typesetter
    t.paragraph() // close any open paragraph: the block rides the vertical list
    resetNewlineCount()
    val saved = t.currentFont
    selectFont()
    val base = t.currentFont
    val cuts = mutable.Map[(Boolean, Boolean), Font]()

    def fontFor(style: CodeStyle): Font =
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

    for runs <- lines do
      val nonEmpty = runs.filter(_.text.nonEmpty)
      val boxes: Seq[Box] =
        if nonEmpty.isEmpty then Seq(new CharBox(t, " ", base, t.currentColor))
        else nonEmpty.map(run => new CharBox(t, run.text, fontFor(run.style), run.color))
      t add new HBox(boxes)
    t.currentFont = saved

  /** A variable's value as a trimmed string, or "" if it is unset — for reading the `codelang` / `codetheme`
    * selections that a `\code` block consults. */
  private def varString(name: String): String =
    get(name) match
      case Value.Undefined => ""
      case v               => Value.display(v).trim

  /** Split a raw verbatim/code body into its source lines: drop the newline that follows `\begin{…}` and the one
    * just before `\end{…}` (neither is part of the content), keep every interior blank line, and tolerate CRLF
    * endings. */
  private def verbatimLines(body: String): Seq[String] =
    var s = body
    if s.startsWith("\r\n") then s = s.substring(2)
    else if s.startsWith("\n") then s = s.substring(1)
    if s.endsWith("\r\n") then s = s.dropRight(2)
    else if s.endsWith("\n") then s = s.dropRight(1)
    s.split("\n", -1).toIndexedSeq.map(l => if l.endsWith("\r") then l.dropRight(1) else l)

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
    * sets the formula on its own line. Exiting lays the math list out and places the resulting box. */
  def toggleMath(display: Boolean): Unit =
    if typesetter.mode.isInstanceOf[MathMode] then
      typesetter.exitMath()
      newlineCount = 0
    else
      if !display then pendingSpace()
      newlineCount = 0
      typesetter.enterMath(display)

  /** Typeset a math sub-formula — a script field, a fraction numerator, a radicand — by running its tokens
    * through a nested [[MathMode]] at the given style (so it is set at the right smaller size), and return
    * the laid-out box. Must be called with a math mode on top, which it scales from. */
  def mathSubFormula(proc: Processor, style: MathStyle, body: Vector[Token]): Box | Null =
    typesetter.mode match
      case parent: MathMode =>
        typesetter.push(new MathMode(typesetter, parent.baseMathFont, style))
        proc.processTokenList(body)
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
