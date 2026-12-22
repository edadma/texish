package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.path.Path
import io.github.edadma.texish.{AnchorBox, Color, EmbeddedPackages, TexishException}
import scala.collection.mutable

/** The streaming processor/expander for parser.
  *
  * This is the core engine that reads tokens, expands macros, and calls the handler. Unlike an AST-based interpreter,
  * this processes tokens as they come, expanding macros immediately.
  *
  * @param handler The handler to receive events
  */
class Processor(val handler: Handler):
  // Token sources form a stack - macro expansions push new sources
  private val tokenSources = mutable.Stack[TokenSource]()

  // The value the most recent value-producing primitive set, if any. None means "nothing produced a value", which
  // is a different fact from "produced Nil" — the expression evaluator falls back to the source text on the first
  // and must not on the second, or a primitive could never legitimately answer nothing.
  private var lastResult: Option[Value] = None

  // Built-in primitives
  private val primitives = mutable.Map[String, Primitive]()

  // Registered active character handlers
  private val actives = mutable.Map[Char, Active]()

  // Names of the environments currently open, innermost last, so \end can verify it matches \begin
  private[parser] val envStack = mutable.Stack[String]()

  // The directory of the file currently being processed, innermost last. The bottom is the top-level document's
  // directory (set by the host via setBaseDir); each \use pushes the loaded module's directory while it runs, so a
  // module that itself does a relative \use resolves it against the module's own location, not the document's.
  private val dirStack = mutable.Stack[String]()

  // Canonical (absolute, normalized) paths of every module already loaded by \use, so a second \use of the same
  // file is a no-op — dependency diamonds load once.
  private val loadedModules = mutable.Set[String]()

  // True while a module (\use) is loading. A module is code, not prose: the line breaks and indentation between
  // the statements of a captured macro/environment body are insignificant. While this is set, a captured body has
  // that layout dropped (see moduleBody), so package code can be indented freely without a line break or an
  // indent becoming a stray interword space when the macro later runs in a document.
  var inModuleLoad: Boolean = false

  // Named counters (LaTeX-style \newcounter/\stepcounter/\value, …). Counters are global by definition — TeX never
  // restores them at group exit — so they live in plain maps here rather than the scoped variable store.
  // counterValues maps a counter name to its current integer; counterParent maps a child counter to the parent
  // whose \stepcounter resets it (LaTeX's reset lists), applied recursively by \stepcounter.
  private[parser] val counterValues = mutable.Map[String, Int]()
  private[parser] val counterParent = mutable.Map[String, String]()

  // Register default primitives
  registerPrimitive("def", DefPrimitive)
  registerPrimitive("gdef", GdefPrimitive)
  registerPrimitive("global", GlobalPrimitive)
  registerPrimitive("let", LetPrimitive)
  registerPrimitive("set", SetPrimitive)
  registerPrimitive("if", IfPrimitive)
  registerPrimitive("ifx", IfxPrimitive)
  registerPrimitive("else", ElsePrimitive)
  registerPrimitive("fi", FiPrimitive)
  registerPrimitive("the", ThePrimitive)

  // Loop primitives
  registerPrimitive("for", ForPrimitive)
  registerPrimitive("while", WhilePrimitive)
  registerPrimitive("done", DonePrimitive)

  // File inclusion (raw input) and module import (load-once, no typesetting)
  registerPrimitive("include", IncludePrimitive)
  registerPrimitive("use", UsePrimitive)

  // Scripture: translate a USFM file into calls on the `usfm` package's macros and typeset it
  registerPrimitive("usfm", UsfmPrimitive)

  // Arithmetic primitives
  registerPrimitive("+", AddPrimitive)
  registerPrimitive("-", SubPrimitive)
  registerPrimitive("*", MulPrimitive)
  registerPrimitive("/", DivPrimitive)
  registerPrimitive("calc", CalcPrimitive)
  registerPrimitive("round", RoundPrimitive)

  // Comparison primitives
  registerPrimitive("=", EqPrimitive)
  registerPrimitive("<", LtPrimitive)
  registerPrimitive(">", GtPrimitive)
  registerPrimitive("<=", LePrimitive)
  registerPrimitive(">=", GePrimitive)
  registerPrimitive("!=", NePrimitive)

  // String primitives
  registerPrimitive("upcase", UpcasePrimitive)
  registerPrimitive("downcase", DowncasePrimitive)
  registerPrimitive("trim", TrimPrimitive)
  registerPrimitive("size", SizePrimitive)
  registerPrimitive("accent", AccentPrimitive)
  registerPrimitive("detokenize", DetokenizePrimitive)
  registerPrimitive("indexterm", IndexTermPrimitive)

  // Sequence primitives
  registerPrimitive("seq", SeqPrimitive)
  registerPrimitive("words", WordsPrimitive)
  registerPrimitive("message", MessagePrimitive)
  registerPrimitive("error", ErrorPrimitive)
  registerPrimitive("warning", WarningPrimitive)

  // \codesyntax - declare the rest of the loading module to be code (see codeSyntax). Only a module can say it.
  registerPrimitive(
    "codesyntax",
    new Primitive:
      def execute(proc: Processor, pos: CharReader): Unit =
        if !proc.inModuleLoad then proc.handler.error("\\codesyntax can only be used in a package (a \\use'd module)", pos)
        else proc.codeSyntax = true,
  )

  // \space - one ordinary interword space, exactly as a typed space sets. Code that sets text under \codesyntax,
  // where typed whitespace only separates, writes the spaces it means to set this way.
  registerPrimitive(
    "space",
    new Primitive:
      def execute(proc: Processor, pos: CharReader): Unit = proc.handler.explicitSpace(),
  )

  // \  (control space) - TeX's \␣: an interword space that is always set and ignores the space factor, so `Mr.\ Smith`
  // takes an ordinary space where a typed one after the period would widen to a sentence space. A backslash ending a
  // line, or before a tab, is the same command, as plain TeX defines \^^M and \^^I to be \␣.
  for name <- Seq(" ", "\n", "\r", "\t") do
    registerPrimitive(
      name,
      new Primitive:
        def execute(proc: Processor, pos: CharReader): Unit = proc.handler.controlSpace(),
    )
  registerPrimitive("oklch", OklchPrimitive)
  registerPrimitive("oklchof", OklchOfPrimitive)
  registerPrimitive("range", RangePrimitive)
  registerPrimitive("cat", CatPrimitive)
  registerPrimitive("head", HeadPrimitive)
  registerPrimitive("tail", TailPrimitive)
  registerPrimitive("last", LastPrimitive)

  // Map/object primitive
  registerPrimitive("map", MapPrimitive)
  registerPrimitive("mapset", MapSetPrimitive)
  registerPrimitive("mapget", MapGetPrimitive)
  registerPrimitive("maphas", MapHasPrimitive)
  registerPrimitive("mapdel", MapDelPrimitive)
  registerPrimitive("keys", KeysPrimitive)
  registerPrimitive("values", ValuesPrimitive)

  // Data primitives: indexing, slicing, ordering, searching and folding over sequences and strings
  // (see PrimitivesData.scala). A string counts as the sequence of its characters throughout.
  registerPrimitive("nth", NthPrimitive)
  registerPrimitive("slice", SlicePrimitive)
  registerPrimitive("reverse", ReversePrimitive)
  registerPrimitive("put", PutPrimitive)
  registerPrimitive("append", AppendPrimitive)
  registerPrimitive("prepend", PrependPrimitive)
  registerPrimitive("concat", ConcatPrimitive)
  registerPrimitive("join", JoinPrimitive)
  registerPrimitive("chunk", ChunkPrimitive)
  registerPrimitive("contains", ContainsPrimitive)
  registerPrimitive("indexof", IndexOfPrimitive)
  registerPrimitive("total", TotalPrimitive)
  registerPrimitive("minimum", MinimumPrimitive)
  registerPrimitive("maximum", MaximumPrimitive)
  registerPrimitive("sort", SortPrimitive)
  registerPrimitive("sortby", SortByPrimitive)
  registerPrimitive("filter", FilterPrimitive)
  registerPrimitive("transform", TransformPrimitive)
  registerPrimitive("split", SplitPrimitive)
  registerPrimitive("readbibtex", ReadBibtexPrimitive)
  registerPrimitive("replace", ReplacePrimitive)
  registerPrimitive("repeat", RepeatPrimitive)
  registerPrimitive("startswith", StartsWithPrimitive)
  registerPrimitive("endswith", EndsWithPrimitive)
  registerPrimitive("fixed", FixedPrimitive)
  registerPrimitive("ord", OrdPrimitive)
  registerPrimitive("chr", ChrPrimitive)

  // Token-stream control
  registerPrimitive("ignorespaces", IgnoreSpacesPrimitive)

  // Hooks: register deferred code under a name, run it later
  registerPrimitive("addtohook", AddToHookPrimitive)
  registerPrimitive("usehook", UseHookPrimitive)

  // Environments: \begin{name} … \end{name} runs the env's begin/end code around a scoped body
  registerPrimitive("newenvironment", NewEnvironmentPrimitive)
  registerPrimitive("begin", BeginPrimitive)
  registerPrimitive("end", EndPrimitive)
  registerPrimitive(EndParagraphName, EndParagraphPrimitive)
  registerPrimitive("newrawenvironment", NewRawEnvironmentPrimitive)
  registerPrimitive("scantokens", ScanTokensPrimitive)

  // Number-formatting primitives (section/list/footnote labels)
  registerPrimitive("arabic", ArabicPrimitive)
  registerPrimitive("roman", RomanPrimitive)
  registerPrimitive("Roman", RomanUpPrimitive)
  registerPrimitive("alph", AlphPrimitive)
  registerPrimitive("Alph", AlphUpPrimitive)
  registerPrimitive("fnsymbol", FnSymbolPrimitive)

  // Named counters (LaTeX's \newcounter family). The formatters above turn a counter's value into a label; these
  // hold and advance the value. \value reads a counter as a number, so \arabic{\value{section}} composes the two.
  registerPrimitive("newcounter", NewCounterPrimitive)
  registerPrimitive("setcounter", SetCounterPrimitive)
  registerPrimitive("addtocounter", AddToCounterPrimitive)
  registerPrimitive("value", ValuePrimitive)
  registerPrimitive("counterwithin", CounterWithinPrimitive)
  registerPrimitive("stepcounter", StepCounterPrimitive)

  // Escape sequences for special characters
  registerPrimitive("{", LiteralPrimitive("{"))
  registerPrimitive("}", LiteralPrimitive("}"))
  registerPrimitive("%", LiteralPrimitive("%"))
  registerPrimitive("\\", LiteralPrimitive("\\"))
  // a backslash by name, as LaTeX's \textbackslash (and \backslash, its math name, here in text as well): unlike \\
  // it is never read as a row end, so it is the one that works anywhere in a table
  registerPrimitive("textbackslash", LiteralPrimitive("\\"))
  registerPrimitive("backslash", LiteralPrimitive("\\"))
  registerPrimitive("~", LiteralPrimitive("~"))
  // & and # are alignment-active only inside \halign; \& and \# are their literals everywhere
  registerPrimitive("&", LiteralPrimitive("&"))
  registerPrimitive("#", LiteralPrimitive("#"))
  // $ is the active math toggle; \$ is a literal dollar sign (for prose, prices, code samples)
  registerPrimitive("$", LiteralPrimitive("$"))
  // _ is the subscript marker in math and itself in text; \_ is a literal underscore everywhere, as in TeX
  registerPrimitive("_", LiteralPrimitive("_"))
  // TeX's one-character text accents; \^{} alone is a caret (see TextAccentPrimitive)
  registerPrimitive("^", TextAccentPrimitive("^", '̂', "^"))
  registerPrimitive("'", TextAccentPrimitive("'", '́', "´"))
  registerPrimitive("`", TextAccentPrimitive("`", '̀', "`"))
  registerPrimitive("\"", TextAccentPrimitive("\"", '̈', "¨"))

  // Common text symbols, under their standard LaTeX names. Each is a single Unicode character emitted as literal
  // text — the same mechanism as the escapes above — so any document can type them, not only ones that
  // \use{document}: a poster, a chord chart or a music score wants an em-dash or a degree sign without pulling in
  // article-class title and sectioning machinery. A \def of the same name still overrides, as for any primitive.
  // (\dots / \ldots are mode-sensitive — a low ellipsis in text, dot glyphs in math — so they are registered with
  // the typesetting primitives, which know the mode, not here.)
  registerPrimitive("S", LiteralPrimitive("§"))
  registerPrimitive("P", LiteralPrimitive("¶"))
  registerPrimitive("dag", LiteralPrimitive("†"))
  registerPrimitive("ddag", LiteralPrimitive("‡"))
  registerPrimitive("copyright", LiteralPrimitive("©"))
  registerPrimitive("textregistered", LiteralPrimitive("®"))
  registerPrimitive("texttrademark", LiteralPrimitive("™"))
  registerPrimitive("pounds", LiteralPrimitive("£"))
  registerPrimitive("textbullet", LiteralPrimitive("•"))
  registerPrimitive("textemdash", LiteralPrimitive("—"))
  registerPrimitive("textendash", LiteralPrimitive("–"))
  registerPrimitive("textdegree", LiteralPrimitive("°"))

  def registerPrimitive(name: String, prim: Primitive): Unit =
    primitives(name) = prim

  /** The primitive bound to `name`, if any — used by `\let` to alias a built-in. */
  def lookupPrimitive(name: String): Option[Primitive] = primitives.get(name)

  /** Register an active character handler.
    *
    * When the given character is encountered in input, it will be treated as an active character
    * and the handler's execute method will be called.
    *
    * @param c The character to treat as active
    * @param active The handler to call when this character is encountered
    */
  def registerActive(c: Char, active: Active): Unit =
    actives(c) = active

  /** Get the set of active characters (registered actives + default ~) */
  def activeChars: Set[Char] = actives.keySet.toSet + '~'

  /** Process input from a string */
  def process(input: String): Unit =
    val tokenizer = Tokenizer(input, activeChars)

    tokenizer.name = sourceName
    tokenizer.reportsPosition = true
    process(tokenizer)

  private var sourceName: String | Null = null

  /** Name the document being processed, so a warning about it can say which file it is in. */
  def setSourceName(name: String | Null): Unit = sourceName = name

  /** Process input from a tokenizer */
  def process(tokenizer: Tokenizer): Unit =
    // only the outermost input is checked for groups left open: a file it reads in mid-group is inside that group
    val outermost = tokenSources.isEmpty
    val base      = openGroups.size
    tokenSources.push(TokenizerSource(tokenizer))
    processTokens()
    tokenSources.pop()
    if outermost then checkGroupsClosed(base)

  /** Main processing loop */
  private def processTokens(): Unit =
    while hasMoreTokens do dispatch(nextToken())

  /** Dispatch one token to the handler, attaching the token's source position to any error raised while
    * handling it. Errors from the language layer already carry a position and pass through unchanged.
    *
    * An error that already carries a position was raised by the language layer, which knew where it was, and
    * passes through untouched. One without a position came from the engine — which has no notion of where in
    * a document it is — and is re-raised against the token being handled, which is what puts a line and column
    * on a failure thrown from deep inside the typesetter.
    *
    * Anything that is not a [[io.github.edadma.texish.TexishException]] is a defect in texish rather than in
    * the document, and reporting it as though the author erred sends them hunting through their source for a
    * mistake that is not there. Such a failure is labelled an internal error and keeps the original exception
    * as its cause, so the stack trace that locates the bug survives the formatting.
    */
  private def dispatch(token: Token): Unit =
    try
      // Anything but whitespace makes its source line non-blank, so the line break after it is not a paragraph
      // break. A closing brace is the exception: a line holding only `}` still ends the paragraph, as it always
      // has, because documents close a font or direction group on its own line and then switch back on the next
      // (`}` then `\ltr`) — the paragraph must be broken before that switch, under the settings it was set in.
      token match
        case Token.Space(_, _) | Token.Newline(_) | Token.EOF(_) | Token.EndGroup(_) =>
        case _                                                                       => handler.lineContent()

      token match
        case Token.Text(s, _)            => handler.text(s)
        case t if Token.isLayoutSpace(t) => // the layout of package code: it separated, and sets nothing
        case Token.Space(_, _)           => handler.space()
        case Token.Newline(_)            => handler.newline()
        case Token.BeginGroup(pos)       => handleBeginGroup(pos)
        case Token.EndGroup(pos)         => handleEndGroup(pos)
        case Token.ControlSeq(name, pos) => handleControlSeq(name, pos)
        case Token.Active(c, pos)        => handleActive(c, pos)
        case Token.EOF(_)                => // done
    catch
      case e: TexishException if e.pos != null => throw e
      case e: TexishException =>
        handler.error(Option(e.getMessage).getOrElse(e.toString), Token.pos(token), e)
      case e: RuntimeException =>
        handler.error(s"internal error (${e.getClass.getName}): ${Option(e.getMessage).getOrElse("no message")}",
                      Token.pos(token),
                      e)

  // Open groups seen at dispatch, each with where it opened, so a stray `}` is reported at its own position instead
  // of unbalancing the handler's scope stack (whose eventual underflow would surface much later as a cryptic
  // empty-stack crash), and a `{` never closed is reported where it opened rather than silently swallowing the
  // rest of the input.
  private val openGroups = mutable.Stack[CharReader]()

  private def handleBeginGroup(pos: CharReader): Unit =
    openGroups.push(pos)
    handler.enterScope()

  private def handleEndGroup(pos: CharReader): Unit =
    if openGroups.isEmpty then handler.error("Unmatched '}'", pos)
    openGroups.pop()
    handler.exitScope()

  /** Fail if a group opened in this run of the input is still open at its end, naming where it opened. An open
    * environment is named as such, since its group is the one `\begin` opened. */
  private def checkGroupsClosed(base: Int): Unit =
    if openGroups.size > base then
      val at = openGroups.drop(openGroups.size - base - 1).head // the outermost group left open
      openGroups.clear()
      if envStack.nonEmpty then
        val name = envStack.last
        envStack.clear()
        handler.error(s"\\begin{$name} is never ended: the input ends with its environment still open", at)
      else handler.error("a group opened here with '{' is never closed: the input ends inside it", at)

  private def handleControlSeq(name: String, pos: CharReader): Unit =
    // A user-defined macro (\def) overrides a built-in primitive of the same name, as in TeX — so e.g. a
    // document can redefine \hbox or any other built-in. Only an explicit macro overrides; ordinary
    // variables of the same name do not, so they can't accidentally shadow a primitive.
    val defined = handler.get(name)

    defined match
      case Value.Macro(params, body, _) =>
        expandMacro(name, params, body, pos)
      case _ if primitives.contains(name) =>
        primitives(name).execute(this, pos)
      case Value.Undefined =>
        // Unknown command - pass to handler
        val result = handler.command(name, Seq.empty, pos)
        outputValue(result)
      case mapValue @ Value.Map(entries) =>
        // Check for dotted access like \forloop.index
        if hasMoreTokens then
          peekToken() match
            case Token.Text(s, _) if s.startsWith(".") =>
              nextToken() // consume the text token
              val rest = s.drop(1) // remove the dot
              // Find the field name (up to any non-identifier char)
              val fieldEnd = rest.indexWhere(c => !c.isLetterOrDigit && c != '_')
              val (field, remaining) = if fieldEnd == -1 then (rest, "") else rest.splitAt(fieldEnd)
              entries.get(field) match
                case Some(v) =>
                  outputValue(v)
                  // Output any remaining text after the field
                  if remaining.nonEmpty then handler.text(remaining)
                case None => outputValue(Value.Undefined)
            case _ =>
              outputValue(mapValue)
        else
          outputValue(mapValue)
      case other =>
        // It's a variable - output its value; the recorded title of the current heading is set as a title is
        handler match
          case h: TypesetterHandler if name == "currentlabelname" && h.captureSink == null =>
            setResult(other)
            h.titleText(this, Value.display(other))
          case _ => outputValue(other)

  private def handleActive(c: Char, pos: CharReader): Unit =
    // Check for registered active handler first
    actives.get(c) match
      case Some(active) =>
        active.execute(this, c, pos)
      case None =>
        // Check if there's a macro defined for this active character
        val name = s"active:$c"
        handler.get(name) match
          case Value.Macro(params, body, _) =>
            expandMacro(name, params, body, pos)
          case _ =>
            // ~ is a tie, as in TeX: an interword space where the line may not break
            if c == '~' then handler.tie()
            else handler.text(c.toString)

  private def expandMacro(name: String, params: Vector[MacroParam], body: Vector[Token], pos: CharReader): Unit =
    // Read arguments by name, then substitute control sequences matching param names in the body, and push the
    // expanded tokens as a new source.
    val expandedBody = substituteNamedParams(body, readMacroArgs(params, pos))

    tokenSources.push(TokenListSource(expandedBody))

  /** Read a macro or environment's arguments in declaration order, returning a name → tokens map ready for
    * [[substituteNamedParams]]. A mandatory parameter reads the next braced group or token; an optional parameter
    * reads a following `[…]` if one is present and otherwise expands to its declared default — so a missing optional
    * never consumes input.
    *
    * An optional parameter may also be given by NAME at the call site, in the bare `name:value` form primitives take
    * (`\hbox to:100`): where the first optional parameter falls, a run of `name:value` tokens naming declared optional
    * parameters is read, in any order — `\glossaryentry term:{native code} plural:x {key} {…}`. The value is the rest
    * of the token after the colon, or the following argument when the colon ends the token. A parameter so named is
    * not then read positionally; one not named still takes a following `[…]` or its default. Only a declared name
    * followed directly by a colon is taken, so text that merely contains a colon is left alone.
    */
  def readMacroArgs(params: Vector[MacroParam], pos: CharReader): Map[String, Vector[Token]] =
    val optionalNames = params.collect { case MacroParam(n, ParamKind.Optional(_)) => n }.toSet
    var named         = Option.empty[Map[String, Vector[Token]]]

    def namedOption(tok: Token): Option[(String, String)] = tok match
      case Token.Text(s, _) =>
        val i = s.indexOf(':')
        if i > 0 && optionalNames.contains(s.substring(0, i)) then Some((s.substring(0, i), s.substring(i + 1)))
        else None
      case _ => None

    def readNamed(): Map[String, Vector[Token]] =
      val out = Map.newBuilder[String, Vector[Token]]
      var more = true
      while more do
        val skipped = skipArgumentSpaces(t => namedOption(t).isDefined)
        if hasMoreTokens then
          namedOption(peekToken()) match
            case Some((name, rest)) =>
              val at = Token.pos(nextToken())
              out += name -> (if rest.nonEmpty then Vector(Token.Text(rest, at)) else stripOuterBraces(readArgument(pos)))
            case None =>
              skipped.foreach(nl => pushBack(Vector(nl)))
              more = false
        else more = false
      out.result()

    params.map { p =>
      val tokens = p.kind match
        case ParamKind.Optional(deflt) =>
          if named.isEmpty then named = Some(readNamed())
          named.get.get(p.name) match
            case Some(v) => v
            case None    => readOptionalArg(pos).getOrElse(deflt)
        // A braced argument arrives WITHOUT its outer braces, as in TeX: the braces delimit the argument, they do
        // not scope it. Kept, they turned every substituted body into a group of its own, so a setting made inside
        // the argument was reverted at the argument's closing brace -- before a paragraph the body was still in the
        // middle of had been broken. `\def f body {\vbox{\body}}` then let `\set baselineskip` govern every
        // paragraph of the body but its last. readArgument always returns one balanced group, so stripping the
        // first and last tokens is exact. A macro that wants its argument scoped writes the braces itself.
        // A brace-less argument is one word, and the space after it stays document content: see readContentArgument.
        case ParamKind.Mandatory       => stripOuterBraces(readContentArgument(pos))
        case ParamKind.Star          => readStarFlag(pos)
        case ParamKind.Raw             => Vector(Token.Text(readRawArgument(pos), pos))
      p.name -> tokens
    }.toMap

  /** Read an optional `[…]` argument if one follows, returning its tokens (the content between the brackets) or
    * None when the next token is not an opening `[`. Brackets are ordinary text, so `[` may begin a text run and the
    * closing `]` may sit mid-token; this scans across tokens, splitting text at the brackets and pushing back any
    * tail after `]`. A `]` inside a braced group does not close the argument, so `[{a]b}]` reads `{a]b}`.
    */
  def readOptionalArg(pos: CharReader): Option[Vector[Token]] =
    val skipped = skipArgumentSpaces(startsWith("["))
    peekToken() match
      case Token.Text(s, sp) if s.startsWith("[") =>
        nextToken()
        val out    = Vector.newBuilder[Token]
        var depth  = 0
        var closed = false

        def takeText(str: String, p: CharReader): Unit =
          if depth > 0 then out += Token.Text(str, p)
          else
            val idx = str.indexOf(']')
            if idx < 0 then { if str.nonEmpty then out += Token.Text(str, p) }
            else
              val before = str.substring(0, idx)
              val after  = str.substring(idx + 1)
              if before.nonEmpty then out += Token.Text(before, p)
              if after.nonEmpty then pushBack(Vector(Token.Text(after, p)))
              closed = true

        takeText(s.substring(1), sp)
        while !closed && hasMoreTokens do
          nextToken() match
            case Token.Text(str, p)      => takeText(str, p)
            case t @ Token.BeginGroup(_) => depth += 1; out += t
            case t @ Token.EndGroup(_)   => depth -= 1; out += t
            case Token.EOF(_)            => closed = true
            case other                   => out += other
        Some(out.result())
      case _ =>
        skipped.foreach(nl => pushBack(Vector(nl)))
        None

  /** Read a `\section*`-style star flag: consume a leading `*` if one follows and return `1`, otherwise consume
    * nothing and return `0`. The `*` is ordinary text, so it may sit at the head of a longer text token; the tail
    * after it is pushed back to be read as the next argument. */
  def readStarFlag(pos: CharReader): Vector[Token] =
    val skipped = skipArgumentSpaces(startsWith("*"))
    peekToken() match
      case Token.Text(s, sp) if s.startsWith("*") =>
        nextToken()
        val rest = s.substring(1)
        if rest.nonEmpty then pushBack(Vector(Token.Text(rest, sp)))
        Vector(Token.Text("1", sp))
      case _ =>
        skipped.foreach(nl => pushBack(Vector(nl)))
        Vector(Token.Text("0", pos))

  /** Read a brace-delimited argument verbatim — the literal characters, with no comment, escape, active-char or
    * macro processing. For URL-like arguments that must survive `//` (otherwise a comment) and other specials.
    * Over live input the characters are read directly. Inside a macro expansion (`\figure{\railroad{…}}`) the text
    * was already tokenized, so it is recovered from the source the group was written in — see [[recoverRawGroup]];
    * when it cannot be, this errors rather than returning a corrupted string. */
  def readRawArgument(pos: CharReader): String =
    skipSpaces()
    if !hasMoreTokens then handler.error("Unexpected end of input while reading a verbatim argument", pos)
    tokenSources.top.readRawGroup().orElse(recoverRawGroup()) match
      case Some(s) => s
      case None =>
        handler.error(
          "expected a verbatim {…} argument, written out in the source (it cannot be built by a macro, or follow a // comment on its line)",
          pos,
        )

  /** The verbatim text of a brace group that arrives already tokenized — an argument handed on through a macro
    * parameter or written in a macro body. Every token remembers where it was read, so the characters between the
    * group's braces are read again from that source, counting braces as a live raw read does. The text is taken
    * only if that count closes the group exactly where the group's own closing token was read: a group whose braces
    * were made by a macro, or whose text was cut short when it was first tokenized (by a `//` comment, or an
    * escaped `\}`), has no faithful source, and the tokens are put back. */
  private def recoverRawGroup(): Option[String] =
    peekToken() match
      case open @ Token.BeginGroup(openPos) if openPos != null && !openPos.eoi && openPos.ch == '{' =>
        nextToken()
        val inner = readBalancedGroupWithClose()
        val close = inner.last

        val text  = new StringBuilder
        var r     = openPos.next
        var depth = 1
        while depth > 0 && !r.eoi do
          r.ch match
            case '{' => depth += 1; text += '{'
            case '}' => depth -= 1; if depth > 0 then text += '}'
            case c   => text += c
          if depth > 0 then r = r.next

        val closePos = Token.pos(close)
        val faithful =
          depth == 0 && closePos != null && closePos.line == r.line && closePos.col == r.col &&
            sameTokens(open +: inner, Tokenizer(s"{$text}", activeChars))

        if faithful then Some(text.toString)
        else
          pushBack(open +: inner)
          None
      case _ => None

  /** Whether `tokens` are what `fresh` reads from the source again: the same words, commands, braces and active
    * characters in order, white space counting only as a separator. The text is read again inside its braces, as it
    * was first read, since whether `//` opens a comment depends on a group closing on its line. A macro parameter
    * substituted into a group
    * (`\url{\x}` in a body) leaves different tokens behind than the group's source text reads as, so its source is
    * not the argument. */
  private def sameTokens(tokens: Vector[Token], fresh: Tokenizer): Boolean =
    def shape(ts: Iterator[Token]): Vector[Any] =
      ts.map {
        case Token.Text(s, _)                   => s
        case Token.ControlSeq(n, _)             => ("cs", n)
        case Token.BeginGroup(_)                => "{"
        case Token.EndGroup(_)                  => "}"
        case Token.Active(c, _)                 => ("active", c)
        case Token.Space(_, _) | Token.Newline(_) => " "
        case Token.EOF(_)                       => ""
      }.filter(_ != "")
        .foldLeft(Vector.empty[Any])((acc, t) => if t == " " && acc.lastOption.contains(" ") then acc else acc :+ t)

    val again = Iterator.continually(fresh).takeWhile(!_.atEnd).map(_.next())
    def trimmed(v: Vector[Any]) = v.dropWhile(_ == " ").reverse.dropWhile(_ == " ").reverse
    trimmed(shape(tokens.iterator)) == trimmed(shape(again))

  /** The tokens of a group whose opening brace was just read, through its closing brace, which is kept. */
  private def readBalancedGroupWithClose(): Vector[Token] =
    val tokens = Vector.newBuilder[Token]
    var depth  = 1
    while depth > 0 && hasMoreTokens do
      val t = nextToken()
      t match
        case Token.BeginGroup(_) => depth += 1
        case Token.EndGroup(_)   => depth -= 1
        case Token.EOF(pos)      => handler.error("Unexpected end of input in group", pos)
        case _                   =>
      tokens += t
    if depth > 0 then handler.error("Unexpected end of input in group", null)
    tokens.result()

  /** Read a `\verb`-style inline verbatim argument — the delimiter character, then the literal text up to its
    * next occurrence. Like a raw brace argument, this works only over live top-level input; through a macro the
    * text was already tokenized, so this errors rather than returning corrupted text. */
  def readVerb(pos: CharReader): String =
    tokenSources.top.readVerb() match
      case Some(s) => s
      case None =>
        handler.error("\\verb needs a delimiter and verbatim text on the input directly (not through a macro)", pos)

  /** Read source literally up to the matching `\end{name}` (consuming the sentinel) — the raw body of a verbatim
    * environment. Works only over live top-level input, as the raw reads above do. */
  def readRawUntilEnd(name: String, pos: CharReader): String =
    tokenSources.top.readRawUntilEnd(name) match
      case Some(s) => s
      case None =>
        handler.error(s"\\begin{$name} without a matching \\end{$name} (a verbatim environment cannot come from a macro)", pos)

  /** Read an optional verbatim `[...]` argument (e.g. the `[language]` of `\code`) raw from live input, before a
    * raw brace body. None if there is no `[` next. */
  def readOptionalRawBracket(): Option[String] = tokenSources.top.readOptionalRawBracket()

  /** Read a single macro argument (brace-delimited or single token) */
  def readArgument(pos: CharReader): Vector[Token] =
    skipArgumentSpaces()
    if !hasMoreTokens then
      handler.error("Unexpected end of input while reading argument", pos)

    peekToken() match
      case begin @ Token.BeginGroup(_) =>
        nextToken() // consume {
        // Include the braces so processTokenList will trigger enterScope/exitScope
        Vector(begin) ++ readBalancedGroup() :+ Token.EndGroup(begin.pos)
      case _ =>
        // A VALUE argument: the whitespace after it is consumed, as TeX's primitives take the optional space after
        // a number or keyword — `\font lmroman 10 regular \the\pageno` sets no space before the folio. A content
        // argument (a macro parameter, `\bold`'s text) goes through readContentArgument, which keeps that space.
        val tok = Vector(nextToken())
        skipSpaces()
        tok

  /** Read an argument that is CONTENT — a macro's parameter, or the text of `\bold`, `\mono`, `\textsup` and the
    * like — as TeX reads an undelimited macro argument: a braced group is the whole group, and the whitespace after a
    * brace-less argument is left in place, so `\mono x and` sets a space before "and". A brace-less run of text
    * contributes ONE WORD: the run up to the next space or brace, less any trailing `,` `.` `;` `:` `!` `?` and any
    * closing `)` or `]` the word does not open, which are pushed back to be set normally — `\mono triangles,` sets
    * the comma roman, `\mono x.y` sets all of `x.y`, `\mono f(x),` keeps its own parenthesis. A run that is all
    * punctuation is taken whole. A control sequence or any other token is taken alone.
    *
    * An argument that is a VALUE — a dimension, a name, a number, a style — goes through [[readArgument]], which still
    * discards the whitespace after it, as TeX's primitives take the one optional space after a number or keyword.
    */
  def readContentArgument(pos: CharReader): Vector[Token] =
    skipArgumentSpaces()
    if !hasMoreTokens then handler.error("Unexpected end of input while reading argument", pos)

    peekToken() match
      case Token.BeginGroup(_) => readArgument(pos)
      case Token.Text(s, p) =>
        nextToken()
        val end = Processor.wordEnd(s)
        if end < s.length then pushBack(Vector(Token.Text(s.substring(end), p)))
        Vector(Token.Text(s.substring(0, end), p))
      case _ => Vector(nextToken())

  /** Read a single math script field, the argument of a `^` or `_`: a braced group is the whole group; a
    * control sequence is that one token; a run of text contributes only its first character (its first code
    * point, so an astral symbol's surrogate pair stays whole), the rest pushed back to be read normally — so
    * `x^2y` makes `2` the script and `y` a following atom, as in TeX. */
  def readScriptField(pos: CharReader): Vector[Token] = readMathField(pos, "Expected a superscript or subscript")

  /** Read the argument of a math command that sets it as a sub-formula (`\frac`, `\sqrt`, `\overline`, …) by TeX's
    * rule for a math field — exactly as a script field: a braced group whole, a control sequence alone, and of a
    * run of text only its first character. So `\frac12` is ½ and `\sqrt2x` is √2·x, as in TeX. (The ordinary
    * [[readArgument]] would take the whole run `12` as the numerator and then the token AFTER it — the closing `$`
    * — as the denominator.) */
  def readMathArgument(pos: CharReader): Vector[Token] =
    readMathField(pos, "Unexpected end of input while reading argument")

  private def readMathField(pos: CharReader, missing: String): Vector[Token] =
    skipSpaces()
    if !hasMoreTokens then handler.error(missing, pos)

    peekToken() match
      case Token.BeginGroup(_) => readArgument(pos)
      case Token.Text(s, p) =>
        nextToken()
        val n =
          if Character.isHighSurrogate(s.charAt(0)) && s.length > 1 && Character.isLowSurrogate(s.charAt(1))
          then 2
          else 1
        if s.length > n then tokenSources.push(TokenListSource(Vector(Token.Text(s.substring(n), p))))
        Vector(Token.Text(s.substring(0, n), p))
      case _ => Vector(nextToken())

  /** Push tokens back onto the source stack so the next reads see them first — used after peeking past a
    * delimiter to return the unconsumed remainder of a text run to the stream. */
  def pushBack(tokens: Vector[Token]): Unit =
    if tokens.nonEmpty then tokenSources.push(TokenListSource(tokens))

  /** Collect the tokens of a `\left…\right` body: everything up to the matching `\right`, with nested
    * `\left`/`\right` pairs balanced and passed through verbatim (they are re-processed when the body is laid
    * out). The matching `\right` is consumed, so its delimiter is read next; an end of input before it is an
    * error. */
  def collectDelimitedBody(pos: CharReader): Vector[Token] =
    val tokens = Vector.newBuilder[Token]
    var depth  = 1

    while depth > 0 && hasMoreTokens do
      nextToken() match
        case t @ Token.ControlSeq("left", _)  => depth += 1; tokens += t
        case t @ Token.ControlSeq("right", _) => depth -= 1; if depth > 0 then tokens += t
        case Token.EOF(p)                     => handler.error("\\left without matching \\right", p)
        case t                                => tokens += t

    if depth > 0 then handler.error("\\left without matching \\right", pos)
    tokens.result()

  /** Collect the tokens of a formula whose opening `$` (or `$$`, when `display`) has just been read: everything up to
    * the matching closing delimiter, which is consumed. A `$` inside a braced group belongs to that group (the
    * `\text{… $x$ …}` of a formula) and is passed through. An end of input before the close is an error. */
  def collectMathBody(display: Boolean, pos: CharReader): Vector[Token] =
    val tokens = Vector.newBuilder[Token]
    var depth  = 0
    var done   = false

    while !done && hasMoreTokens do
      nextToken() match
        case t @ Token.BeginGroup(_) => depth += 1; tokens += t
        case t @ Token.EndGroup(_)   => depth -= 1; tokens += t
        case Token.Active('$', p) if depth == 0 =>
          if display then
            peekToken() match
              case Token.Active('$', _) => nextToken()
              case _                    => handler.error("display math should end with $$", p)
          done = true
        case Token.EOF(p) => handler.error(s"${if display then "$$" else "$"} without a matching close", p)
        case t            => tokens += t

    if !done then handler.error(s"${if display then "$$" else "$"} without a matching close", pos)
    tokens.result()

  /** Collect the body of an environment up to its matching `\end{name}`, working at the token level — so it
    * reads from whatever source is current, a live tokenizer or an already-tokenized macro body or argument,
    * unlike the raw character scan a verbatim environment needs. Nested `\begin{name}`/`\end{name}` of the same
    * name are balanced; the closing `\end{name}` is consumed and dropped. A `\begin`/`\end` of any other name
    * passes into the body verbatim, its name re-emitted as a braced group, to be handled when the body is
    * re-processed (so a matrix environment can sit inside an aligned cell). This is what lets the math-array
    * environments compose inside `\left…\right`, inside macros, and inside one another. */
  def collectEnvBody(name: String, pos: CharReader): Vector[Token] =
    val body  = Vector.newBuilder[Token]
    var depth = 1

    def nameGroup(n: String, p: CharReader): Unit =
      body += Token.BeginGroup(p)
      body += Token.Text(n, p)
      body += Token.EndGroup(p)

    while depth > 0 && hasMoreTokens do
      nextToken() match
        case t @ Token.ControlSeq("begin", p) =>
          val inner = readEnvName(this, p)
          if inner == name then depth += 1
          body += t
          nameGroup(inner, p)
        case t @ Token.ControlSeq("end", p) =>
          val inner = readEnvName(this, p)
          if inner == name then
            depth -= 1
            if depth > 0 then { body += t; nameGroup(inner, p) }
          else
            body += t
            nameGroup(inner, p)
        case Token.EOF(p) => handler.error(s"\\begin{$name} without a matching \\end{$name}", p)
        case t            => body += t

    if depth > 0 then handler.error(s"\\begin{$name} without a matching \\end{$name}", pos)
    body.result()

  /** Read tokens until matching } */
  private def readBalancedGroup(): Vector[Token] =
    val tokens = Vector.newBuilder[Token]
    var depth = 1
    while depth > 0 && hasMoreTokens do
      val t = nextToken()
      t match
        case Token.BeginGroup(_) =>
          depth += 1
          tokens += t
        case Token.EndGroup(_) =>
          depth -= 1
          if depth > 0 then tokens += t
        case Token.EOF(pos) =>
          handler.error("Unexpected end of input in group", pos)
        case _ =>
          tokens += t
    tokens.result()

  private[parser] def substituteNamedParams(body: Vector[Token], params: Map[String, Vector[Token]]): Vector[Token] =
    body.flatMap {
      case Token.ControlSeq(name, _) if params.contains(name) =>
        // Replace \paramname with the argument tokens
        params(name)
      case t => Vector(t)
    }

  /** Write a value in document position and make it the current result. Both halves matter: the text is what the
    * document sees, and the result is what an enclosing expression composes with — so `\def total {\subtotal}`
    * yields the number, not the characters it printed. Every value-producing primitive already does exactly this;
    * a bare variable reference is the simplest one of them and follows the same contract.
    */
  private def outputValue(v: Value): Unit =
    setResult(v)
    val s = Value.display(v)
    if s.nonEmpty then handler.valueText(s)

  // Token source management
  def hasMoreTokens: Boolean =
    while tokenSources.nonEmpty && tokenSources.top.atEnd do
      if tokenSources.size > 1 then tokenSources.pop()
      else return false
    tokenSources.nonEmpty && !tokenSources.top.atEnd

  def peekToken(): Token =
    if hasMoreTokens then tokenSources.top.peek
    else Token.EOF(null)

  def nextToken(): Token =
    if hasMoreTokens then
      val source = tokenSources.top
      val token  = source.next()

      source match
        case s: TokenizerSource if s.tokenizer.reportsPosition =>
          val pos = Token.pos(token)

          if pos != null then handler.sourceAt(s.tokenizer.name, pos.line)
        case _ =>

      token
    else Token.EOF(null)

  def skipSpaces(): Unit =
    while hasMoreTokens && (peekToken() match
        case Token.Space(_, _) => true
        case _                 => false
      )
    do nextToken()

  /** Skip what TeX skips before an argument: spaces and at most one line break, with the indentation after it, so a
    * braced argument may sit on the next line. The line break is skipped only when what follows it opens an argument
    * (`opens`): a bare word on the next line is the document's text, not a word argument, so `\font ebgaramond 12`
    * at the end of a line does not take the next line's first word as its style. A blank line is a paragraph break
    * and is never skipped. The line break that was skipped is returned so a caller that ends up not taking an
    * argument can put it back.
    */
  def skipArgumentSpaces(opens: Token => Boolean = isBeginGroup): Option[Token] =
    skipSpaces()
    if !hasMoreTokens then None
    else
      peekToken() match
        case nl @ Token.Newline(_) =>
          nextToken()
          skipSpaces()
          if hasMoreTokens && opens(peekToken()) then Some(nl)
          else
            pushBack(Vector(nl))
            None
        case _ => None

  private def isBeginGroup(tok: Token): Boolean = tok.isInstanceOf[Token.BeginGroup]

  private def startsWith(prefix: String)(tok: Token): Boolean = tok match
    case Token.Text(s, _) => s.startsWith(prefix)
    case _                => false

  /** If the next token is a control sequence or active character bound to a macro, consume it and expand it in
    * place — its arguments read and its body pushed as the next token source — and answer true; otherwise leave the
    * input untouched and answer false. The test is the one dispatch applies, so a `\def` that shadows a primitive
    * expands here too, while a primitive or a variable is left for dispatch.
    */
  def expandNextMacro(): Boolean =
    if !hasMoreTokens then false
    else
      peekToken() match
        case Token.ControlSeq(name, pos) =>
          handler.get(name) match
            case Value.Macro(params, body, _) =>
              nextToken()
              expandMacro(name, params, body, pos)
              true
            case _ => false
        case Token.Active(c, pos) if !actives.contains(c) =>
          handler.get(s"active:$c") match
            case Value.Macro(params, body, _) =>
              nextToken()
              expandMacro(s"active:$c", params, body, pos)
              true
            case _ => false
        case _ => false

  /** Discard the spaces that follow, expanding macros as they are met, as TeX's `\ignorespaces` does: the run ends
    * at the first token that is neither a space nor a macro, which is left in place. A single line break is a space
    * and is discarded; a blank line is a paragraph break and is not, so the line break that begins it is put back.
    */
  def ignoreSpaces(): Unit =
    var done = false
    while !done && hasMoreTokens do
      peekToken() match
        case Token.Space(_, _) => nextToken()
        case nl @ Token.Newline(_) =>
          nextToken()
          skipSpaces()
          peekToken() match
            case Token.Newline(_) =>
              pushBack(Vector(nl))
              done = true
            case _ =>
        case _ => done = !expandNextMacro()

  /** Read optional parameters in the form `name:value`.
    *
    * Reads zero or more `name:value` pairs that appear before regular arguments.
    * Stops when it encounters something that doesn't match the `name:` pattern.
    *
    * Examples:
    *   - `to:100` -> Map("to" -> Value.Num(100))
    *   - `width:50 height:30` -> Map("width" -> Value.Num(50), "height" -> Value.Num(30))
    *   - `to:\hsize` -> Map("to" -> <value of \hsize>)
    *
    * @param pos Position for error reporting
    * @return Map of parameter names to their values
    */
  def readOptionalParams(pos: CharReader): Map[String, Value] =
    val params = scala.collection.mutable.Map[String, Value]()

    @scala.annotation.tailrec
    def loop(): Unit =
      skipSpaces()
      if !hasMoreTokens then return

      peekToken() match
        case Token.Text(s, _) if s.contains(':') =>
          val colonIdx = s.indexOf(':')
          val name = s.substring(0, colonIdx)
          val rest = s.substring(colonIdx + 1)

          // Validate name is an identifier
          if name.nonEmpty && name.head.isLetter && name.forall(c => c.isLetterOrDigit || c == '_') then
            nextToken() // consume the token

            // Get the value
            val value =
              // signs alone after the colon apply to the argument that follows (`to:-\w`), as before a literal
              if isSignRun(rest) then applySigns(rest, evalSignedArgumentExpr(pos), pos)
              else if rest.nonEmpty then
                // Value is in the same token after the colon (e.g., "to:100"), possibly a factor of a length
                applyFactor(Vector(Token.Text(rest, pos)), parseSimpleValue(rest), pos)
              else
                // Value is in the next argument (e.g., "to:" followed by "{...}" or "\var")
                evalSignedArgumentExpr(pos)

            params(name) = value
            loop()
          // else: not a valid name:value pattern, stop

        case Token.Text(s, textPos) if s.nonEmpty && s.head.isLetter && s.forall(c => c.isLetterOrDigit || c == '_') =>
          // Might be `name` followed by `:value` in next token - peek ahead
          // For now, only handle the `name:value` case above
          // Stop here as this looks like a regular argument
          ()

        case _ =>
          // Not a text token, stop looking for optional params
          ()

    loop()
    params.toMap

  /** TeX-style glue continuation: after a dimension argument, consume optional `plus <flex>` and `minus <flex>`
    * keywords from the token stream (`\vskip 12pt plus 2pt minus 1fil`). Returns Glue if either keyword was present,
    * otherwise Dimen of the natural size alone. Spaces skipped while looking for a keyword that isn't there are
    * pushed back so surrounding text is unaffected.
    */
  def readGlueContinuation(natural: Double, pos: CharReader): Value =
    def keyword(kw: String): Boolean =
      val skipped = Vector.newBuilder[Token]
      while hasMoreTokens && peekToken().isInstanceOf[Token.Space] do skipped += nextToken()
      peekToken() match
        case Token.Text(s, _) if s == kw =>
          nextToken()
          true
        case _ =>
          val toRestore = skipped.result()
          if toRestore.nonEmpty then tokenSources.push(TokenListSource(toRestore))
          false

    def flexAmount(kw: String): (Double, Int) =
      skipSpaces()
      nextToken() match
        case Token.Text(s, p) =>
          parseFlex(s, handler.fontUnit)
            .getOrElse(handler.error(s"expected a dimension or fil/fill amount after '$kw', got '$s'", p))
        case _ =>
          handler.error(s"expected a dimension or fil/fill amount after '$kw'", pos)

    val hasPlus                 = keyword("plus")
    val (stretch, stretchOrder) = if hasPlus then flexAmount("plus") else (0.0, 0)
    val hasMinus                = keyword("minus")
    val (shrink, shrinkOrder)   = if hasMinus then flexAmount("minus") else (0.0, 0)

    if hasPlus || hasMinus then Value.Glue(natural, stretch, shrink, stretchOrder, shrinkOrder)
    else Value.Dimen(natural)

  /** Parse a simple value from a string — see `parseScalar`, which both this and [[evalTokens]] go through so
    * that a lone run of characters cannot mean one thing in an optional parameter and another in an argument. */
  private def parseSimpleValue(s: String): Value = parseScalar(s, handler.fontUnit)

  /** Process a list of tokens (used by primitives like \for) */
  def processTokenList(tokens: Vector[Token]): Unit =
    val minDepth = tokenSources.size
    tokenSources.push(TokenListSource(tokens))
    processTokensUntilDepth(minDepth)

  /** Process a list of tokens as [[processTokenList]] does, first running `start` with the list pushed and the
    * depth below it — the floor [[peekTokenAbove]] must not read past, so a primitive that looks ahead into its
    * own body (an alignment looking for `\omit` or `\noalign`) never reads the document after the body. */
  def processTokenListFrom(tokens: Vector[Token])(start: Int => Unit): Unit =
    val minDepth = tokenSources.size
    tokenSources.push(TokenListSource(tokens))
    start(minDepth)
    processTokensUntilDepth(minDepth)

  /** The next token without consuming it, reading no source at or below `floor`: at the end of everything above
    * the floor it answers EOF. A following [[nextToken]] consumes exactly the token this answered. */
  def peekTokenAbove(floor: Int): Token =
    if hasMoreTokensAtDepth(floor) then tokenSources.top.peek else Token.EOF(null)

  /** Expand the next token if it is a macro, as [[expandNextMacro]] does, but only when it lies above `floor`. */
  def expandNextMacroAbove(floor: Int): Boolean =
    hasMoreTokensAtDepth(floor) && expandNextMacro()

  /** Typeset a freshly built source string as part of the current document — re-entrant, so a primitive can
    * synthesize content (a table of contents replaying its entries) and have it processed in place, returning to
    * the enclosing document at the same stack depth. Unlike [[loadModule]] output is not suppressed.
    *
    * `dir`, when given, is the directory of the file the text was first written in: while it is read, [[sourceDir]]
    * answers that directory, exactly as it does for an `\include`d file, so a path in the text (`\codefile`,
    * `\verbatimfile`) resolves as it would have where the text was written. Without it the text belongs to whatever
    * file is reading it now. */
  def processContent(content: String, dir: String | Null = null): Unit =
    val minDepth = tokenSources.size
    tokenSources.push(TokenizerSource(Tokenizer(content, activeChars), dir))
    processTokensUntilDepth(minDepth)

  /** The commands whose result is a value — arithmetic, comparison, string, sequence, map-reading, counter and
    * number-formatting operations, and the conditionals that choose between pieces of text. [[expandToSource]]
    * evaluates these and leaves every other primitive (a font declaration, `\bold`, `\set`, …) written as it is.
    */
  private val valuePrimitives: Set[String] = Set(
    "the", "if", "ifx", "else", "fi", "+", "-", "*", "/", "calc", "round", "=", "<", ">", "<=", ">=", "!=",
    "upcase", "downcase", "trim", "size", "accent", "detokenize", "words", "range", "cat", "head", "tail", "last",
    "mapget", "maphas", "keys", "values", "nth", "slice", "reverse", "put", "append", "prepend", "concat", "join",
    "chunk", "contains", "indexof", "total", "minimum", "maximum", "sort", "sortby", "filter", "transform", "split",
    "replace", "repeat", "startswith", "endswith", "fixed", "ord", "chr", "arabic", "roman", "Roman", "alph", "Alph",
    "fnsymbol", "value",
  )

  /** Expand a run of tokens to source text, as TeX's `\edef` does and LaTeX's `\index` writes its argument: a macro
    * is expanded (its parameters substituted), a variable is replaced by its value and a value-producing command
    * (`\nth`, `\seq`, `\calc`, `\if`, …) by the value it computes, while every other command — font and markup
    * commands such as `\ttfamily` and `\bold` — stays written as its name, its braces and arguments carried over
    * with whatever they contain expanded in turn. The result is source text: what it holds is read again by whatever
    * consumes it, so a character such as `!` that an expansion produces is as live as one written plainly, while an
    * escaped one (`\$`) stays escaped. With `math`, the tokens are a formula's.
    */
  def expandToSource(tokens: Vector[Token], pos: CharReader, math: Boolean = false): String =
    val out        = new StringBuilder
    var afterWord  = false // the last thing written is a command name that a letter would run into

    def emit(s: String): Unit =
      if s.nonEmpty then
        if afterWord && s.head.isLetter then out += ' '
        afterWord = false
        out ++= s

    val savedSuppress = handler.outputSuppressed
    val savedResult   = lastResult
    val minDepth      = tokenSources.size
    tokenSources.push(TokenListSource(tokens))
    handler.suppressOutput(true)

    try
      while tokenSources.size > minDepth && hasMoreTokensAtDepth(minDepth) do
        nextToken() match
          case Token.Text(s, _)            => emit(s)
          case Token.Active(c, _)          => emit(c.toString)
          case Token.Space(_, _) | Token.Newline(_) => emit(" ")
          case Token.BeginGroup(_)         => emit("{")
          case Token.EndGroup(_)           => emit("}")
          case Token.EOF(_)                =>
          case Token.ControlSeq(name, csPos) =>
            def keep(): Unit =
              emit("\\" + name)
              afterWord = name.nonEmpty && name.last.isLetter

            def value(v: Value): Unit = emit(Value.display(v))

            handler.get(name) match
              case Value.Macro(params, body, _) => expandMacro(name, params, body, csPos)
              case Value.Undefined =>
                primitives.get(name) match
                  // in a formula the command is kept: `\{` and `\_` are not the syntax characters they print, and `\ldots`
                  // has a form of its own in math
                  case Some(_: FixedText) if math => keep()
                  case Some(l: FixedText)         => emit(AnchorBox.escape(l.text))
                  case Some(prim) if valuePrimitives(name) =>
                    lastResult = None
                    prim.execute(this, csPos)
                    takeResult.foreach(value)
                  case _ => keep()
              case m: Value.Map =>
                peekTokenAbove(minDepth) match
                  case Token.Text(s, _) if s.startsWith(".") =>
                    nextToken()
                    val rest     = s.drop(1)
                    val fieldEnd = rest.indexWhere(c => !c.isLetterOrDigit && c != '_')
                    val (field, remaining) = if fieldEnd == -1 then (rest, "") else rest.splitAt(fieldEnd)
                    m.entries.get(field).foreach(value)
                    emit(remaining)
                  case _ => value(m)
              case other => value(other)
    finally
      handler.suppressOutput(savedSuppress)
      lastResult = savedResult
      while tokenSources.size > minDepth do tokenSources.pop()

    out.toString

  /** Push a tokenizer onto the source stack (used by \include); `dir` is the directory of the file it reads. */
  def pushTokenizer(tokenizer: Tokenizer, dir: String | Null = null): Unit =
    tokenSources.push(TokenizerSource(tokenizer, dir))

  /** The directory of the FILE whose text is being read right now — the innermost `\include`d file or `\use`d
    * module still on the source stack, else [[currentDir]]. Unlike [[currentDir]] (which `\include` leaves alone, so
    * `\use`, `\image` and `\include` in an included file keep resolving against the document), this follows
    * `\include`; it is what a listing read from a file (`\codefile`) resolves its path against, so a chapter file
    * names its code relative to itself. A macro's tokens count as the file that invokes the macro. */
  def sourceDir: String =
    tokenSources.iterator.collectFirst { case s: TokenizerSource if s.dir != null => s.dir.nn }.getOrElse(currentDir)

  /** The directory of the file currently being processed — the innermost active `\use` module, or the top-level
    * document's directory, or "." if the host set no base. Relative `\use` resolution starts here. */
  def currentDir: String = if dirStack.nonEmpty then dirStack.top else "."

  /** Set the top-level document's directory, so `\use` can resolve packages relative to the document being run.
    * The host (a CLI or GUI) calls this once before processing; default with no call is the current directory. */
  def setBaseDir(dir: String): Unit =
    dirStack.clear()
    dirStack.push(dir)

  /** Record that the module at this canonical (absolute, normalized) path is being loaded. Returns true the first
    * time the path is seen and false afterwards, so `\use` loads each module exactly once. */
  def claimModule(canonical: String): Boolean = loadedModules.add(canonical)

  /** Load a module's source as part of the current document without typesetting it: output is suppressed for the
    * duration, so the file's prose, blank lines and comments emit nothing and only its definitions take effect.
    * The module's own directory is pushed while it runs (for nested relative `\use`), and only the module's tokens
    * are drained — control returns to the enclosing document at the same stack depth. Suppression and the directory
    * stack are restored even if loading raises. */
  def loadModule(content: String, dir: String): Unit =
    val saved       = handler.outputSuppressed
    val savedModule = inModuleLoad
    val savedCode   = codeSyntax
    val minDepth    = tokenSources.size
    dirStack.push(dir)
    tokenSources.push(TokenizerSource(Tokenizer(content, activeChars), dir))
    handler.suppressOutput(true)
    inModuleLoad = true
    codeSyntax = false
    try processTokensUntilDepth(minDepth)
    finally
      handler.suppressOutput(saved)
      inModuleLoad = savedModule
      codeSyntax = savedCode
      dirStack.pop()

  /** True once a module has declared `\codesyntax`, for the rest of that module's load. A macro or environment body
    * captured then is pure code: every run of whitespace in it — a space within a line as much as a line break or a
    * blank line — becomes a layout space, which separates what is on either side but sets nothing. So an
    * `\if {…} \x \else \y \fi` written with ordinary spacing adds no glue beside what it produces, however it is
    * laid out, and a space that is meant to be set is written `\space`. This is the package-code counterpart of
    * LaTeX3's code syntax; a module that sets text from literal words in its bodies leaves it off. */
  var codeSyntax: Boolean = false

  /** Filter a macro/environment body captured while a module is loading, so that the layout of package code —
    * its line breaks and its indentation — never becomes text when the macro later runs inside a paragraph or a
    * box. A line break, together with the trailing spaces of the line before it and the indentation of the line
    * after, becomes one layout space (`Token.layoutSpace`): it still separates what is on either side — the two
    * coordinates of a point written over two lines, two items of a `\seq` — but sets nothing when typeset. Package
    * code can therefore be laid out over as many indented lines as reads well, and a macro called inside a
    * `\centerline` or a running head adds nothing beside what it sets. A line break at the very start or end of the
    * body, with its whitespace, is dropped outright. A blank line (two or more line breaks with only whitespace between) is kept as one paragraph
    * break, so an intentional `\par` inside a body still ends the paragraph. Spaces within a line are untouched —
    * they are the author's. Outside module loading the body is returned unchanged. */
  def moduleBody(body: Vector[Token]): Vector[Token] =
    if !inModuleLoad then body
    else if codeSyntax then codeBody(body)
    else
      def blank(t: Token) = t.isInstanceOf[Token.Newline] || t.isInstanceOf[Token.Space]
      val out = Vector.newBuilder[Token]
      val n   = body.length
      var i   = 0
      while i < n do
        if blank(body(i)) then
          var j        = i
          var newlines = 0
          while j < n && blank(body(j)) do
            if body(j).isInstanceOf[Token.Newline] then newlines += 1
            j += 1
          if newlines >= 2 then out ++= body.slice(i, j).filter(_.isInstanceOf[Token.Newline]).take(2)
          else if newlines == 1 && i > 0 && j < n then out += Token.layoutSpace(Token.pos(body(i)))
          else if newlines == 0 then out ++= body.slice(i, j) // spaces within a line, even at an end: the author's
          i = j
        else
          out += body(i)
          i += 1
      out.result()

  /** A body under `\codesyntax`: every run of whitespace becomes one layout space, and whitespace at either end of
    * the body goes altogether. */
  private def codeBody(body: Vector[Token]): Vector[Token] =
    def blank(t: Token) = t.isInstanceOf[Token.Newline] || t.isInstanceOf[Token.Space]
    val out = Vector.newBuilder[Token]
    val n   = body.length
    var i   = 0
    while i < n do
      if blank(body(i)) then
        var j = i
        while j < n && blank(body(j)) do j += 1
        if i > 0 && j < n then out += Token.layoutSpace(Token.pos(body(i)))
        i = j
      else
        out += body(i)
        i += 1
    out.result()

  /** Process tokens until stack depth reaches minDepth */
  private def processTokensUntilDepth(minDepth: Int): Unit =
    while tokenSources.size > minDepth && hasMoreTokensAtDepth(minDepth) do dispatch(nextToken())

  /** Check if we have more tokens without popping below minDepth */
  private def hasMoreTokensAtDepth(minDepth: Int): Boolean =
    while tokenSources.size > minDepth && tokenSources.top.atEnd do
      tokenSources.pop()
    tokenSources.size > minDepth && !tokenSources.top.atEnd

  /** Set the result value (used by expression-producing primitives) */
  def setResult(v: Value): Unit = lastResult = Some(v)

  /** Forget any result, so what [[takeResult]] answers next is what the code run in between produced. */
  def clearResult(): Unit = lastResult = None

  /** Get and clear the last result, reading "nothing was produced" as Nil. */
  def getResult: Value =
    val r = lastResult
    lastResult = None
    r.getOrElse(Value.Nil)

  /** Get and clear the last result, distinguishing "produced Nil" (`Some(Nil)`) from "produced nothing" (`None`). */
  def takeResult: Option[Value] =
    val r = lastResult
    lastResult = None
    r

  /** Evaluate an argument as an expression and return the result value.
    * This processes the tokens, capturing any result set by primitives.
    */
  def evalArgumentExpr(pos: CharReader): Value =
    evalTokensExpr(stripOuterBraces(readArgument(pos)), pos)

  /** Evaluate an argument that is a title — what a running head, `\nameref`, a contents line or a bookmark repeats
    * from a heading or caption. It differs from any other value in its ties: a `~` in a value is the character, since
    * the value may be a URL, a file name or a barcode's data, but in a title it is the tie the heading set. So a
    * title holding one is run as content and is the text it sets, where a tie is a NO-BREAK SPACE — which is set as
    * a tie again wherever the title is printed. The value is source: `\~` and `\$` stay escaped in it.
    */
  def evalTitleArgument(pos: CharReader): Value =
    val tokens = stripOuterBraces(readArgument(pos))
    val saved  = readingTitle
    readingTitle = true
    try
      if tokens.exists { case Token.Active('~', _) => true; case _ => false } then evalBodyExpr(tokens, pos)
      else evalTokensExpr(tokens, pos)
    finally readingTitle = saved

  /** Whether a title is being read ([[evalTitleArgument]]). It is recorded as source, so a command that stands for a
    * character which is syntax in source — `\$`, `\~`, `\{` — writes it escaped ([[AnchorBox.escape]]). */
  private[parser] var readingTitle: Boolean = false

  /** The text a fixed-text command contributes to a value: its own, or that text as source while a title is read. */
  private[parser] def literalText(l: FixedText): String = if readingTitle then AnchorBox.escape(l.text) else l.text

  /** Evaluate an argument that is a quantity — a dimension, a number or glue — accepting TeX's optional signs
    * before it (TeXbook ch. 24, `<optional signs>`): `\kern-\w` is the negated value of `\w`. A run of `+` and `-`
    * standing alone before the argument applies to it, an odd count of minus signs negating it, so the sign works
    * before a variable or a macro as it always has before a literal (`-3pt` is one token and needs none of this).
    * Inside braces the same holds: `{-\w}` is the negated `\w`. A `\def` macro whose text is a quantity
    * (`\def d {5pt}`) stands for that quantity, as its expansion would in TeX.
    */
  def evalSignedArgumentExpr(pos: CharReader, factor: Boolean = true): Value =
    hasMoreTokens // drops finished sources, so the depth below is that of the source the argument is read from
    val depth = tokenSources.size
    readArgument(pos) match
      case Vector(Token.Text(s, _)) if isSignRun(s) => applySigns(s, evalSignedArgumentExpr(pos, factor), pos)
      case arg =>
        stripOuterBraces(arg) match
          case Token.Text(s, _) +: rest if isSignRun(s) && rest.exists(!_.isInstanceOf[Token.Space]) =>
            applySigns(s, quantity(evalTokensExpr(rest.dropWhile(_.isInstanceOf[Token.Space]), pos)), pos)
          case ts @ Vector(Token.Text(s, _), Token.ControlSeq(_, _)) if factor && numberToken(s) =>
            applyFactor(ts, Value.Num(s.toDouble), pos, depth)
          case ts =>
            val v = quantity(evalTokensExpr(ts, pos))
            if factor then applyFactor(ts, v, pos, depth) else v

  /** The names of the built-in length parameters, which hold their value as a bare number of points. */
  private val lengthParameters = Set(
    "parindent", "hsize", "vsize", "lineskiplimit", "emergencystretch", "hoffset", "voffset", "hangindent",
  )

  /** TeX's `<factor><dimen>` (TeXbook ch. 10): a number written directly before a length — `0.48\hsize`, `.5\wd a`,
    * `-1.5\baselineskip` — is that multiple of the length. The length may be a length parameter, a user length,
    * a glue parameter (its natural width) or a box dimension (`\wd`, `\ht`, `\dp`). It is read from the tokens
    * that follow a factor read as a lone number (`ts`), from the stream when unbraced and from the braces when
    * braced. A number followed by a control sequence that is not a quantity (`2\par`) stays a number; one followed
    * by a number variable (`0.5\pageno`) or by something undefined (`0.5\nosuch`) is an error, since the factor
    * can only have been meant for a length.
    */
  private[parser] def applyFactor(ts: Vector[Token], v: Value, pos: CharReader, depth: Int = tokenSources.size): Value =
    def lengthValue(name: String, csPos: CharReader): Option[Double] =
      handler.get(name) match
        case _ if commandWins(name)          => None
        case Value.Dimen(p)                 => Some(p.toDouble)
        case Value.Glue(n, _, _, _, _)       => Some(n.toDouble)
        case Value.Native(g: io.github.edadma.texish.Glue) => Some(g.naturalSize)
        case Value.Num(n) if lengthParameters(name) => Some(n.toDouble)
        case Value.Num(_) =>
          handler.error(s"a factor needs a length after it, but \\$name is a number, not a length", csPos)
        case Value.Undefined if name == "wd" || name == "ht" || name == "dp" =>
          lastResult = None
          primitives(name).execute(this, csPos)
          takeResult.flatMap(points)
        case Value.Undefined if !primitives.contains(name) =>
          handler.error(s"a factor needs a length after it, but \\$name is not defined", csPos)
        case _ => None
    def scale(f: Double, len: Double): Value = Value.Dimen(f * len)
    v match
      case Value.Num(f) =>
        ts match
          case Vector(Token.Text(s, _)) if numberToken(s) =>
            // The length must follow in the source the number was read from: a number ending a group body or a
            // macro body is just a number, and what comes after that source is not looked at. Spaces skipped
            // while looking are put back when no length follows.
            val skipped = Vector.newBuilder[Token]
            def here = tokenSources.size == depth && !tokenSources.top.atEnd
            while here && tokenSources.top.peek.isInstanceOf[Token.Space] do skipped += tokenSources.top.next()
            var consumed = false
            val result =
              if !here then v
              else
                tokenSources.top.peek match
                  case Token.ControlSeq(name, csPos) if isLengthName(name) =>
                    nextToken()
                    consumed = true
                    lengthValue(name, csPos).fold(v)(len => scale(f.toDouble, len))
                  case Token.ControlSeq(name, csPos) if !commandWins(name) && handler.get(name) == Value.Undefined =>
                    handler.error(s"a factor needs a length after it, but \\$name is not defined", csPos)
                  case Token.ControlSeq(name, csPos) if !commandWins(name) && handler.get(name).isInstanceOf[Value.Num] =>
                    handler.error(s"a factor needs a length after it, but \\$name is a number, not a length", csPos)
                  case _ => v
            val back = skipped.result()
            if back.nonEmpty && !consumed then pushBack(back)
            result
          case Vector(Token.Text(s, _), Token.ControlSeq(name, csPos)) if numberToken(s) && name != "wd" && name != "ht" && name != "dp" =>
            lengthValue(name, csPos).fold(v)(len => scale(f.toDouble, len))
          case _ => v
      case _ => v

  /** Whether a control sequence stands for a length: a length variable of any kind or a box dimension. */
  private def isLengthName(name: String): Boolean =
    !commandWins(name) && (handler.get(name) match
      case _: Value.Dimen | _: Value.Glue => true
      case Value.Native(_: io.github.edadma.texish.Glue) => true
      case Value.Num(_) => lengthParameters(name)
      case Value.Undefined => name == "wd" || name == "ht" || name == "dp"
      case _ => false)

  /** Whether a control sequence is a command rather than a quantity, resolved in the order [[handleControlSeq]]
    * uses: a `\def` macro, then a primitive, each winning over a `\set` variable of the same name. The box
    * dimensions `\wd`, `\ht`, `\dp` are primitives that do mean a length. */
  private def commandWins(name: String): Boolean =
    handler.get(name).isInstanceOf[Value.Macro] ||
      (primitives.contains(name) && !quantityPrimitives(name))

  /** The primitives that are assignments to a length or glue variable of the same name, and so mean that quantity
    * when read: the length and glue parameters and the box dimensions. */
  private val quantityPrimitives: Set[String] = lengthParameters ++ Set(
    "wd", "ht", "dp", "leftskip", "rightskip", "parfillskip", "parskip", "baselineskip", "lineskip", "spaceskip",
    "xspaceskip", "topskip", "abovedisplayskip", "belowdisplayskip",
  )

  private def numberToken(s: String): Boolean = s.matches("[+-]?(\\d+\\.?\\d*|\\.\\d+)")

  /** Text that reads as a dimension or a number — what a macro's body evaluates to — as that quantity. */
  private def quantity(v: Value): Value = v match
    case Value.Text(s) =>
      parseScalar(s, handler.fontUnit) match
        case q @ (_: Value.Dimen | _: Value.Num) => q
        case _                                   => v
    case _ => v

  private def isSignRun(s: String): Boolean = s.nonEmpty && s.forall(c => c == '-' || c == '+')

  /** Apply a run of `+`/`-` signs to a quantity. Anything that is not a quantity cannot take a sign. */
  private def applySigns(signs: String, v: Value, pos: CharReader): Value =
    if signs.count(_ == '-') % 2 == 0 then v
    else
      v match
        case Value.Dimen(p)                  => Value.Dimen(-p)
        case Value.Num(n)                    => Value.Num(-n)
        case Value.Glue(n, st, sh, sto, sho) => Value.Glue(-n, -st, -sh, sto, sho)
        case Value.Native(g: io.github.edadma.texish.Glue) =>
          Value.Native(io.github.edadma.texish.Glue(-g.naturalSize, -g.stretch, -g.shrink, g.stretchOrder, g.shrinkOrder))
        case other => handler.error(s"a sign must come before a dimension, number or glue, not ${Value.display(other)}", pos)

  /** Evaluate an argument for the string functions, where a lone run of literal characters is those characters and
    * not the number they would parse as. `\words{1.e4}` is a move of chess notation, not 10000 — which is what
    * "1.e4" means read as a double — and `\upcase{007}` is "007". Everything else evaluates as usual, so a variable,
    * a nested call and a sequence all still arrive as values; only the one case where a string function was handed
    * the characters themselves is kept as written. This is what makes a verbatim `<name>` argument survive being
    * split, which is the use its own documentation names.
    */
  def evalStringArgument(pos: CharReader): Value =
    stripOuterBraces(readArgument(pos)) match
      case Vector(Token.Text(s, _)) => Value.Text(s)
      case ts                       => evalTokensExpr(ts, pos)

  /** Evaluate an already-extracted token run as an expression — including a primitive applied to its braced
    * arguments (`\*{a}{b}`) and dotted access (`\forloop.index`), which the plain [[evalTokens]] does not. For
    * callers that have split a compound argument into pieces themselves, such as the space-separated coordinates
    * of a picture shape. */
  def evalExpr(tokens: Vector[Token], pos: CharReader): Value =
    evalTokensExpr(tokens, pos)

  /** True when the tokens are a single balanced group wrapping everything — `{ … }` with the opening brace closed
    * only by the final token. (Distinguishes a genuine wrapper from `{a}{b}`, whose first brace closes early.) */
  private def isWrappingGroup(tokens: Vector[Token]): Boolean =
    tokens.length >= 2 && tokens.head.isInstanceOf[Token.BeginGroup] && {
      var depth = 0
      var closedEarly = false
      for (t, i) <- tokens.zipWithIndex do
        t match
          case _: Token.BeginGroup => depth += 1
          case _: Token.EndGroup   => depth -= 1; if depth == 0 && i != tokens.length - 1 then closedEarly = true
          case _                   =>
      depth == 0 && !closedEarly && tokens.last.isInstanceOf[Token.EndGroup]
    }

  private def isBlank(t: Token): Boolean = t.isInstanceOf[Token.Space] || t.isInstanceOf[Token.Newline]

  /** Replace every command that stands for a fixed string — `\textendash`, `\S`, `\&` — and every parameterless
    * macro whose body does, by that text, so a value built from tokens contains the characters the command sets on
    * the page. A name that a variable or a macro with parameters has taken over is left alone. */
  private def inlineLiterals(tokens: Vector[Token], depth: Int = 0): Vector[Token] =
    if !tokens.exists(_.isInstanceOf[Token.ControlSeq]) then tokens
    else
      val out = Vector.newBuilder[Token]
      for t <- tokens do
        t match
          case cs @ Token.ControlSeq(name, csPos) =>
            val replacement: Option[Vector[Token]] =
              handler.get(name) match
                case Value.Macro(params, body, _) if params.isEmpty && depth < 32 =>
                  // only a body that is nothing but text once its literals are in; one that does something is not a value
                  val inlined = inlineLiterals(body, depth + 1)
                  if inlined.exists(_.isInstanceOf[Token.ControlSeq]) then None else Some(inlined)
                case Value.Undefined =>
                  primitives.get(name) match
                    case Some(l: FixedText) => Some(Vector(Token.Text(literalText(l), csPos)))
                    case Some(_)            => None
                    // a name nothing defines is an error in a value as it is in a document
                    case None =>
                      handler.command(name, Seq.empty, csPos) match
                        case Value.Nil | Value.Undefined => Some(Vector.empty)
                        case v                           => Some(Vector(Token.Text(Value.display(v), csPos)))
                case _ => None
            replacement match
              case Some(ts) => out ++= ts
              case None     => out += cs
          case other => out += other
      out.result()

  /** Evaluate a list of tokens as an expression (without outputting to handler) */
  private[parser] def evalTokensExpr(tokens: Vector[Token], pos: CharReader): Value =
    tokens match
      // Empty
      case Vector() => Value.Nil

      // A single wrapping group is the parenthesised expression — evaluate its contents. This makes `{\e.key}`
      // and `{\mapget m {k}}` evaluate as values even when an extra brace layer is introduced by macro parameter
      // substitution (a braced argument carries its braces, so `{\param}` in a body becomes `{{arg}}`).
      case ts if isWrappingGroup(ts) => evalTokensExpr(stripOuterBraces(ts), pos)

      // Simple variable reference
      case Vector(Token.ControlSeq(name, csPos)) =>
        handler.get(name) match
          // A macro overrides a primitive of the same name (as in document position); expand it and evaluate
          // its body as an expression, so a macro that yields a value (e.g. \value over \mapget) composes here.
          case Value.Macro(params, body, _) => evalMacroExpr(params, body, Vector.empty, csPos)
          case Value.Undefined =>
            // Try executing as primitive that sets a result
            primitives.get(name) match
              case Some(l: FixedText) => Value.Text(literalText(l))
              case Some(prim) =>
                lastResult = None
                val savedSuppress = handler.outputSuppressed
                handler.suppressOutput(true)
                try prim.execute(this, csPos)
                finally handler.suppressOutput(savedSuppress)
                takeResult.getOrElse(Value.Undefined)
              case None => Value.Undefined
          case v => v

      // Dotted access: \var.field (field may have trailing chars)
      case Vector(Token.ControlSeq(name, _), Token.Text(dotField, _)) if dotField.startsWith(".") =>
        val rest = dotField.drop(1)
        val fieldEnd = rest.indexWhere(c => !c.isLetterOrDigit && c != '_')
        val field = if fieldEnd == -1 then rest else rest.substring(0, fieldEnd)
        handler.get(name) match
          case Value.Map(entries) => entries.getOrElse(field, Value.Undefined)
          case _ => Value.Undefined

      // A control sequence applied to following arguments — a macro (\value{c}) or a primitive (\range{1}{5}).
      case tokens if tokens.nonEmpty && tokens.head.isInstanceOf[Token.ControlSeq] =>
        val Token.ControlSeq(name, csPos) = tokens.head: @unchecked
        handler.get(name) match
          // A macro overrides a same-named primitive: read its arguments from the remaining tokens, expand, and
          // evaluate the body as an expression so a value-yielding macro composes inside other expressions.
          // A macro with no parameters reads nothing from what follows it, so the tokens after it are more of the
          // value: its text, then theirs, the space after its name included.
          case Value.Macro(params, body, _) if params.isEmpty && tokens.tail.exists(!isBlank(_)) =>
            val rest = tokens.tail
            val tail = rest match
              case Vector(Token.Text(s, _)) => s
              case r                        => Value.display(evalTokensExpr(r, pos))
            Value.Text(Value.display(evalMacroExpr(params, body, Vector.empty, csPos)) + tail)
          case Value.Macro(params, body, _) => evalMacroExpr(params, body, tokens.tail, csPos)
          case _ =>
            primitives.get(name) match
              case Some(_: FixedText) => evalMixedTokens(tokens, pos)
              case Some(prim) =>
                // Run the WHOLE token run as content and take its value, exactly as a macro body is taken.
                // Reading the arguments off a pushed source and calling the primitive once is not enough for a
                // primitive that works by steering the token stream: \if skips to its \else and then leaves the
                // branch it chose for the loop to process, and in expression position there was no loop — so the
                // branch was never run, nothing was printed, and the fallback rendered the original tokens as
                // text. `{\if {0}{yes}\else{no}\fi}` came out as the condition's source followed by BOTH
                // branches.
                evalBodyExpr(tokens, csPos)
              case None =>
                // A variable followed by more tokens is a text interpolation: concatenate the value's display
                // with the rest (`\set y {\x tail}` keeps " tail") instead of silently dropping the tail. A tail
                // of nothing but whitespace is not content — the value passes through with its type intact.
                handler.get(name) match
                  case Value.Undefined => evalMixedTokens(tokens, pos)
                  case v =>
                    if tokens.tail.forall(t => t.isInstanceOf[Token.Space] || t.isInstanceOf[Token.Newline]) then v
                    else evalMixedTokens(tokens, pos)

      case _ =>
        // Simple tokens - just interpret as text/number
        evalMixedTokens(tokens, pos)

  /** A value written as text and commands together — `{p\repeat{.}{3}}`, `{\x-\nth{\s}{2}}`. When every command in
    * it is a literal or a variable, it is read as text by [[evalTokens]], which interpolates the variables and keeps
    * glue specs and colour codes as they are. When a command in it does something — a primitive or a macro — that
    * reading would drop the command and leave its arguments behind as text (`{p\repeat{ab}{2}}` was `pab2`), so the
    * value is run as content instead and is the text it sets, as a macro body's is. */
  private def evalMixedTokens(tokens: Vector[Token], pos: CharReader): Value =
    // A formula is content too: run, it is captured as its source (TypesetterHandler.captureMath). Read as a value
    // instead, a symbol in it that is no primitive — `\pi` — was looked up as a command, outside math, and was an
    // error, so `\section{Area $\pi r^2$}` failed outright. Only a closed formula counts: a lone `$` in a value is a
    // literal character (qrcode's alphanumeric table holds one).
    val dollars = tokens.count { case Token.Active('$', _) => true; case _ => false }
    if dollars > 0 && dollars % 2 == 0 then evalBodyExpr(tokens, pos)
    else
      val inlined = inlineLiterals(tokens)
      val runs = inlined.exists {
        case Token.ControlSeq(name, _) =>
          handler.get(name) match
            case Value.Macro(_, _, _) => true
            case Value.Undefined      => primitives.get(name).exists(!_.isInstanceOf[FixedText])
            case _                    => false
        case _ => false
      }
      if runs then evalBodyExpr(tokens, pos) else evalTokens(inlined, handler)

  /** Expand a macro in expression position: push the remaining tokens so the macro can read its arguments, read
    * them, substitute into the body, then evaluate the expanded body as an expression. The pushed source is
    * tracked by identity and only popped if argument reading left it on top (see the primitive case). */
  private def evalMacroExpr(params: Vector[MacroParam], body: Vector[Token], rest: Vector[Token], pos: CharReader): Value =
    val restSource = if rest.nonEmpty then Some(TokenListSource(rest)) else None
    restSource.foreach(tokenSources.push)
    val args = readMacroArgs(params, pos)
    restSource.foreach(s => if tokenSources.nonEmpty && (tokenSources.top eq s) then tokenSources.pop())
    evalBodyExpr(substituteNamedParams(body, args), pos)

  /** Evaluate a body for its value, where the body may be more than one statement.
    *
    * [[evalTokensExpr]] cannot do this: it runs the *first* statement, discards the tokens after it, and — finding
    * no result — falls back to the body's own source text. So `{\set a {2}\set b {3}\calc{a * b}}` evaluated to
    * the string `a b a * b`, which is why a macro could only return a value when its whole body was a single
    * expression, and why packages that needed more used global variables as return channels.
    *
    * The body is run as ordinary content with its output captured, which is what a macro does in document position
    * anyway, and the value is read back from the two things that run leaves behind:
    *
    *   - the **result** the last value-producing thing in the body set, and
    *   - the **text** the body printed.
    *
    * The result wins when the body printed nothing but the result's own display — `{\calc{\n * 2}}` prints `6` and
    * means the number 6, and `{\seq{a b}}` prints nothing and means the sequence. The printed text wins when the
    * body wrote more than that, because a body like `{Item \the\n}` means its whole sentence and not the number
    * inside it.
    *
    * Ambient suppression is lifted for the run, because the body's text is being *collected*, not written: a
    * capture yields nothing while output is suppressed, and a module loads with output suppressed for the whole
    * file, so `\def usfmfamily {lmroman}` followed by `\font \usfmfamily 10 regular` in the same package read the
    * family as nothing at all. Nothing escapes to the document — it goes to the capture buffer — and an expression
    * evaluated *inside* the body suppresses on its own account, so a comparison on the way still writes no
    * `true`/`false` into what is collected.
    */
  private[parser] def evalBodyExpr(body: Vector[Token], pos: CharReader): Value =
    clearResult()
    val savedSuppress = handler.outputSuppressed
    handler.suppressOutput(false)
    val printed =
      try handler.capture(processTokenList(body))
      finally handler.suppressOutput(savedSuppress)
    takeResult match
      case Some(v) if printed.trim == Value.display(v).trim => v
      case r                                                =>
        if printed.nonEmpty then Value.Text(printed)
        else r.getOrElse(Value.Nil)

  /** Read a control sequence name (for \let, etc.) */
  def readControlSeqName(pos: CharReader): String =
    skipSpaces()
    nextToken() match
      case Token.ControlSeq(name, _) => name
      case other => handler.error(s"Expected control sequence, got ${Token.show(other)}", pos)

  /** Read a simple identifier name (for \def, \set, etc.). A bare word names it; a control
    * sequence names it by its control-sequence name, so the original TeX form `\def\TeX{…}` works
    * as well as `\def TeX{…}`. */
  def readIdentifier(pos: CharReader): String =
    skipSpaces()
    nextToken() match
      case Token.Text(s, _) if s.nonEmpty && s.head.isLetter && s.forall(c => c.isLetterOrDigit || c == '_') => s
      case Token.ControlSeq(name, _) => name
      case other => handler.error(s"Expected identifier, got ${Token.show(other)}", pos)

  /** Read the name a binding is about to create, rejecting one that could never be read back.
    *
    * A control-sequence name is letters only, so `\set count2 {5}` used to succeed and `\count2` then tokenized as
    * `\count` followed by the text `2` — the value was set and unreachable, and what came back was a wrong value
    * rather than an error (`\count2` after `\count` is 3 reads as the string `32`, which then parses as a
    * dimension). Digits stay legal where a name is *spelled out* rather than written as a control sequence — a
    * counter, a register, a map key, a bare identifier inside `\calc` — because those are read back by the same
    * spelling that made them.
    */
  def readBindingName(cmd: String, pos: CharReader): String =
    val name = readIdentifier(pos)
    if name.exists(_.isDigit) then
      handler.error(
        s"\\$cmd: '$name' cannot be a name — a control sequence is letters only, so \\$name would read as " +
          s"\\${name.takeWhile(!_.isDigit)} followed by text",
        pos,
      )
    name

  /** Read tokens until \else or \fi at the current conditional level */
  def skipToElseOrFi(): Boolean =
    var depth = 1
    while depth > 0 && hasMoreTokens do
      nextToken() match
        case Token.ControlSeq("if" | "ifx", _) => depth += 1
        case Token.ControlSeq("else", _) if depth == 1 =>
          skipSpaces() // skip space after \else
          return true
        case Token.ControlSeq("fi", _) =>
          depth -= 1
          if depth == 0 then return false
        case _ => // skip
    false

  def skipToFi(): Unit =
    var depth = 1
    while depth > 0 && hasMoreTokens do
      nextToken() match
        case Token.ControlSeq("if" | "ifx", _) => depth += 1
        case Token.ControlSeq("fi", _)         => depth -= 1
        case _                                  => // skip

object Processor:

  /** Where the word of a brace-less content argument ends in the text run `s`: before its trailing `,` `.` `;` `:`
    * `!` `?`, and before a trailing `)` or `]` that has no opener of its own in the word. A run that is all such
    * punctuation is taken whole, so the answer is never 0 for a non-empty run. See [[Processor.readContentArgument]].
    */
  def wordEnd(s: String): Int =
    def count(c: Char, end: Int): Int =
      var n = 0
      var i = 0
      while i < end do
        if s.charAt(i) == c then n += 1
        i += 1
      n

    def trailing(end: Int): Boolean =
      s.charAt(end - 1) match
        case ',' | '.' | ';' | ':' | '!' | '?' => true
        case ')'                               => count('(', end) < count(')', end)
        case ']'                               => count('[', end) < count(']', end)
        case _                                 => false

    var end = s.length
    while end > 0 && trailing(end) do end -= 1
    if end == 0 then s.length else end

/** Token source abstraction - allows macro expansion to push tokens */
trait TokenSource:
  def peek: Token
  def next(): Token
  def atEnd: Boolean
  // Verbatim reads, available only over live (untokenized) input — see Tokenizer.readRawGroup / readVerb /
  // readRawUntilEnd. A pre-tokenized list cannot offer them: its text was already tokenized, so any // is long gone.
  def readRawGroup(): Option[String] = None
  def readVerb(): Option[String] = None
  def readRawUntilEnd(name: String): Option[String] = None
  def readOptionalRawBracket(): Option[String] = None

/** A tokenizer on the source stack. `dir` is the directory of the file it reads, when it reads one (an `\include`d
  * file, a `\use`d module) — what [[Processor.sourceDir]] answers while its tokens are being read. */
class TokenizerSource(val tokenizer: Tokenizer, val dir: String | Null = null) extends TokenSource:
  def peek: Token = tokenizer.peek
  def next(): Token = tokenizer.next()
  def atEnd: Boolean = tokenizer.atEnd
  override def readRawGroup(): Option[String] = tokenizer.readRawGroup()
  override def readVerb(): Option[String] = tokenizer.readVerb()
  override def readRawUntilEnd(name: String): Option[String] = tokenizer.readRawUntilEnd(name)
  override def readOptionalRawBracket(): Option[String] = tokenizer.readOptionalRawBracket()

class TokenListSource(tokens: Vector[Token]) extends TokenSource:
  private var index = 0
  def peek: Token = if index < tokens.size then tokens(index) else Token.EOF(null)
  def next(): Token =
    if index < tokens.size then
      val t = tokens(index)
      index += 1
      t
    else Token.EOF(null)
  def atEnd: Boolean = index >= tokens.size

/** Base trait for primitive commands */
trait Primitive:
  def execute(proc: Processor, pos: CharReader): Unit

/** Base trait for active character handlers.
  *
  * Active characters are special characters that trigger custom behavior when encountered in input.
  * Register active handlers with Processor.registerActive().
  */
trait Active:
  /** Called when the active character is encountered.
    *
    * @param proc The processor (provides access to handler, token reading, etc.)
    * @param c The active character that was encountered
    * @param pos The source position of the character
    */
  def execute(proc: Processor, c: Char, pos: CharReader): Unit

