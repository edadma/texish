package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader

// ============ STRING FUNCTIONS ============

object AccentPrimitive extends Primitive:
  private val accents =
    Map(
      ("'", "a") -> "á", ("'", "A") -> "Á",
      ("'", "e") -> "é", ("'", "E") -> "É",
      ("'", "i") -> "í", ("'", "I") -> "Í",
      ("'", "o") -> "ó", ("'", "O") -> "Ó",
      ("'", "u") -> "ú", ("'", "U") -> "Ú",
      ("'", "y") -> "ý", ("'", "Y") -> "Ý",
      ("`", "a") -> "à", ("`", "A") -> "À",
      ("`", "e") -> "è", ("`", "E") -> "È",
      ("`", "i") -> "ì", ("`", "I") -> "Ì",
      ("`", "o") -> "ò", ("`", "O") -> "Ò",
      ("`", "u") -> "ù", ("`", "U") -> "Ù",
      ("^", "a") -> "â", ("^", "A") -> "Â",
      ("^", "e") -> "ê", ("^", "E") -> "Ê",
      ("^", "i") -> "î", ("^", "I") -> "Î",
      ("^", "o") -> "ô", ("^", "O") -> "Ô",
      ("^", "u") -> "û", ("^", "U") -> "Û",
      ("\"", "a") -> "ä", ("\"", "A") -> "Ä",
      ("\"", "e") -> "ë", ("\"", "E") -> "Ë",
      ("\"", "i") -> "ï", ("\"", "I") -> "Ï",
      ("\"", "o") -> "ö", ("\"", "O") -> "Ö",
      ("\"", "u") -> "ü", ("\"", "U") -> "Ü",
      ("\"", "y") -> "ÿ", ("\"", "Y") -> "Ÿ",
      ("~", "a") -> "ã", ("~", "A") -> "Ã",
      ("~", "n") -> "ñ", ("~", "N") -> "Ñ",
      ("~", "o") -> "õ", ("~", "O") -> "Õ",
      ("c", "c") -> "ç", ("c", "C") -> "Ç",
    )

  // the accent mark may arrive wrapped in literal quotes (\accent "'" e or \accent '"' e)
  private def unquote(s: String): String =
    if s.length >= 3 && (s.head == '"' && s.last == '"' || s.head == '\'' && s.last == '\'') then s.tail.init
    else s

  // read an argument as literal text: active chars like ~ keep their literal character (\accent {~} n)
  private def literalArg(proc: Processor, pos: CharReader): String =
    stripOuterBraces(proc.readArgument(pos)).map {
      case Token.Text(s, _)   => s
      case Token.Active(c, _) => c.toString
      case Token.Space(s, _)  => s
      case _                  => ""
    }.mkString

  def execute(proc: Processor, pos: CharReader): Unit =
    val accent = unquote(literalArg(proc, pos))
    val base   = literalArg(proc, pos)

    accents get (accent, base) match
      case Some(c) =>
        proc.setResult(Value.Text(c))
        proc.handler.text(c)
      case None => proc.handler.error(s"accented character not found: $accent $base", pos)

// The three case-and-whitespace operations set a result as well as writing their text, like every other string
// function here: without the result they are text-only, and a `\set x {\upcase{ab}}` falls back to the argument's
// own text — which looks like the operation ran and did nothing, since the fallback keeps the case it started in.
private def stringOp(proc: Processor, pos: CharReader, f: String => String): Unit =
  val out = f(Value.display(proc.evalStringArgument(pos)))
  proc.setResult(Value.Text(out))
  proc.handler.text(out)

/** `\detokenize{…}` — the argument's source text, unexpanded: every command stays written as its name, braces stay
  * braces, an active character stays the character. As in TeX, the result is a string — set where it is written,
  * and a value in `\set` or an argument evaluated as one — so markup can be carried somewhere as text and set
  * later, when that text is processed again. A command name followed by a letter keeps a space between them, so
  * the text reads back as the same tokens. An argument passed through a macro parameter arrives already as its
  * tokens, so this works inside a macro body as well as over live input.
  */
object DetokenizePrimitive extends Primitive:
  def source(tokens: Seq[Token]): String =
    val out = new StringBuilder

    for (tok, i) <- tokens.zipWithIndex do
      tok match
        case Token.Text(s, _)       => out ++= s
        case Token.ControlSeq(n, _) =>
          out ++= "\\" ++= n
          val nextIsLetter = tokens.lift(i + 1) match
            case Some(Token.Text(s, _)) => s.nonEmpty && s.head.isLetter
            case _                      => false
          if nextIsLetter && n.nonEmpty && n.last.isLetter then out += ' '
        case Token.BeginGroup(_)    => out += '{'
        case Token.EndGroup(_)      => out += '}'
        case Token.Active(c, _)     => out += c
        case Token.Space(_, _)      => out += ' '
        case Token.Newline(_)       => out += ' '
        case Token.EOF(_)           =>

    out.toString

  def execute(proc: Processor, pos: CharReader): Unit =
    val text = source(stripOuterBraces(proc.readArgument(pos)))
    proc.setResult(Value.Text(text))
    proc.handler.text(text)

/** `\indexterm{…}` — an index entry's source text, expanded: a macro parameter is replaced by what was passed, a
  * macro expands, and a variable or a computed value (`\nth`, `\seq`, `\calc`) becomes what it computes, while font
  * and markup commands stay as written ([[Processor.expandToSource]]). It is what `\index` files, so a term computed
  * inside a macro files under its value and merges with the same term written plainly. The text is makeindex
  * syntax and is read as such afterwards, expansion output included: a `!`, `@` or `|` that an expansion produces
  * separates levels, as it would in the file makeindex reads, and is quoted the same way (`"!`, or inside braces).
  * An entry with nothing in it — written empty, or a term that expands to nothing — is an error.
  */
object IndexTermPrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit =
    val text   = proc.expandToSource(stripOuterBraces(proc.readArgument(pos)), pos).trim
    val levels = io.github.edadma.texish.IndexBuilder.parse(text).levels

    if levels.exists(l => l.key.isEmpty && l.display.isEmpty) then
      proc.handler.error(s"an index term is empty (it expanded to '$text'); an entry needs text before any ! or |", pos)

    proc.setResult(Value.Text(text))
    proc.handler.text(text)

object UpcasePrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit = stringOp(proc, pos, _.toUpperCase)

object DowncasePrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit = stringOp(proc, pos, _.toLowerCase)

object TrimPrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit = stringOp(proc, pos, _.trim)

/** `\size{v}` — how many items a value has: the characters of a string, the elements of a sequence, the entries of
  * a map. A string counts in **code points**, not UTF-16 units, so an emoji or a math alphanumeric is one character
  * — the same unit `\nth`, `\slice`, `\indexof`, `\head`, `\tail`, `\last` and `\for` count in. They have to
  * agree: `\for\i{\range{1}{\size{\s}}}{\nth{\s}{\i}}` is the ordinary way to walk a string by index, and
  * while this counted UTF-16 units that loop ran off the end of any string with an astral character in it.
  */
object SizePrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit =
    val arg = proc.evalStringArgument(pos)
    // Counted the same way every other data primitive indexes, so \size can never disagree with \nth, \slice
    // or \for about how many items a value has.
    val size = itemCount(arg)
    // value (for \if/\set, where output is suppressed) and typeset output (in direct position)
    proc.setResult(Value.Num(size))
    proc.handler.text(size.toString)

/** \words{s} — split a string into the sequence of its whitespace-separated words, with runs of spaces, tabs and
  * newlines all treated as one separator and leading/trailing whitespace dropped. Where \seq splits a token list on
  * its space tokens, \words splits the *characters* of one string — the natural first step for parsing a verbatim
  * argument (a grammar, a formula) captured with a `<name>` raw parameter, whose whitespace lives inside a single
  * text value rather than between tokens. An empty or all-whitespace string yields the empty sequence. */
object WordsPrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit =
    val s     = Value.display(proc.evalStringArgument(pos))
    val words = s.split("\\s+").iterator.filter(_.nonEmpty).map(w => Value.Text(w)).toVector
    proc.setResult(Value.Seq(words))

/** \cat{a}{b} — concatenate two values as text and return the result, for building up strings in the document
  * language (e.g. accumulating an element run while parsing a formula). A general string operation. */
object CatPrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit =
    val a = Value.display(proc.evalStringArgument(pos))
    val b = Value.display(proc.evalStringArgument(pos))
    valueResult(proc, Value.Text(a + b))
