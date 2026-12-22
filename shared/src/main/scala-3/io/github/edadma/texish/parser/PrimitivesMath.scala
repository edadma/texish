package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.texish.*

private[parser] def registerMathPrimitives(proc: Processor, handler: TypesetterHandler): Unit =
  val t = handler.typesetter

  // frac - optional parameters then 2 body args: a fraction numerator over denominator. Math-mode only; the
  // numerator and denominator are each typeset by a nested math mode one style smaller (so an inline fraction
  // sets its parts at script size), then stacked over a rule centred on the math axis. The result enters the
  // list as an Inner atom.
  //
  // The parameters generalise it to every fraction-like stack TeX can build, so that one command covers what
  // plain TeX spreads over \over, \atop, \above and their three \withdelims variants:
  //
  //   rule:<dim>        the bar thickness, 0 for a bar-less stack (\atop); the default is the font's own
  //   left:<delim>      a fence around the stack, sized to it — \binom is left:( right:)
  //   right:<delim>
  //   style:display|text|script|scriptscript    set the fraction at a chosen style rather than inheriting one
  //
  // as in \frac left:( right:) rule:0 {n}{k}, which is \binom.
  //
  // \dfrac, \tfrac, \binom and their d/t forms are the presets of this that come up often enough to deserve
  // names of their own.
  proc.registerPrimitive(
    "frac",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val opts  = proc.readOptionalParams(pos)
            val style = opts.get("style").flatMap(v => fracStyle(Value.display(v))).getOrElse(parent.style)
            val rule  = opts.get("rule").flatMap(points)
            val left  = opts.get("left").flatMap(v => delimiterNamed(Value.display(v)))
            val right = opts.get("right").flatMap(v => delimiterNamed(Value.display(v)))

            val numBox   = handler.mathSubFormula(proc, style.num, proc.readMathArgument(pos))
            val denomBox = handler.mathSubFormula(proc, style.denom, proc.readMathArgument(pos))

            if (numBox ne null) && (denomBox ne null) then
              val frac = parent.makeFractionOf(numBox, denomBox, style, rule)
              val box  = if left.isEmpty && right.isEmpty then frac else parent.makeDelimited(left, frac, right)

              parent.addNode(MathAtom(MathClass.Inner, box))
          case _ => handler.error("\\frac is only allowed in math mode", pos)
    },
  )

  // The amsmath fraction and binomial family - 2 body args each, the numerator and denominator. They differ
  // from \frac only in whether they force a style and whether they draw a rule: \dfrac sets the fraction in
  // display style (taller, full-size parts) and \tfrac in text style, regardless of where they sit, so a
  // fraction in running text can be made big or a fraction in a display kept small. \binom stacks the parts
  // with no rule inside parentheses (a binomial coefficient), and \dbinom/\tbinom force its style likewise.
  // `force` is Some(true) for a display-forced form, Some(false) for text-forced, None to inherit the current
  // style; `bar` draws the fraction rule; an optional fence pair wraps the result.
  def fractionPrimitive(name: String, force: Option[Boolean], bar: Boolean, left: Option[Int], right: Option[Int]): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              val style = force match
                case Some(true)  => MathStyle.Display
                case Some(false) => MathStyle.Text
                case None        => parent.style
              val numTokens   = proc.readMathArgument(pos)
              val denomTokens = proc.readMathArgument(pos)
              val numBox      = handler.mathSubFormula(proc, style.num, numTokens)
              val denomBox    = handler.mathSubFormula(proc, style.denom, denomTokens)

              if (numBox ne null) && (denomBox ne null) then
                val frac = parent.makeFractionAt(numBox, denomBox, style.isDisplay, bar)
                val box  = if left.isEmpty && right.isEmpty then frac else parent.makeDelimited(left, frac, right)
                parent.addNode(MathAtom(MathClass.Inner, box))
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  fractionPrimitive("dfrac", Some(true), bar = true, None, None)
  fractionPrimitive("tfrac", Some(false), bar = true, None, None)
  fractionPrimitive("binom", None, bar = false, Some(0x28), Some(0x29))
  fractionPrimitive("dbinom", Some(true), bar = false, Some(0x28), Some(0x29))
  fractionPrimitive("tbinom", Some(false), bar = false, Some(0x28), Some(0x29))

  // sqrt - an optional [degree] then 1 body arg: a square root, or a higher root when the degree is given
  // (\sqrt[3]{x} is a cube root). Math-mode only; the radicand is typeset by a nested math mode in the cramped
  // current style and the degree, if any, in scriptscript; a surd glyph tall enough to span the radicand is
  // set on the left with a vinculum across the top, the degree tucked into its kink. Enters as an Ord atom.
  proc.registerPrimitive(
    "sqrt",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val degreeTokens = readOptionalDegree(proc)
            val radicand     = handler.mathSubFormula(proc, parent.style.cramp, proc.readMathArgument(pos))
            val degree: Option[Box] = degreeTokens match
              case Some(toks) =>
                handler.mathSubFormula(proc, parent.style.rootDegree, toks) match
                  case b: Box => Some(b)
                  case null   => None
              case None => None

            if radicand ne null then parent.addNode(MathAtom(MathClass.Ord, parent.makeRadical(radicand, degree)))
          case _ => handler.error("\\sqrt is only allowed in math mode", pos)
    },
  )

  // left - opens a stretchy delimited sub-formula. Math-mode only; reads the opening delimiter, collects the
  // body up to the matching \right, reads the closing delimiter, then sizes both fences to span the body about
  // the math axis. Either delimiter may be `.` (drawn as nothing). The whole thing enters the list as an Inner
  // atom, so it gets the spacing of a parenthesized subexpression.
  proc.registerPrimitive(
    "left",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val leftDelim  = readDelimiter(proc, handler, pos)
            val body       = proc.collectDelimitedBody(pos)
            val rightDelim = readDelimiter(proc, handler, pos)
            val inner      = handler.mathSubFormula(proc, parent.style, body)

            if inner ne null then
              parent.addNode(MathAtom(MathClass.Inner, parent.makeDelimited(leftDelim, inner, rightDelim)))
          case _ => handler.error("\\left is only allowed in math mode", pos)
    },
  )

  // right - only meaningful as the close of a \left group, which consumes it directly; standing alone it is an
  // error (an unmatched \right).
  proc.registerPrimitive(
    "right",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit = handler.error("\\right without matching \\left", pos)
    },
  )

  // limits / nolimits - force a large operator's scripts above/below (limits) or to the side. Math-mode only;
  // must follow an operator. Inline math defaults to side-set scripts, so \limits is how a \sum or \prod gets
  // its bounds stacked over and under (and its glyph enlarged) without display mode.
  proc.registerPrimitive(
    "limits",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode => parent.setLimits(true)
          case _                => handler.error("\\limits is only allowed in math mode", pos)
    },
  )
  proc.registerPrimitive(
    "nolimits",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode => parent.setLimits(false)
          case _                => handler.error("\\nolimits is only allowed in math mode", pos)
    },
  )

  // over / atop - infix fraction operators. Math-mode only; everything in the current group before the
  // operator is the numerator and everything after is the denominator, each set one style smaller (script
  // size inline, text size in display), exactly as in plain TeX. \over draws the fraction rule; \atop stacks
  // the operands with no rule. They are scoped by braces — {a+b \over c+d} — because a {…} in math is its own
  // sub-formula; without braces the operator takes the whole formula, as a display \over usually does.
  proc.registerPrimitive(
    "over",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode => parent.setFraction(bar = true)
          case _                => handler.error("\\over is only allowed in math mode", pos)
    },
  )
  proc.registerPrimitive(
    "atop",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode => parent.setFraction(bar = false)
          case _                => handler.error("\\atop is only allowed in math mode", pos)
    },
  )

  // eqno / leqno - 1 body arg: an equation number for the surrounding display, flushed to the right margin of
  // the display line by \eqno and to the left by \leqno. Display-math only; the number is typeset by a nested
  // math mode at text size. As in plain TeX, the material is set in math (so "(3.1)" sets its parentheses and
  // digits as math symbols). Which side a document numbers on is a house style, and it is the reason \leqno
  // exists as its own command rather than an option: it is set once for a whole document, by the macro that
  // wraps the display, not chosen equation by equation.
  for (name, left) <- Seq("eqno" -> false, "leqno" -> true) do
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode if parent.style.isDisplay =>
              // a whole run, not a one-character math field: `\eqno(1)` numbers the display "(1)", standing in for
              // TeX's "the rest of the formula"
              val box = handler.mathSubFormula(proc, MathStyle.Text, proc.readArgument(pos))

              if box ne null then
                parent.eqno = Some(box)
                parent.eqnoLeft = left
            case _ => handler.error(s"\\$name is only allowed in display math", pos)
      },
    )

  // Math accents: each sets an accent glyph over its single argument's nucleus. Math-mode only; the nucleus
  // is typeset by a nested math mode in the cramped current style, then the accent is centred over it. The
  // wide forms (\widehat, \widetilde) grow a horizontal variant to span a multi-character nucleus. Enters as
  // an Ord atom.
  val mathAccents: Map[String, (Int, Boolean)] = Map(
    "hat"      -> (0x0302, false), "widehat"   -> (0x0302, true),
    "tilde"    -> (0x0303, false), "widetilde" -> (0x0303, true),
    "check"    -> (0x030C, false), "breve"     -> (0x0306, false),
    "acute"    -> (0x0301, false), "grave"     -> (0x0300, false),
    "dot"      -> (0x0307, false), "ddot"      -> (0x0308, false),
    "bar"      -> (0x0304, false), "vec"       -> (0x20D7, false),
    "mathring" -> (0x030A, false),
  )

  for (name, (codepoint, wide)) <- mathAccents do
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              val nucleus = handler.mathSubFormula(proc, parent.style.cramp, proc.readMathArgument(pos))

              if nucleus ne null then
                parent.addNode(MathAtom(MathClass.Ord, parent.makeAccent(codepoint, nucleus, wide)))
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  // overline - 1 body arg: a rule across the full width of the argument, the bar of \overline{x + y}. In math the
  // content is typeset by a nested math mode in the cramped current style (nothing rises above the bar) and a
  // default-thickness rule is set over it with a small gap; it enters as an Ord atom. In text it wraps the content
  // in an hbox with a bar over it (an active-low signal name, R/\overline{W}), scaled to the current font: the rule
  // is 0.06 em thick and clears the content's height by 0.1 em. Its companion \underline lives with the other
  // box-wrapping primitives.
  proc.registerPrimitive(
    "overline",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val inner = handler.mathSubFormula(proc, parent.style.cramp, proc.readMathArgument(pos))

            if inner ne null then parent.addNode(MathAtom(MathClass.Ord, parent.makeBar(inner, over = true)))
          case _ =>
            val body = proc.readArgument(pos)
            // horizontal material: in vertical mode it opens a paragraph, as \underline does
            t.leaveVmode
            handler.flushPendingSpace()
            val size = t.currentFont.size
            t.hbox(null)
            proc.processTokenList(body)
            val box = t.mode.exit
            if box ne null then handler.addBox(new OverlineBox(t, box, size * 0.06, size * 0.1))
    },
  )

  // The four style declarations - no argument and no group of their own: each switches the style for the rest of
  // the enclosing sub-formula, the way \bfseries switches weight for the rest of its group. Math-mode only. A {…}
  // in math is its own sub-formula, so the braces are what bound the switch — {\displaystyle …} is the idiom for
  // enlarging one part of a formula, and it is how an inline \sum is made to stack its bounds above and below
  // instead of setting them beside it. Style governs the type size symbols are set at and how scripts are placed;
  // a switch leaves the atoms already collected as they were set and governs everything after it.
  val mathStyles: Map[String, MathSize] = Map(
    "displaystyle"      -> MathSize.Display,
    "textstyle"         -> MathSize.Text,
    "scriptstyle"       -> MathSize.Script,
    "scriptscriptstyle" -> MathSize.ScriptScript,
  )

  for (name, size) <- mathStyles do
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode => parent.setStyle(parent.style.atSize(size))
            case _                => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  // fence - optional size: and class: parameters, then 1 delimiter arg: a fence at a size the author chooses
  // rather than one sized to what it encloses, as in \fence size:2 {(}. Math-mode only. \left/\right grow their
  // fences to cover the formula between them, which is the right rule when there is a formula between them; a
  // fence standing on its own — an opening bracket whose partner is a line away, the bar of a set-builder, a
  // divider in a piecewise definition — has nothing to take its size from, so it is asked for instead. size:0 is
  // the plain glyph and each step climbs to the font's next precomposed variant, stopping at the largest it
  // supplies; the default is size:1. The atom class follows the delimiter (an opener, a closer, or a relation for
  // a symmetric one like |), which class: overrides for the rare fence used against its usual sense.
  proc.registerPrimitive(
    "fence",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val opts  = proc.readOptionalParams(pos)
            val size  = opts.get("size").flatMap(Value.number).map(_.toInt).getOrElse(1)
            val delim = readBracedDelimiter(proc, handler, pos)

            delim.foreach { cp =>
              val cls = opts.get("class").flatMap(v => fenceClass(Value.display(v))).getOrElse(MathDelimiters.classOf(cp))

              parent.addNode(MathAtom(cls, parent.makeFenceAt(cp, size)))
            }
          case _ => handler.error("\\fence is only allowed in math mode", pos)
    },
  )

  // big, Big, bigg, Bigg and their l/r/m forms - 1 delimiter: a fence at one of plain TeX's four fixed sizes,
  // \bigl( … \bigr). The delimiter follows bare, as after \left (or braced, \bigl{\langle}); `.` draws nothing. The
  // suffix gives the atom class as in plain TeX: l an opener, r a closer, m a relation, and none an ordinary atom
  // — so \bigm| sets with a relation's space either side and \big/ sits close, as a slash should.
  for (name, step) <- Seq("big" -> 1, "Big" -> 2, "bigg" -> 3, "Bigg" -> 4); (suffix, cls) <- Seq(
      ""  -> MathClass.Ord,
      "l" -> MathClass.Open,
      "r" -> MathClass.Close,
      "m" -> MathClass.Rel,
    )
  do
    proc.registerPrimitive(
      name + suffix,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              proc.skipSpaces()
              val delim = proc.peekToken() match
                case Token.BeginGroup(_) => readBracedDelimiter(proc, handler, pos)
                case _                   => readDelimiter(proc, handler, pos)

              delim.foreach(cp => parent.addNode(MathAtom(cls, parent.makeBigDelimiter(cp, step))))
            case _ => handler.error(s"\\$name$suffix is only allowed in math mode", pos)
      },
    )

  // overbrace / underbrace - 1 body arg: a horizontal brace spanning the whole argument, above it or below it.
  // Math-mode only; the content is typeset by a nested math mode in the current style and the brace is grown
  // along the font's horizontal variants until it spans the content. The result is an Op atom with its limits
  // set, so a script attached to it rides centred above the brace rather than beside it — \overbrace{a+b}^{n}
  // labels the brace with n, which is the whole point of the construct.
  for (name, over) <- Seq("overbrace" -> true, "underbrace" -> false) do
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              val inner = handler.mathSubFormula(proc, parent.style, proc.readMathArgument(pos))

              if inner ne null then
                parent.addNode(MathAtom(MathClass.Op, parent.makeBrace(inner, over), limits = Some(true)))
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  // vcenter - 1 body arg: the argument set as a vertical box and centred on the math axis, rather than sitting on
  // the baseline. Math-mode only. The axis is the line a fraction bar and a fence centre on, so a stack of lines
  // set beside a formula — a brace-and-cases layout built by hand, a small table of conditions — reads level with
  // the formula only if it is centred there too. Enters as an Ord atom.
  proc.registerPrimitive(
    "vcenter",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            buildBox(proc, t, vertical = true, top = false, pos) match
              case b: Box => parent.addNode(MathAtom(MathClass.Ord, parent.makeVcentered(b)))
              case null   =>
          case _ => handler.error("\\vcenter is only allowed in math mode", pos)
    },
  )

  // text - 1 body arg: a run of ordinary text set inside a formula. Math-mode only; the argument is typeset
  // through the normal text path (the string seam, in the surrounding body font) into a horizontal box, which
  // enters the math list as an Ord atom. This is how words appear in a formula upright — \text{E}[X], the
  // "for" in a piecewise definition — without the letters being mistaken for italic variables.
  proc.registerPrimitive(
    "text",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            buildBox(proc, t, vertical = false, top = false, pos) match
              case b: Box => parent.add(b)
              case null   =>
          case _ => handler.error("\\text is only allowed in math mode", pos)
    },
  )

  // mathcal - 1 body arg: its letters set in the calligraphic (script) alphabet, as \mathcal{N} sets a script
  // N. Math-mode only; each letter is remapped to its Mathematical Script codepoint and added as an Ord atom,
  // so the whole run gets ordinary inter-atom spacing. A non-letter in the argument falls back to its usual
  // math classification.
  proc.registerPrimitive(
    "mathcal",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            for tok <- stripOuterBraces(proc.readArgument(pos)) do
              tok match
                case Token.Text(s, _) =>
                  for ch <- s do
                    MathSymbols.mathcalNode(parent.mathFont, ch.toInt) match
                      case Some(node) => parent.addNode(node)
                      case None       => parent.addChar(ch.toInt)
                case _ =>
          case _ => handler.error("\\mathcal is only allowed in math mode", pos)
    },
  )

  // Math alphabets - 1 body arg each: its letters set in one of the Mathematical Alphanumeric alphabets, as
  // \mathbf{x} sets a bold x and \mathbb{R} the blackboard-bold ℝ. Math-mode only; this is the same mechanism
  // as \mathcal generalized over the alphabet — each letter is remapped to its codepoint in the matching block
  // and added as an Ord atom, so the run gets ordinary inter-atom spacing. A character the alphabet has no form
  // for (a digit in an alphabet without digit shapes, a symbol) falls back to its usual math classification.
  def alphabetPrimitive(name: String, alphabet: MathAlphabet): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              for tok <- stripOuterBraces(proc.readArgument(pos)) do
                tok match
                  case Token.Text(s, _) =>
                    for ch <- s do
                      MathSymbols.alphabetNode(parent.mathFont, alphabet, ch.toInt) match
                        case Some(node) => parent.addNode(node)
                        case None       => parent.addChar(ch.toInt)
                  case _ =>
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  alphabetPrimitive("mathbf", MathAlphabet.Bold)
  alphabetPrimitive("mathit", MathAlphabet.Italic)
  alphabetPrimitive("mathrm", MathAlphabet.Roman)
  alphabetPrimitive("mathsf", MathAlphabet.SansSerif)
  alphabetPrimitive("mathtt", MathAlphabet.Typewriter)
  alphabetPrimitive("mathbb", MathAlphabet.BlackboardBold)
  alphabetPrimitive("mathfrak", MathAlphabet.Fraktur)

  // matrix and its bracketed forms - 1 body arg: a grid of math cells, & between columns and \cr (or \\)
  // between rows. Math-mode only; each cell is typeset by a nested math mode in the array's cell style (text
  // style, so a matrix in a display does not enlarge its entries), the cells are aligned into columns and
  // baseline-spaced rows centred on the math axis, and \pmatrix/\bmatrix wrap the array in stretchy
  // fences sized to span it. (\cases, whose second column is text, is its own primitive below.) Enters as an Inner
  // atom, so a matrix gets the spacing of a parenthesised subexpression.
  def matrixPrimitive(left: Option[Int], right: Option[Int], leftAlign: Boolean): Primitive =
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val body = stripOuterBraces(proc.readArgument(pos))
            val rows = splitMatrixBody(body).map(_.map { cellTokens =>
              handler.mathSubFormula(proc, parent.cellStyle, cellTokens) match
                case b: Box => b
                case null   => HBox(Vector.empty)
            })
            val array = parent.makeMatrix(rows, leftAlign)
            val box   = if left.isEmpty && right.isEmpty then array else parent.makeDelimited(left, array, right)

            parent.addNode(MathAtom(MathClass.Inner, box))
          case _ => handler.error("\\matrix is only allowed in math mode", pos)
    }

  proc.registerPrimitive("matrix", matrixPrimitive(None, None, leftAlign = false))
  proc.registerPrimitive("pmatrix", matrixPrimitive(Some(0x28), Some(0x29), leftAlign = false))
  proc.registerPrimitive("bmatrix", matrixPrimitive(Some(0x5B), Some(0x5D), leftAlign = false))
  // cases - 1 body arg: plain TeX's \cases, a left brace over rows of `value & condition`. The FIRST column is
  // math (flush left, in the array's cell style); the SECOND is TEXT — roman, flush left, a quad from the first —
  // in which `$…$` opens inline math as usual, as plain TeX's template `$#\hfil$&\quad#\hfil` has it:
  // `\cases{ a & if $b = 0$, \cr \gcd(b, a \bmod b) & otherwise. }`. A third or later column is text as well.
  // (\begin{cases} is amsmath's form instead: both columns math, words in \text{…}; see mathArrayEnvs.)
  proc.registerPrimitive(
    "cases",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val body = stripOuterBraces(proc.readArgument(pos))
            val rows = splitMatrixBody(body).map(_.zipWithIndex.map { (cellTokens, col) =>
              val cell =
                if col == 0 then handler.mathSubFormula(proc, parent.cellStyle, cellTokens)
                else textCell(proc, t, handler, cellTokens)
              cell match
                case b: Box => b
                case null   => HBox(Vector.empty)
            })
            val array = parent.makeCases(rows, t.currentFont.size) // \quad: one em of the text font
            parent.addNode(MathAtom(MathClass.Inner, parent.makeDelimited(Some(0x7B), array, None)))
          case _ => handler.error("\\cases is only allowed in math mode", pos)
    },
  )
  proc.registerPrimitive("vmatrix", matrixPrimitive(Some(0x7C), Some(0x7C), leftAlign = false))   // | … |
  proc.registerPrimitive("Vmatrix", matrixPrimitive(Some(0x2016), Some(0x2016), leftAlign = false)) // ‖ … ‖
  proc.registerPrimitive("Bmatrix", matrixPrimitive(Some(0x7B), Some(0x7D), leftAlign = false))   // { … }

  // overset / underset - 2 body args, an annotation and a base: the annotation set small (script style) above
  // (overset) or below (underset) the base, centred on it, as \overset{*}{=} sets a star over an equals or
  // \underset{n\to\infty}{\lim} writes a bound under a name. Math-mode only; the two parts are typeset by nested
  // math modes (the base in the current style, the annotation one step smaller) and stacked by the same limits
  // box a large operator uses for its bounds. Enters as an Ord atom.
  def overUnderPrimitive(name: String, over: Boolean): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              val annotation = handler.mathSubFormula(proc, parent.style.sup, proc.readMathArgument(pos))
              val base       = handler.mathSubFormula(proc, parent.style, proc.readMathArgument(pos))

              if (annotation ne null) && (base ne null) then
                val stacked =
                  if over then new LimitsBox(t, base, Some(annotation), None, parent.mathFont.limitParams)
                  else new LimitsBox(t, base, None, Some(annotation), parent.mathFont.limitParams)
                parent.addNode(MathAtom(MathClass.Ord, stacked))
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  overUnderPrimitive("overset", over = true)
  overUnderPrimitive("underset", over = false)

  // substack - 1 body arg: a stack of lines separated by \\, set small and centred, for a multi-line subscript
  // or superscript such as \sum_{\substack{0 \le i \le n \\ i \ne j}}. Math-mode only; each line is typeset by a
  // nested math mode in the current style (already script size when this sits in a subscript) and the lines are
  // stacked as a tight, single-column centred array. Enters as an Ord atom.
  proc.registerPrimitive(
    "substack",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val body = stripOuterBraces(proc.readArgument(pos))
            val rows = splitMatrixBody(body).map(_.map { cellTokens =>
              handler.mathSubFormula(proc, parent.style, cellTokens) match
                case b: Box => b
                case null   => HBox(Vector.empty)
            })
            parent.addNode(MathAtom(MathClass.Ord, parent.makeArray(rows, MathArrayAlign.Center, tight = true)))
          case _ => handler.error("\\substack is only allowed in math mode", pos)
    },
  )

  // boxed - 1 body arg: a formula drawn inside a rectangular frame, as \boxed{x = y} rings a result. Math-mode
  // only; the body is typeset by a nested math mode in the current style and wrapped in a framed box padded by
  // \fboxsep and ruled \fboxrule thick (the same defaults \fbox uses). Enters as an Ord atom.
  proc.registerPrimitive(
    "boxed",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val inner = handler.mathSubFormula(proc, parent.style, proc.readMathArgument(pos))

            if inner ne null then
              parent.addNode(MathAtom(MathClass.Ord, new FrameBox(inner, 3.0, 0.4, t.currentColor, null)))
          case _ => handler.error("\\boxed is only allowed in math mode", pos)
    },
  )

  // operatorname - 1 body arg: a custom upright multi-letter operator, as \operatorname{argmax} sets argmax in
  // roman like the built-in \sin or \log. Math-mode only; the argument's letters are set upright through the
  // math font (not italicised as variables would be) into a single Op-class atom, so the name gets the
  // inter-atom spacing of an operator. Its scripts are set to the side, like the log-like \sin and \arccos, not
  // stacked above and below — \operatorname is LaTeX's \mathop…\nolimits.
  proc.registerPrimitive(
    "operatorname",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val text = stripOuterBraces(proc.readArgument(pos)).collect { case Token.Text(s, _) => s }.mkString
            val glyphs = text.iterator.filterNot(_.isWhitespace).map(ch => parent.mathFont.glyphBox(ch.toInt)).toVector
            parent.addNode(MathAtom(MathClass.Op, HBox(glyphs), limits = Some(false)))
          case _ => handler.error("\\operatorname is only allowed in math mode", pos)
    },
  )

  // The math-class forcing commands - 1 body arg each: typeset the argument as a sub-formula and enter it into
  // the list as a single atom of the named class, so it takes that class's inter-atom spacing regardless of what
  // it contains. \mathbin{\operatorname{mod}} makes a binary "mod" (medium space on either side); \mathrel makes
  // a relation; \mathopen/\mathclose make fences; and so on across TeX's eight classes. Math-mode only.
  def mathClassPrimitive(name: String, cls: MathClass): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              val box = handler.mathSubFormula(proc, parent.style, proc.readMathArgument(pos))

              if box ne null then parent.addNode(MathAtom(cls, box))
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  // A math space of `mu` math units, the unit \, \; \quad and the inter-atom spacing are all measured in
  // (18mu = 1em, scaled to the current math size).
  def mathSpace(parent: MathMode, mu: Double): MathSpace = MathSpace(Glue(mu / 18.0 * parent.mathFont.size))

  // The parenthesised modular forms - 1 body arg each. TeX writes a congruence's modulus set off from the
  // formula by a quad of space: \pmod{m} closes it off as "(mod m)", \mod{m} drops the parentheses and \pod{m}
  // drops the word, leaving the bare "(m)". The argument is typeset as a sub-formula, so the modulus may be any
  // expression. Math-mode only.
  def modulusPrimitive(name: String, word: Boolean, parens: Boolean): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              val box = handler.mathSubFormula(proc, parent.style, proc.readMathArgument(pos))

              if box ne null then
                val mf = parent.mathFont

                parent.addNode(mathSpace(parent, 18.0)) // \quad, setting the modulus off from the formula
                if parens then parent.addNode(MathAtom(MathClass.Open, mf.glyphBox('('.toInt)))
                if word then
                  parent.addNode(MathAtom(MathClass.Op, HBox("mod".map(ch => mf.glyphBox(ch.toInt)).toVector),
                                          limits = Some(false)))
                  parent.addNode(mathSpace(parent, 3.0)) // \, between the word and the modulus
                parent.addNode(MathAtom(MathClass.Ord, box))
                if parens then parent.addNode(MathAtom(MathClass.Close, mf.glyphBox(')'.toInt)))
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  modulusPrimitive("pmod", word = true, parens = true)
  modulusPrimitive("mod", word = true, parens = false)
  modulusPrimitive("pod", word = false, parens = true)

  // The implication arrows of a proof - no args: a heavy arrow with a thick space on either side, so it reads
  // as a connective between whole statements rather than as a symbol inside one. A Rel atom already earns
  // thickspace from the inter-atom spacing; these add another, which is what sets a connective apart from an
  // ordinary relation like = in the same formula. Math-mode only.
  def implicationPrimitive(name: String, symbol: String): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              // The arrow is an ordinary math symbol; going through commandNode keeps one definition of it.
              MathSymbols.commandNode(parent.mathFont, symbol) match
                case Some(arrow) =>
                  parent.addNode(mathSpace(parent, 5.0)) // \;
                  parent.addNode(arrow)
                  parent.addNode(mathSpace(parent, 5.0))
                case None => handler.error(s"\\$name: no math symbol '$symbol'", pos)
            case _ => handler.error(s"\\$name is only allowed in math mode", pos)
      },
    )

  implicationPrimitive("implies", "Rightarrow")
  implicationPrimitive("impliedby", "Leftarrow")
  implicationPrimitive("iff", "Leftrightarrow")

  mathClassPrimitive("mathord", MathClass.Ord)
  mathClassPrimitive("mathop", MathClass.Op)
  mathClassPrimitive("mathbin", MathClass.Bin)
  mathClassPrimitive("mathrel", MathClass.Rel)
  mathClassPrimitive("mathopen", MathClass.Open)
  mathClassPrimitive("mathclose", MathClass.Close)
  mathClassPrimitive("mathpunct", MathClass.Punct)
  mathClassPrimitive("mathinner", MathClass.Inner)

  // noalign - 1 body arg (no scoping - it's inline content in table)
  proc.registerPrimitive(
    "noalign",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val body = proc.readArgument(pos)
        t.op("noalign-begin")
        proc.processTokenList(body)
        t.op("noalign-end")
    },
  )

  // omit - 0 args: at the start of a cell, drop that cell's column template (it is set with no \hfil etc.),
  // as in TeX. Only meaningful inside a row.
  proc.registerPrimitive("omit", SimplePrimitive(() => t.op("omit")))

  // halign - 1 body arg: a template line, then rows. The body's braces are a group, as in TeX; each cell is a
  // group of its own inside it. Its rows are lines of the vertical list, so — like \hrule, and as in TeX, where
  // \halign is a vertical command — met inside a paragraph it ends the paragraph first.
  proc.registerPrimitive(
    "halign",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val body = stripOuterBraces(proc.readArgument(pos))
        t.paragraph()
        runAlignment(proc, t, body)
    },
  )

  // tabular - a LaTeX-style table written with a column spec instead of a hand-rolled \halign template. The spec
  // uses l, c, and r for left/centre/right columns and | for a vertical rule; in the body, rows are separated by
  // \\, a rule across the table is \hline, and the booktabs rules \toprule, \midrule and \bottomrule are a heavier
  // or lighter rule with a little space around it. It lowers to \halign: the spec becomes the template line, each
  // \\ becomes \cr, and each rule a \noalign.
  //
  // As in LaTeX the table is one box set in horizontal mode: between paragraphs it begins one (so \centering
  // centres it and \noindent sets it flush), and inside a paragraph it sits on the line, centred on the math axis
  // by default (pos:t hangs it from its first row, pos:b stands it on its last). Every column is padded by the
  // tabcolsep glue on both sides, a | rule standing between the paddings, and every row carries a strut of the
  // surrounding baselineskip with no interline glue between rows, so rows are evenly spaced and vertical rules run
  // unbroken from row to row.
  proc.registerPrimitive(
    "tabular",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts = proc.readOptionalParams(pos)
        val spec = stripOuterBraces(proc.readArgument(pos)).collect { case Token.Text(s, _) => s }.mkString
        val body = stripOuterBraces(proc.readArgument(pos))
        val vpos = opts.get("pos").map(Value.display(_).trim).getOrElse("c")
        if vpos != "t" && vpos != "c" && vpos != "b" then handler.error(s"\\tabular pos: is t, c or b, not '$vpos'", pos)

        val strut = t.strut
        val size  = t.currentFont.size
        val axis  = size * 0.25 // the math axis of a Computer Modern face, a quarter of the em above the baseline

        t.leaveVmode
        if vpos == "t" then t.vtop() else t.vbox()
        t.enter()
        // rows abut: the struts space them, so a \vrule in one row meets the rule in the next
        t.set("baselineskip", Glue(0))
        t.set("lineskip", Glue(0))
        t.set("lineskiplimit", 0.0)
        runAlignment(
          proc,
          t,
          tabularPreamble(proc, spec, pos) ++ (Token.ControlSeq("cr", pos) +: tabularBody(proc, body, size)),
          strut.ascent,
          strut.descent,
        )
        t.exit()

        t.mode.exit match
          case b: Box => t.add(if vpos == "c" then new AxisCenteredBox(b, axis) else b)
          case null   =>
    },
  )

/** Set an alignment from its body, without the braces: the template line up to the first `\cr` at brace level
  * zero, then the rows. The templates are kept as tokens — split at `&` into columns and at `#` into the u-part and
  * v-part — and set around each entry inside the cell's own group by [[HAlignMode]]. Blanks at the start of a
  * template are dropped, as TeX drops them. The whole body is set in a group, as TeX sets it. */
private[parser] def runAlignment(
    proc: Processor,
    t: Typesetter,
    body: Vector[Token],
    strutHeight: Double = 0,
    strutDepth: Double = 0,
): Unit =
  var depth = 0
  val crAt = body.indexWhere {
    case Token.BeginGroup(_)       => depth += 1; false
    case Token.EndGroup(_)         => depth -= 1; false
    case Token.ControlSeq("cr", _) => depth == 0
    case _                         => false
  }
  val (preamble, rows) = if crAt < 0 then (body, Vector.empty) else (body.take(crAt), body.drop(crAt + 1))

  val columns = Vector.newBuilder[Vector[Token]]
  var column  = Vector.newBuilder[Token]
  depth = 0
  for tok <- preamble do
    tok match
      case Token.BeginGroup(_)               => depth += 1; column += tok
      case Token.EndGroup(_)                 => depth -= 1; column += tok
      case Token.Active('&', _) if depth == 0 => columns += column.result(); column = Vector.newBuilder[Token]
      case _                                 => column += tok
  columns += column.result()

  val templates = columns.result().map { col =>
    col.count { case Token.Active('#', _) => true; case _ => false } match
      case 0 => throw TexishException("missing # in column format")
      case 1 =>
        val at = col.indexWhere { case Token.Active('#', _) => true; case _ => false }
        val u  = col.take(at).dropWhile { case Token.Space(_, _) | Token.Newline(_) => true; case _ => false }
        HAlignMode.Template(u, col.drop(at + 1))
      case _ => throw TexishException("only one # in column format")
  }

  t.enter()
  proc.processTokenListFrom(rows)(floor => t.halign(proc, templates, floor, strutHeight, strutDepth).startRow())
  t.done()
  t.exit()

/** Translate a `\tabular` column spec (l/c/r columns, | rules) into an \halign template line. Each column letter
  * becomes a `#` placeholder with the alignment glue TeX uses — l = `#\hfil`, r = `\hfil#`, c = `\hfil#\hfil` — and
  * a `|` becomes a `\vrule` glued to the front of the following column (or, when it is the last character, to the
  * back of the final column). Each column is padded on both sides by `\hskip\tabcolsep`, inside any rule, as LaTeX
  * pads it. Columns are separated by the alignment-active `&`. */
private def tabularPreamble(proc: Processor, spec: String, pos: CharReader): Vector[Token] =
  val hfil = Token.ControlSeq("hfil", pos)
  val hash = Token.Active('#', pos)
  def vrule = Token.ControlSeq("vrule", pos)
  def pad   = Vector(Token.ControlSeq("hskip", pos), Token.ControlSeq("tabcolsep", pos))
  def column(rules: Int, entry: Vector[Token]) = Vector.fill(rules)(vrule) ++ pad ++ entry ++ pad
  val columns      = Vector.newBuilder[Vector[Token]]
  var pendingRules = 0
  for c <- spec do
    c match
      case '|'                 => pendingRules += 1
      case 'l'                 => columns += column(pendingRules, Vector(hash, hfil)); pendingRules = 0
      case 'r'                 => columns += column(pendingRules, Vector(hfil, hash)); pendingRules = 0
      case 'c'                 => columns += column(pendingRules, Vector(hfil, hash, hfil)); pendingRules = 0
      case w if w.isWhitespace => // spaces in the spec are ignored
      case other               => proc.handler.error(s"Unknown column specifier '$other' in \\tabular", pos)
  var cols = columns.result()
  if cols.isEmpty then proc.handler.error("\\tabular needs at least one column", pos)
  if pendingRules > 0 then cols = cols.init :+ (cols.last ++ Vector.fill(pendingRules)(vrule))
  cols.zipWithIndex.flatMap { case (col, i) => if i == 0 then col else Token.Active('&', pos) +: col }

/** Rewrite a `\tabular` body into `\halign` row syntax: `\\` ends a row (`\cr`) and each rule becomes a `\noalign`
  * across the whole table. `\hline` is a plain 0.4pt rule touching the rows, as in LaTeX. The booktabs rules follow
  * that package's measures, scaled to the font size `size`: `\toprule` and `\bottomrule` are 0.08em heavy and
  * `\midrule` 0.05em, with 0.4ex of space above a rule and 0.65ex below it — except above the top rule and below the
  * bottom one, which are the table's edges. The blanks after a rule are dropped so the rule does not open the next
  * row with a blank leading cell. */
private def tabularBody(proc: Processor, body: Vector[Token], size: Double): Vector[Token] =
  def pt(x: Double) = s"${math.round(x * 1000) / 1000.0}pt" // locale-free, unlike a format string
  val heavy = pt(size * 0.08)
  val light = pt(size * 0.05)
  val above = pt(size * 0.4 * 0.43) // 0.4ex, at Computer Modern's x-height of 0.43em
  val below = pt(size * 0.65 * 0.43)
  val rules = Map(
    "hline"      -> "\\hrule",
    "toprule"    -> s"\\hrule height:$heavy \\vskip $below",
    "midrule"    -> s"\\vskip $above \\hrule height:$light \\vskip $below",
    "bottomrule" -> s"\\vskip $above \\hrule height:$heavy",
  )
  val out   = Vector.newBuilder[Token]
  var i     = 0
  var depth = 0 // only a \\ or rule outside every brace is the table's: `\mono{C:\\dir}` keeps its backslash
  while i < body.length do
    body(i) match
      case t @ Token.BeginGroup(_)                 => depth += 1; out += t
      case t @ Token.EndGroup(_)                   => depth -= 1; out += t
      case Token.ControlSeq("\\", p) if depth == 0 => out += Token.ControlSeq("cr", p)
      case Token.ControlSeq(rule, p) if depth == 0 && rules.contains(rule) =>
        out += Token.ControlSeq("noalign", p)
        out ++= sourceTokens(proc, s"{${rules(rule)}}")
        while i + 1 < body.length && (body(i + 1) match
            case Token.Space(_, _) | Token.Newline(_) => true
            case _                                     => false)
        do i += 1
      case other => out += other
    i += 1
  out.result()

/** The tokens of a piece of source text, as the document's own tokenizer would read them. */
private def sourceTokens(proc: Processor, src: String): Vector[Token] =
  val tokenizer = Tokenizer(src, proc.activeChars)
  val out       = Vector.newBuilder[Token]
  var tok       = tokenizer.next()
  while !tok.isInstanceOf[Token.EOF] do
    out += tok
    tok = tokenizer.next()
  out.result()

// Read an optional bracketed argument like \sqrt's [degree]. Brackets are ordinary text characters, not
// tokenizer-special, so the opening '[' may share a text token with the degree and the closing ']' may sit
// mid-token; this scans across tokens, splitting text runs at the brackets and pushing back any tail after
// ']'. Returns None when the next token is not a '[' run (no degree present), leaving the stream untouched.
private[parser] def readOptionalDegree(proc: Processor): Option[Vector[Token]] =
  proc.skipSpaces()
  proc.peekToken() match
    case Token.Text(s, sp) if s.startsWith("[") =>
      proc.nextToken()
      val out = Vector.newBuilder[Token]

      def takeText(str: String, p: io.github.edadma.char_reader.CharReader): Boolean =
        val idx = str.indexOf(']')
        if idx < 0 then { if str.nonEmpty then out += Token.Text(str, p); false }
        else
          val before = str.substring(0, idx)
          val after  = str.substring(idx + 1)
          if before.nonEmpty then out += Token.Text(before, p)
          if after.nonEmpty then proc.pushBack(Vector(Token.Text(after, p)))
          true

      var closed = takeText(s.substring(1), sp)
      while !closed && proc.hasMoreTokens do
        proc.nextToken() match
          case Token.Text(str, p) => closed = takeText(str, p)
          case Token.EOF(_)       => closed = true
          case other              => out += other
      Some(out.result())
    case _ => None

// Split a math-array body into rows of cells. At brace depth zero the column-separator active character `&`
// ends a cell and `\cr` or `\\` ends a row; nested {…} groups pass through verbatim so a braced cell is not
// split. A trailing row that holds nothing but the empty cell left by a final `\cr` is dropped, so a body
// that ends in a row separator does not add a spurious blank row. Each cell is the raw token run between
// separators, to be laid out by a nested math mode.
private[parser] def splitMatrixBody(body: Vector[Token]): Vector[Vector[Vector[Token]]] =
  val rows  = Vector.newBuilder[Vector[Vector[Token]]]
  var row   = Vector.newBuilder[Vector[Token]]
  var cell  = Vector.newBuilder[Token]
  var depth = 0

  def endCell(): Unit = { row += cell.result(); cell = Vector.newBuilder[Token] }
  def endRow(): Unit  = { endCell(); rows += row.result(); row = Vector.newBuilder[Vector[Token]] }

  for tok <- body do
    tok match
      case Token.BeginGroup(_)                     => depth += 1; cell += tok
      case Token.EndGroup(_)                       => depth -= 1; cell += tok
      case Token.ControlSeq("begin", _)            => depth += 1; cell += tok // a nested environment's cells
      case Token.ControlSeq("end", _)              => depth -= 1; cell += tok // are not the array's own cells
      case Token.Active('&', _) if depth == 0      => endCell()
      case Token.ControlSeq("cr", _) if depth == 0 => endRow()
      case Token.ControlSeq("\\", _) if depth == 0 => endRow()
      case _                                       => cell += tok

  endRow()

  def cellEmpty(c: Vector[Token]): Boolean = c.forall {
    case _: Token.Space | _: Token.Newline => true
    case _                                 => false
  }

  val all = rows.result()
  if all.nonEmpty && all.last.forall(cellEmpty) then all.init else all

// A math-array environment: the column alignment pattern, an optional pair of fences sized around the array,
// and whether to set the cells small and tight (for \begin{smallmatrix}). The LaTeX `\begin{name}` forms map
// onto the same array engine the brace primitives use, so `\begin{pmatrix}…\end{pmatrix}` and `\pmatrix{…}`
// build identical boxes.
private[parser] case class MathArrayEnv(align: MathArrayAlign, left: Option[Int], right: Option[Int], tight: Boolean)

// The array environments recognised inside math: the matrix family (centred, with their fences), cases (flush
// left under a single brace — amsmath's environment, so BOTH columns are math and words go in \text{…}, unlike
// plain TeX's \cases primitive, whose second column is text), and the aligned-equation blocks (aligned/split). These are used inside `$…$` or a
// display, exactly as LaTeX's `aligned` sits inside an equation; they are matched before any user environment of
// the same name, and outside math mode they report a clear error.
private[parser] val mathArrayEnvs: Map[String, MathArrayEnv] = Map(
  "matrix"      -> MathArrayEnv(MathArrayAlign.Center, None, None, tight = false),
  "pmatrix"     -> MathArrayEnv(MathArrayAlign.Center, Some(0x28), Some(0x29), tight = false),
  "bmatrix"     -> MathArrayEnv(MathArrayAlign.Center, Some(0x5B), Some(0x5D), tight = false),
  "vmatrix"     -> MathArrayEnv(MathArrayAlign.Center, Some(0x7C), Some(0x7C), tight = false),
  "Vmatrix"     -> MathArrayEnv(MathArrayAlign.Center, Some(0x2016), Some(0x2016), tight = false),
  "Bmatrix"     -> MathArrayEnv(MathArrayAlign.Center, Some(0x7B), Some(0x7D), tight = false),
  "smallmatrix" -> MathArrayEnv(MathArrayAlign.Center, None, None, tight = true),
  "cases"       -> MathArrayEnv(MathArrayAlign.Left, Some(0x7B), None, tight = false),
  "aligned"     -> MathArrayEnv(MathArrayAlign.Aligned, None, None, tight = false),
  "gathered"    -> MathArrayEnv(MathArrayAlign.Center, None, None, tight = false),
  "split"       -> MathArrayEnv(MathArrayAlign.Aligned, None, None, tight = false),
)

/** Handle a `\begin{name}` whose name is a math-array environment, returning true when it did. The body up to
  * the matching `\end{name}` is collected at the token level (so the cells keep their `&`/`\\` structure and the
  * environment composes inside `\left…\right`, inside macros, and inside another array's cell), split into
  * cells, and each cell typeset by a nested math mode at the array's cell style — the same path the brace matrix
  * primitives take. The finished array, fenced when the environment carries delimiters, enters the current math
  * list as an Inner atom. An array environment outside math is an error. */
private[parser] def tryMathArrayEnv(proc: Processor, name: String, pos: CharReader): Boolean =
  if name == "array" then return mathColumnArray(proc, pos)
  if displayAlignEnvs.contains(name) then
    displayAlignEnv(proc, name, pos)
    return true
  (proc.handler, mathArrayEnvs.get(name)) match
    case (_, None) => false
    case (handler: TypesetterHandler, Some(cfg)) =>
      handler.typesetter.mode match
        case parent: MathMode =>
          val body      = proc.collectEnvBody(name, pos)
          val cellStyle = if cfg.tight then MathStyle(MathSize.Script, parent.style.cramped) else parent.cellStyle
          val rows = splitMatrixBody(body).map(_.map { cellTokens =>
            handler.mathSubFormula(proc, cellStyle, cellTokens) match
              case b: Box => b
              case null   => HBox(Vector.empty)
          })
          val array = parent.makeArray(rows, cfg.align, cfg.tight)
          val box   = if cfg.left.isEmpty && cfg.right.isEmpty then array else parent.makeDelimited(cfg.left, array, cfg.right)
          parent.addNode(MathAtom(MathClass.Inner, box))
          true
        case _ => handler.error(s"the $name environment is only allowed in math mode", pos)
    case _ => false

// The display environments of amsmath that need no equation number: each is a display (`$$…$$`) holding the inner
// block named here, so `\begin{align*}…\end{align*}` is exactly `$$\begin{aligned}…\end{aligned}$$`.
private[parser] val displayAlignEnvs: Map[String, Option[String]] = Map(
  "align*"    -> Some("aligned"),
  "gather*"   -> Some("gathered"),
  "equation*" -> None,
)

// Rewrite a display environment into the display it stands for. Used between paragraphs or in one, never in math.
private def displayAlignEnv(proc: Processor, name: String, pos: CharReader): Unit =
  proc.handler match
    case handler: TypesetterHandler if handler.typesetter.mode.isInstanceOf[MathMode] =>
      handler.error(s"the $name environment makes its own display, so it is not allowed in math mode", pos)
    case _ =>
  val body = proc.collectEnvBody(name, pos)
  val (open, close) = displayAlignEnvs(name) match
    case Some(inner) => (s"$$$$\\begin{$inner}", s"\\end{$inner}$$$$")
    case None        => ("$$", "$$")
  proc.pushBack(sourceTokens(proc, open) ++ body ++ sourceTokens(proc, close))

// LaTeX's `\begin{array}{spec}…\end{array}`: the column spec (l, c, r, and | for a vertical rule) is read first,
// then the body is split into rows and cells as any math array's, `\hline` at the start of a row (or after the
// last \\) drawing a rule across the array. Each cell is set as a sub-formula at the array's cell style.
private def mathColumnArray(proc: Processor, pos: CharReader): Boolean =
  proc.handler match
    case handler: TypesetterHandler =>
      handler.typesetter.mode match
        case parent: MathMode =>
          val spec             = stripOuterBraces(proc.readArgument(pos)).collect { case Token.Text(s, _) => s }.mkString
          val (aligns, vrules) = parseArraySpec(spec, msg => handler.error(msg, pos))
          val body             = proc.collectEnvBody("array", pos)
          val (bare, hrules)   = takeHlines(body, msg => handler.error(msg, pos))
          val rows = splitMatrixBody(bare).map(_.map { cellTokens =>
            handler.mathSubFormula(proc, parent.cellStyle, cellTokens) match
              case b: Box => b
              case null   => HBox(Vector.empty)
          })
          if rows.exists(_.size > aligns.size) then
            handler.error(s"a row of the array has more cells than its column spec '$spec' has columns", pos)
          parent.addNode(MathAtom(MathClass.Inner, parent.makeColumnArray(rows, aligns, vrules, hrules)))
          true
        case _ => handler.error("the array environment is only allowed in math mode", pos)
    case _ => false

/** Parse an array column spec: the alignment of each column, and the number of `|` rules at each column boundary
  * (index 0 the left edge, the last the right edge). Spaces are ignored; any other character is an error. */
private[parser] def parseArraySpec(spec: String, error: String => Nothing): (Vector[ColumnAlign], Vector[Int]) =
  val aligns  = Vector.newBuilder[ColumnAlign]
  val rules   = Vector.newBuilder[Int]
  var pending = 0
  for c <- spec do
    c match
      case '|' => pending += 1
      case 'l' | 'c' | 'r' =>
        rules += pending
        pending = 0
        aligns += (if c == 'l' then ColumnAlign.Left else if c == 'r' then ColumnAlign.Right else ColumnAlign.Center)
      case w if w.isWhitespace =>
      case other => error(s"Unknown column specifier '$other' in an array (l, c, r and | are allowed)")
  rules += pending
  val a = aligns.result()
  if a.isEmpty then error("an array needs at least one column (l, c or r) in its column spec")
  (a, rules.result())

/** Take the `\hline`s out of an array body, counting them by the row boundary they stand at: index 0 above the
  * first row, index n below row n-1. An `\hline` is only allowed where a row begins — at the start of the body or
  * right after a `\\` — as in LaTeX, where one anywhere else is a misplaced \noalign. */
private[parser] def takeHlines(body: Vector[Token], error: String => Nothing): (Vector[Token], Vector[Int]) =
  val out     = Vector.newBuilder[Token]
  val counts  = scala.collection.mutable.ArrayBuffer[Int](0)
  var depth   = 0
  var started = false // the current row holds something besides blanks
  for tok <- body do
    tok match
      case Token.ControlSeq("hline", _) if depth == 0 =>
        if started then error("\\hline in an array must begin a row: put it right after a \\\\")
        counts(counts.length - 1) += 1
      case Token.ControlSeq("\\", _) | Token.ControlSeq("cr", _) if depth == 0 =>
        out += tok
        counts += 0
        started = false
      case _: Token.Space | _: Token.Newline => out += tok
      case _ =>
        tok match
          case Token.BeginGroup(_) | Token.ControlSeq("begin", _) => depth += 1
          case Token.EndGroup(_) | Token.ControlSeq("end", _)     => depth -= 1
          case _                                                  =>
        started = true
        out += tok
  (out.result(), counts.toVector)

// Set one text cell of an array — plain TeX's \cases second column — as an LR box in the text font: the cell's
// tokens, with the spaces and newlines at either end trimmed (as TeX skips them at a cell's start and \hfil swallows
// them at its end), are processed inside a group in a fresh hbox, so a `$` in them opens inline math and a font
// change stays in the cell. Null for an empty cell.
private[parser] def textCell(proc: Processor, t: Typesetter, handler: TypesetterHandler, cell: Vector[Token]): Box | Null =
  def blank(tok: Token) = tok match
    case Token.Space(_, _) | Token.Newline(_) => true
    case _                                    => false
  val trimmed = cell.dropWhile(blank).reverse.dropWhile(blank).reverse
  if trimmed.isEmpty then null
  else
    val at = Token.pos(trimmed.head)
    t.hbox(null)
    handler.uncaptured(processBodyBreakingInScope(proc, t, Token.BeginGroup(at) +: trimmed :+ Token.EndGroup(at)))
    t.mode.exit

// The style named by \frac's [style:] option, or None for a name that is not one of the four.
private[parser] def fracStyle(name: String): Option[MathStyle] = name.trim.toLowerCase match
  case "display"      => Some(MathStyle.Display)
  case "text"         => Some(MathStyle.Text)
  case "script"       => Some(MathStyle.Script)
  case "scriptscript" => Some(MathStyle.ScriptScript)
  case _              => None

// A delimiter named in an option value: a bare character — [left:(] — or a command name, written with or
// without its backslash, so both [left:\langle] and [left:langle] read.
private[parser] def delimiterNamed(s: String): Option[Int] =
  val name = s.trim

  if name.length == 1 then MathDelimiters.forChar(name.charAt(0))
  else MathDelimiters.forCommand(name.stripPrefix("\\"))

// The atom class named by \fence's [class:] option, or None for a name that is not one of the four.
private[parser] def fenceClass(name: String): Option[MathClass] = name.trim.toLowerCase match
  case "open"           => Some(MathClass.Open)
  case "close"          => Some(MathClass.Close)
  case "rel" | "relation" => Some(MathClass.Rel)
  case "ord" | "ordinary" => Some(MathClass.Ord)
  case _                => None

// Read \fence's delimiter argument: a braced single character (\fence{(}) or control sequence (\fence{\langle}),
// resolved through MathDelimiters. Braced, unlike \left's bare delimiter, because \fence takes optional
// parameters before it and a braced argument keeps the two apart on the page as well as in the parser. A `.`
// yields None, as it does after \left — a fence with nothing drawn, which is occasionally what a template wants.
private[parser] def readBracedDelimiter(proc: Processor, handler: TypesetterHandler, pos: CharReader): Option[Int] =
  // a braced argument arrives with its braces, and a delimiter written with spaces around it with blank runs
  proc.readArgument(pos).filter {
    case Token.Text(s, _)  => s.trim.nonEmpty
    case Token.BeginGroup(_) | Token.EndGroup(_) => false
    case _                 => true
  } match
    case Vector(Token.Text(s, _)) if s.trim.length == 1 => MathDelimiters.forChar(s.trim.charAt(0))
    case Vector(Token.ControlSeq(name, _))              => MathDelimiters.forCommand(name)
    case _ => handler.error("\\fence expects one delimiter, as in \\fence{(} or \\fence{\\langle}", pos)

// Read the delimiter that follows \left or \right: a single character (the first of the next text run, with
// the rest pushed back) or a control sequence, resolved through MathDelimiters. `.` and any unrecognized
// delimiter yield None — the null (undrawn) fence.
private[parser] def readDelimiter(proc: Processor, handler: TypesetterHandler, pos: CharReader): Option[Int] =
  proc.skipSpaces()
  proc.peekToken() match
    case Token.Text(s, p) if s.nonEmpty =>
      proc.nextToken()
      if s.length > 1 then proc.pushBack(Vector(Token.Text(s.substring(1), p)))
      MathDelimiters.forChar(s.charAt(0))
    case Token.ControlSeq(name, _) =>
      proc.nextToken()
      MathDelimiters.forCommand(name)
    case _ => handler.error("expected a delimiter after \\left or \\right", pos)
