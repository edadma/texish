package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.texish.*

/** Box-construction primitives: vertical and horizontal glue (\vskip / \hskip) and rules (\hrule / \vrule),
  * the box builders (\hbox / \vbox / \vtop / \mbox / \makebox / \parbox and the \minipage pair), length
  * variables (\newlength / \setlength / \addtolength), the phantom family, balanced \columns, and the
  * \geometry page-frame setup. */
private[parser] def registerBoxPrimitives(proc: Processor, handler: TypesetterHandler): Unit =
  val t = handler.typesetter

  // vskip - glue spec: dimension with optional plus/minus continuation, braced glue, or glue variable; like the
  // other vertical glue commands it ends an open paragraph first
  proc.registerPrimitive(
    "vskip",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val argPos = argumentPos(proc, pos)
        glueArg(proc, pos) match
          case Some(g) =>
            t.paragraph()
            t.add(g)
          case None => handler.error("\\vskip expects a dimension or glue", argPos)
    },
  )

  // addvspace - glue spec, as \vskip: vertical space that belongs only between blocks. It ends an open paragraph
  // and adds the glue to a vertical list; inside a horizontal box (an \hbox, a \centerline) there is no vertical
  // list, and it does nothing rather than setting the glue sideways. That is what lets a macro such as \caption
  // set its space above whether it is written between paragraphs or inside a line.
  proc.registerPrimitive(
    "addvspace",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val argPos = argumentPos(proc, pos)
        glueArg(proc, pos) match
          case Some(g) =>
            t.paragraph()
            t.mode match
              case _: VerticalMode => t.add(g)
              case _               =>
          case None => handler.error("\\addvspace expects a dimension or glue", argPos)
    },
  )

  // hskip - glue spec: dimension with optional plus/minus continuation, braced glue, or glue variable. Horizontal
  // glue, so in vertical mode it begins a paragraph (leaveVmode) rather than joining the vertical list — the
  // counterpart of \vskip, which ends a paragraph.
  proc.registerPrimitive(
    "hskip",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val argPos = argumentPos(proc, pos)
        glueArg(proc, pos) match
          case Some(g) => t.leaveVmode; t.add(g)
          case None    => handler.error("\\hskip expects a dimension or glue", argPos)
    },
  )

  // hrule - 0 args but optional params. As in TeX the rule is 0.4pt high and 0pt deep unless height:/depth: say
  // otherwise (ascent:/descent: are accepted as synonyms). With no width: it runs to the width of the box it lands
  // in (the table width inside an \halign's \noalign; otherwise the hsize fallback). With width: that exact width.
  // A horizontal rule is a vertical command, as in TeX (TeXbook ch. 25): met inside a paragraph it ends the
  // paragraph first and goes on the vertical list below it, rather than into the line as a box.
  proc.registerPrimitive(
    "hrule",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts          = proc.readOptionalParams(pos)
        val explicitWidth = opts.get("width").flatMap(points)
        val ascent        = opts.get("height").orElse(opts.get("ascent")).flatMap(points).getOrElse(0.4)
        val descent       = opts.get("depth").orElse(opts.get("descent")).flatMap(points).getOrElse(0.0)
        t.paragraph()
        t.add(
          new RuleBox(t, explicitWidth.getOrElse(t.getNumber("hsize")), ascent, descent, t.currentColor,
            running = explicitWidth.isEmpty),
        )
    },
  )

  // vrule - 0 args but optional params. Each of height: and depth: that is not given is running, as in TeX: the
  // rule takes it from the line it sits in (so a \vrule in a table cell spans that cell). One that is given fixes
  // that dimension. width: sets the rule's thickness (default 0.4pt). ascent:/descent: are synonyms of
  // height:/depth:. A vertical rule is horizontal material, so in vertical mode it begins a paragraph, as in TeX
  // (TeXbook ch. 24: \vrule is a horizontal command); on the vertical list it would have nothing to take its running
  // height from and would draw nothing at all.
  proc.registerPrimitive(
    "vrule",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts      = proc.readOptionalParams(pos)
        val thickness = opts.get("width").flatMap(points).getOrElse(0.4)
        val height    = opts.get("height").orElse(opts.get("ascent")).flatMap(points)
        val depth     = opts.get("depth").orElse(opts.get("descent")).flatMap(points)
        t.leaveVmode
        t.add(new VRule(t, thickness, t.currentColor, height, depth))
    },
  )

  // hbox / vbox / vtop - typeset a braced body into a horizontal box, a vertical box, or a vertical box whose
  // reference point is the first line's baseline (\vtop). An optional `to:` sets the final size and `spread:`
  // adds to the natural size; glue stretches or shrinks to fill. The box is added to the current list.
  proc.registerPrimitive(
    "hbox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        buildBox(proc, t, vertical = false, top = false, pos) match
          case b: Box => t.add(b)
          case null   =>
    },
  )
  proc.registerPrimitive(
    "vbox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        buildBox(proc, t, vertical = true, top = false, pos) match
          case b: Box => t.add(b)
          case null   =>
    },
  )
  proc.registerPrimitive(
    "vtop",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        buildBox(proc, t, vertical = true, top = true, pos) match
          case b: Box => t.add(b)
          case null   =>
    },
  )

  // mbox - 1 body arg: an unbreakable horizontal box of its content's natural width, the LaTeX name for a bare
  // \hbox. Inside a paragraph it keeps its content on one line; nothing inside it can break.
  proc.registerPrimitive(
    "mbox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        captureHBox(proc, t, handler, pos) match
          case b: Box => t.add(b)
          case null   =>
    },
  )

  // makebox - optional [width] then [pos], then 1 body arg: an hbox of an explicit width with its content aligned
  // inside. With no [width] it is exactly \mbox (natural width). [pos] is l (flush left), r (flush right), c
  // (centred, the default) or s (stretch the content's own glue to fill); the width is a dimension or a factor of
  // \linewidth. Built by padding the content with fil glue on the empty side(s) inside an hbox set to the width.
  proc.registerPrimitive(
    "makebox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val widthSpec = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty)
        val alignSpec = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty)
        val body      = proc.readArgument(pos)

        // horizontal material, like \mbox: in vertical mode it opens a paragraph (see captureHBox)
        t.leaveVmode
        handler.flushPendingSpace()

        widthSpec match
          case None =>
            t.hbox(null)
            proc.processTokenList(body)
          case Some(ws) =>
            val w     = resolveLength(proc, t, ws, pos, "\\makebox")
            val align = alignSpec.map(_.charAt(0)).getOrElse('c')

            t.hbox(w)
            if align == 'c' || align == 'r' then t.fil
            proc.processTokenList(body)
            if align == 'c' || align == 'l' then t.fil

        t.mode.exit match
          case b: Box => t.add(b)
          case null   =>
    },
  )

  // parbox - optional [pos], [height] and [inner-pos], then {width} and {body}: typeset the body — one paragraph or
  // several — in a vertical box of the given width, so a block of text sits in the running line like a single box.
  // [pos] aligns the box on the surrounding baseline: t (first line's baseline), b (last line's baseline), or c
  // (vertical centre, the default). The width is a dimension or a factor of \linewidth. With the full LaTeX
  // signature, [height] fixes the box height and [inner-pos] places the content within it — t (top), c (centre), b
  // (bottom), or s (stretch the content's own glue) — defaulting to [pos]; the box then stays that tall regardless
  // of the text (which overflows if it does not fit). \minipage is the environment form, over the same machinery.
  proc.registerPrimitive(
    "parbox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val align     = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty).map(_.charAt(0)).getOrElse('c')
        val heightRaw = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty)
        val inner     = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty).map(_.charAt(0)).getOrElse(align)
        val widthRaw  = tokensToSource(proc.readArgument(pos))
        val body      = proc.readArgument(pos)
        val w         = resolveLength(proc, t, widthRaw, pos, "\\parbox")
        val height    = heightRaw.map(h => resolveLength(proc, t, h, pos, "\\parbox"))

        handler.flushPendingSpace()
        val saved = t.getNumber("hsize")
        t.set("hsize", w)
        openFixedVbox(t, align, height, inner)
        processBodyBreakingInScope(proc, t, body)
        closeFixedVbox(t, height, inner)
        val box = t.mode.exit
        t.set("hsize", saved)
        // the body is self-contained: a source newline at its end left the pending-newline state set, and it must
        // not leak out to the surrounding paragraph (where it would turn the next newline into a spurious break)
        handler.flushPendingSpace()

        box match
          case vb: VerticalBox => t.add(alignParbox(vb, align))
          case _               =>
    },
  )

  // \minipage's begin/end pair: \beginminipage [pos] [height] [inner-pos] {width} opens a vertical box of the given
  // width and routes the environment body into it; \endminipage closes it and contributes the finished box, aligned
  // by [pos] like \parbox. It takes the same optional [height] / [inner-pos] as \parbox for a fixed-height box. The
  // saved state rides a stack so minipages can nest. Wired to \begin{minipage}/\end{minipage} by the document
  // package.
  val minipageStack = scala.collection.mutable.Stack[(Double, Char, Option[Double], Char)]() // (saved hsize, align, height, inner)

  proc.registerPrimitive(
    "beginminipage",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val align     = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty).map(_.charAt(0)).getOrElse('c')
        val heightRaw = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty)
        val inner     = proc.readOptionalArg(pos).map(tokensToSource).map(_.trim).filter(_.nonEmpty).map(_.charAt(0)).getOrElse(align)
        val widthRaw  = tokensToSource(proc.readArgument(pos))
        val w         = resolveLength(proc, t, widthRaw, pos, "\\minipage")
        val height    = heightRaw.map(h => resolveLength(proc, t, h, pos, "\\minipage"))

        minipageStack.push((t.getNumber("hsize"), align, height, inner))
        handler.flushPendingSpace()
        t.set("hsize", w)
        openFixedVbox(t, align, height, inner)
    },
  )

  proc.registerPrimitive(
    "endminipage",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        if minipageStack.isEmpty then handler.error("\\endminipage without a matching \\beginminipage", pos)
        else
          val (savedHsize, align, height, inner) = minipageStack.pop()

          t.paragraph()
          closeFixedVbox(t, height, inner)
          val box = t.mode.exit
          t.set("hsize", savedHsize)
          // clear the pending-newline state the body's final newline left, so it does not leak a spurious
          // paragraph break into the text after the minipage (as it does for \parbox)
          handler.flushPendingSpace()

          box match
            case vb: VerticalBox => t.add(alignParbox(vb, align))
            case _               =>
    },
  )

  // newlength / setlength / addtolength - a length is an ordinary dimension variable; these are the LaTeX names for
  // declaring and adjusting one. \newlength{name} initialises it to 0pt, \setlength{name}{dimen} assigns it, and
  // \addtolength{name}{dimen} adds to it. The name is a plain variable (LaTeX's leading backslash is not needed),
  // so the length is read back as \name or with \the\name and used in \calc like any \set variable. Each honours a
  // leading \global the same way \set does.
  def lengthAssign(proc: Processor, name: String, value: Value): Unit =
    val global = proc.handler.globalAssign
    proc.handler.globalAssign = false
    if global then proc.handler.setGlobal(name, value) else proc.handler.set(name, value)

  proc.registerPrimitive(
    "newlength",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        lengthAssign(proc, Value.display(evalArg(proc, pos)), Value.Dimen(0))
    },
  )
  proc.registerPrimitive(
    "setlength",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        lengthAssign(proc, name, proc.evalSignedArgumentExpr(pos))
    },
  )
  proc.registerPrimitive(
    "addtolength",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        val inc  = points(proc.evalSignedArgumentExpr(pos)).getOrElse(handler.error("\\addtolength expects a dimension", pos))
        val cur  = points(proc.handler.get(name)).getOrElse(0.0)
        lengthAssign(proc, name, Value.Dimen(cur + inc))
    },
  )

  // \hangindent <dimen> and \hangafter <number> - TeX's paragraph-shape assignments, with the optional `=` before
  // the value. They assign the variables of the same names, which the line breaker reads when the paragraph ends,
  // so the last assignment before the paragraph breaks governs it and the reset after the paragraph still applies.
  // `\the\hangindent` and `\set hangindent {…}` keep working, since both go through the variable.
  def skipOptionalEquals(proc: Processor): Unit =
    proc.skipSpaces()
    proc.peekToken() match
      case Token.Text(s, p) if s.startsWith("=") =>
        proc.nextToken()
        if s.length > 1 then proc.pushBack(Vector(Token.Text(s.substring(1), p)))
      case _ =>

  proc.registerPrimitive(
    "hangindent",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        skipOptionalEquals(proc)
        val argPos = argumentPos(proc, pos)
        points(proc.evalSignedArgumentExpr(pos)) match
          case Some(d) => lengthAssign(proc, "hangindent", Value.Num(d))
          case None    => handler.error("\\hangindent expects a dimension", argPos)
    },
  )
  proc.registerPrimitive(
    "hangafter",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        skipOptionalEquals(proc)
        val argPos = argumentPos(proc, pos)
        proc.evalSignedArgumentExpr(pos, factor = false) match
          case Value.Num(n) => lengthAssign(proc, "hangafter", Value.Num(n.toInt.toDouble))
          case _            => handler.error("\\hangafter expects a number", argPos)
    },
  )

  // TeX's glue parameters (\leftskip 0pt plus 1fil), dimension parameters (\parindent 20pt, \hsize=300pt) and
  // integer parameters (\tolerance 10000), each an assignment with the optional `=` before the value. A glue
  // parameter reads the same spec \vskip does — `plus`/`minus` with `fil`/`fill` orders — and stores it as the
  // glue value `\set name {…}` stores. They assign the variables of the same names, so `\set`, `\the\name` and a
  // bare `\name` inside an expression (`\hbox to:\hsize`) keep working; each honours a leading \global.
  for name <- List("leftskip", "rightskip", "parfillskip", "parskip", "baselineskip", "lineskip", "spaceskip",
      "xspaceskip", "topskip", "abovedisplayskip", "belowdisplayskip")
  do
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          skipOptionalEquals(proc)
          val argPos = argumentPos(proc, pos)
          glueArg(proc, pos) match
            case Some(g) => lengthAssign(proc, name, Value.Glue(g.naturalSize, g.stretch, g.shrink, g.stretchOrder, g.shrinkOrder))
            case None    => handler.error(s"\\$name expects a dimension or glue", argPos)
      },
    )

  for name <- List("parindent", "hsize", "vsize", "lineskiplimit", "emergencystretch", "hoffset", "voffset") do
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          skipOptionalEquals(proc)
          val argPos = argumentPos(proc, pos)
          points(proc.evalSignedArgumentExpr(pos)) match
            case Some(d) => lengthAssign(proc, name, Value.Num(d))
            case None    => handler.error(s"\\$name expects a dimension", argPos)
      },
    )

  for name <- List("tolerance", "pretolerance", "hyphenpenalty", "exhyphenpenalty", "linepenalty", "adjdemerits",
      "clubpenalty", "widowpenalty", "interlinepenalty")
  do
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          skipOptionalEquals(proc)
          val argPos = argumentPos(proc, pos)
          proc.evalSignedArgumentExpr(pos, factor = false) match
            case Value.Num(n) => lengthAssign(proc, name, Value.Num(n.toInt.toDouble))
            case _            => handler.error(s"\\$name expects a number", argPos)
      },
    )

  // phantom / hphantom / vphantom / smash - 1 body arg: reserve the size of the argument along selected axes
  // without its full ink. \phantom leaves an invisible box the exact size of its argument; \hphantom keeps only
  // its width; \vphantom only its height and depth (the classic way to make a row of fractions share a baseline,
  // or align \sqrt signs); \smash draws the argument but reports zero height and depth, so tall material overlaps
  // its neighbours instead of spreading the line. The argument is set in the current mode — as a math sub-formula
  // inside a formula, as ordinary horizontal material otherwise — so a phantom matches what it stands in for.
  def phantomPrimitive(name: String, keepWidth: Boolean, keepHeight: Boolean, visible: Boolean): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          t.mode match
            case parent: MathMode =>
              handler.mathSubFormula(proc, parent.style, proc.readMathArgument(pos)) match
                case inner: Box => parent.add(new PhantomBox(inner, keepWidth, keepHeight, visible))
                case null       =>
            case _ =>
              val inner = HBox(typesetGroupBoxes(proc, t, pos).toVector)
              t.add(new PhantomBox(inner, keepWidth, keepHeight, visible))
      },
    )

  phantomPrimitive("phantom", keepWidth = true, keepHeight = true, visible = false)
  phantomPrimitive("hphantom", keepWidth = true, keepHeight = false, visible = false)
  phantomPrimitive("vphantom", keepWidth = false, keepHeight = true, visible = false)
  phantomPrimitive("smash", keepWidth = true, keepHeight = false, visible = true)

  // columns - [gap:<dim>] {n} {body}: set the body as n side-by-side columns, the way LaTeX's multicols does. The
  // body is typeset once into a vbox at the column width — the current \hsize less the gutters, divided by n — and
  // that galley is then cut into columns at the legal breakpoints the page builder uses (so a \nobreak holds two
  // lines together across a column break just as across a page break), and the columns are stood side by side
  // with the gutter between them. The gutter defaults to one em, overridable with gap:<dim>.
  //
  // On the page's own vertical list the block flows: the columns are first filled to the foot of the current page,
  // a page break follows, and the next page's columns take up where they left off, until what remains fits on one
  // page — and that last block is balanced, its columns brought level. A block that opens a paragraph's worth of
  // text ends that paragraph first. Inside a box there is no page to flow onto, so the whole body is balanced into
  // one block.
  proc.registerPrimitive(
    "columns",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts = proc.readOptionalParams(pos)
        val gap  = opts.get("gap").flatMap(points).getOrElse(t.currentFont.size)
        val n    = math.max(1, argInt(proc, pos))
        val body = proc.readArgument(pos)

        // a block written in the running text of the page begins below the paragraph it interrupts
        if t.mode.isInstanceOf[ParagraphMode] && t.modeStack.size > 1 && t.modeStack(1).isInstanceOf[PageMode] then
          t.paragraph()

        val hsize    = t.getNumber("hsize")
        val colWidth = (hsize - (n - 1) * gap) / n

        // typeset the body once into a vbox at the column width, then restore the page measure
        t.set("hsize", colWidth)
        t.vbox()
        processBodyBreakingInScope(proc, t, body)
        val full = t.mode.exit
        t.set("hsize", hsize)

        // lay the columns out left to right with the gutter between adjacent pairs; a block too short to reach
        // every column still sets all n of them, the unused ones empty, so its width is the full measure
        def laid(cols: Vector[Vector[Box]]): HBox =
          val all = cols ++ Vector.fill(n - cols.length)(Vector.empty[Box])
          new HBox(all.map(new VTop(_)).zipWithIndex.flatMap {
            case (c, 0) => Seq(c)
            case (c, _) => Seq(HSpaceBox(gap), c)
          })

        // a footnote written in the body has migrated out of its line onto the column galley; it comes out of the
        // column and joins the page after the block, so the page sets it at its foot as it would any other
        def notes(cols: Vector[Vector[Box]]): Vector[InsertBox] = cols.flatten.collect { case i: InsertBox => i }

        def set(cols: Vector[Vector[Box]]): Unit =
          t.add(laid(cols.map(_.filterNot(_.isInstanceOf[InsertBox]))))
          notes(cols).foreach(t.add)

        full match
          case vb: VerticalBox =>
            val material = vb.boxes.toVector.dropWhile(_.isSpace)

            t.mode match
              case page: PageMode =>
                var rest = material

                // the notes a block carries take room at the foot of its page, and so from its columns: size the
                // columns, count their notes against the page, and size them again, until the room stops shrinking;
                // a column that opens inside a listing cut by the one before it has padding above its first line,
                // which raises the whole row's ascent and is counted the same way
                def fitted[A](attempt: Double => Option[A], cols: A => Vector[Vector[Box]]): Option[A] =
                  val ascent = rest.head.ascent
                  var room   = page.roomBelowNextBaseline(ascent)
                  var result = attempt(room)
                  var tries  = 0

                  def rowAscent(cols: Vector[Vector[Box]]): Double =
                    cols.flatMap(_.headOption).collect { case s: ListingStrip if s.cutAbove => s.ascent }.foldLeft(ascent)(_ max _)

                  def roomFor(cols: Vector[Vector[Box]]): Double = page.roomBelowNextBaseline(rowAscent(cols), notes(cols))

                  while tries < 8 && result.exists(r => roomFor(cols(r)) < room - 1e-6)
                  do
                    room = roomFor(cols(result.get))
                    result = attempt(room)
                    tries += 1

                  result

                while rest.nonEmpty do
                  fitted(ColumnSplit.balance(rest, n, _), identity) match
                    case Some(cols) =>
                      set(cols)
                      rest = Vector.empty
                    case None =>
                      fitted(ColumnSplit.fill(rest, n, _, force = !page.hasContent), _._1) match
                        case None =>
                          // not even the first piece fits below what is already on this page: start a fresh one
                          t.add(Penalty(Penalty.Force))
                        case Some((cols, remaining)) =>
                          set(cols)
                          rest = remaining
                          if rest.nonEmpty then t.add(Penalty(Penalty.Force))
              case _ =>
                if material.nonEmpty then set(ColumnSplit.balance(material, n, Double.PositiveInfinity).get)
          case _ =>
    },
  )

  // geometry - LaTeX geometry-style page setup, taken as texish name:value options rather than a {key=value,…}
  // list. It resolves the page frame and sets the underlying variables: the physical sheet (paper / paperwidth /
  // paperheight / landscape / portrait) and, on each axis independently, the margins and text size from whichever
  // of {margin, hmargin/vmargin, left/right, top/bottom, textwidth/textheight (or width/height), centering} were
  // given (see resolveGeometryAxis: margins not named keep their current values and the text size is solved, so
  // a new paper alone keeps the margins and resizes the text block). An unknown option, or a combination that does
  // not close (three lengths not summing to the sheet, a negative margin, no room for text), is an error. The
  // settings are global, so a \geometry in the preamble holds for the whole document. Examples:
  //   \geometry paper:a4 margin:1in
  //   \geometry left:1.5in right:1in top:1in bottom:1in
  //   \geometry textwidth:6in centering:on
  //   \geometry paper:a4 landscape:on
  //   \geometry twoside:on inner:1in outer:0.6in   % printed both sides; the wide margin stays on the spine
  proc.registerPrimitive(
    "geometry",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts = proc.readOptionalParams(pos)

        // A misspelt option would otherwise be read and dropped, leaving the frame it meant to change untouched.
        opts.keys.filterNot(geometryOptions.contains).toSeq.sorted.headOption.foreach { k =>
          handler.error(s"\\geometry: unknown option '$k' (valid options: ${geometryOptions.mkString(", ")})", pos)
        }
        geometryLengths.filter(opts.contains).find(k => Value.number(opts(k)).isEmpty).foreach { k =>
          handler.error(s"\\geometry: $k takes a length, not '${Value.display(opts(k))}'", pos)
        }

        def dim(key: String): Option[Double]  = opts.get(key).flatMap(Value.number)
        def flag(key: String): Boolean = opts.get(key).exists { v =>
          Value.display(v).trim.toLowerCase match
            case "off" | "false" | "no" | "0" | "" => false
            case _                                 => true
        }

        // The physical sheet: a named size, then explicit overrides, then an orientation swap.
        var pw = t.getNumber("paperwidth")
        var ph = t.getNumber("paperheight")
        opts.get("paper").map(Value.display).foreach { name =>
          t.paperSize(name) match
            case Some((w, h)) => pw = w; ph = h
            case None =>
              handler.error(
                s"\\geometry: unknown paper size '$name' (${Typesetter.paperNames.mkString(", ")}, " +
                  "or <width>x<height> in inches or with a unit: 6x9, 148x210mm)",
                pos,
              )
        }
        dim("paperwidth").foreach(pw = _)
        dim("paperheight").foreach(ph = _)
        if flag("landscape") && pw < ph then { val s = pw; pw = ph; ph = s }
        if flag("portrait") && pw > ph then { val s = pw; pw = ph; ph = s }

        // The output surface is sized from the paper when the first content arrives, so a later change of sheet
        // would re-frame the text for a page that is never printed at that size.
        if t.contentStarted && (pw != t.getNumber("paperwidth") || ph != t.getNumber("paperheight")) then
          handler.error("\\geometry: the paper size cannot change after page content has begun", pos)

        // Two-sided printing. `inner` and `outer` name the horizontal margins by their relation to the binding
        // instead of by hand, and resolve the *recto* frame; the verso mirrors it when the page is composed, so
        // the wide margin stays against the spine on both sides of the sheet (see DocumentMode.pageHoffset).
        // Naming either one means nothing in a one-sided document, so either turns two-sided printing on unless
        // `twoside` says otherwise explicitly. A \geometry that mentions none of the three leaves the current
        // setting alone, so a later call adjusting the margins does not quietly make the document one-sided.
        val sided   = opts.contains("inner") || opts.contains("outer")
        val twoside = if opts.contains("twoside") then flag("twoside") else sided

        val centerAll = flag("centering")
        val horizontal = resolveGeometryAxis(horizontalAxis, pw, t.getNumber("paperwidth"),
          dim("hmargin").orElse(dim("margin")),
          dim("left").orElse(dim("inner")), dim("right").orElse(dim("outer")),
          dim("textwidth").orElse(dim("width")),
          centerAll || flag("hcentering"), t.getNumber("hoffset"), t.getNumber("hsize"))
        val vertical = resolveGeometryAxis(verticalAxis, ph, t.getNumber("paperheight"),
          dim("vmargin").orElse(dim("margin")),
          dim("top"), dim("bottom"), dim("textheight").orElse(dim("height")),
          centerAll || flag("vcentering"), t.getNumber("voffset"), t.getNumber("vsize"))

        (horizontal, vertical) match
          case (Left(msg), _) => handler.error(s"\\geometry: $msg", pos)
          case (_, Left(msg)) => handler.error(s"\\geometry: $msg", pos)
          case (Right((hoff, hs)), Right((voff, vs))) =>
            t.setGlobal("paperwidth", pw)
            t.setGlobal("paperheight", ph)
            t.setGlobal("hoffset", hoff)
            t.setGlobal("hsize", hs)
            t.setGlobal("voffset", voff)
            t.setGlobal("vsize", vs)
            if sided || opts.contains("twoside") then t.setGlobal("twoside", if twoside then 1.0 else 0.0)
            dim("headsep").foreach(t.setGlobal("headsep", _))
            dim("footskip").foreach(t.setGlobal("footskip", _))
    },
  )

  // arrange - choose the page arrangement (output routine): how finished logical pages are placed onto physical
  // sheets. The default is one page per sheet; `two-up-booklet` sets pages two-up in saddle-stitch folding order on a
  // sheet twice as wide (each sheet folded once), `four-up-booklet` stacks that layout two sheets high on a sheet
  // twice as tall as well (print, cut in half, then fold as the two-up booklet), and `nup` tiles a grid. It must
  // appear in the preamble, before any content, because the arrangement fixes the physical sheet size when the output
  // surface is created. Examples:
  //   \arrange two-up-booklet               % \geometry paper:a6 pages, two-up on an A5-landscape sheet
  //   \arrange four-up-booklet              % A6 pages four-up on an A4 sheet, to cut in half and fold
  //   \arrange four-up-booklet duplexshift:3mm % pull the front side 3mm left to cancel duplex misregistration
  //   \arrange two-up-booklet signature:16  % fold into 16-page groups instead of one nested stack
  //   \arrange two-up-booklet binding:right % right-bound (Arabic/Hebrew) — spine and cover on the right
  //   \arrange nup rows:2 cols:2            % four logical pages to a sheet
  proc.registerPrimitive(
    "arrange",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val mode = proc
          .readArgument(pos)
          .map {
            case Token.Text(s, _)  => s
            case Token.Space(s, _) => s
            case _                 => ""
          }
          .mkString
          .trim
          .toLowerCase
        val opts = proc.readOptionalParams(pos)
        def intOpt(key: String): Option[Int]    = opts.get(key).flatMap(Value.number).map(_.toInt)
        def dimOpt(key: String): Option[Double] = opts.get(key).flatMap(Value.number)
        // binding chooses which edge the book is bound on: left (the default, spine on the left) or right (Arabic,
        // Hebrew and other right-to-left books, spine and front cover on the right). Right-binding mirrors the
        // saddle-stitch imposition so the pages read back to front. Returns None for an unrecognised value so the
        // caller can report it against the specific arrangement.
        def rightBoundOpt: Option[Boolean] = opts.get("binding").map(Value.display).map(_.toLowerCase) match
          case None          => Some(false)
          case Some("left")  => Some(false)
          case Some("right") => Some(true)
          case Some(_)       => None

        if t.contentStarted then handler.error("\\arrange must appear before any page content", pos)
        else
          mode match
            case "simple" => t.getDocument.arrangement = SimpleArrangement
            case "two-up-booklet" =>
              (intOpt("signature"), rightBoundOpt) match
                case (Some(s), _) if s <= 0 || s % 4 != 0 =>
                  handler.error("\\arrange two-up-booklet: signature must be a positive multiple of 4", pos)
                case (_, None) =>
                  handler.error("\\arrange two-up-booklet: binding must be left or right", pos)
                case (sig, Some(rb)) =>
                  t.getDocument.arrangement = new TwoUpBookletArrangement(sig, dimOpt("duplexshift").getOrElse(0.0), rb)
            case "four-up-booklet" =>
              (intOpt("signature"), rightBoundOpt) match
                case (Some(s), _) if s <= 0 || s % 4 != 0 =>
                  handler.error("\\arrange four-up-booklet: signature must be a positive multiple of 4", pos)
                case (_, None) =>
                  handler.error("\\arrange four-up-booklet: binding must be left or right", pos)
                case (sig, Some(rb)) =>
                  t.getDocument.arrangement = new FourUpBookletArrangement(sig, dimOpt("duplexshift").getOrElse(0.0), rb)
            case "nup" =>
              val rows = intOpt("rows").getOrElse(1)
              val cols = intOpt("cols").getOrElse(1)
              if rows < 1 || cols < 1 then handler.error("\\arrange nup: rows and cols must be positive", pos)
              else t.getDocument.arrangement = new NupArrangement(rows, cols)
            case other =>
              handler.error(s"\\arrange: unknown arrangement '$other' (simple, two-up-booklet, four-up-booklet, nup)", pos)
    },
  )

