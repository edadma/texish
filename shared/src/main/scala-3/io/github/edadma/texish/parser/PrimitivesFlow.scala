package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.texish.*

/** Flow primitives: paragraph and page control (\newpage, \indent, \vfil, \eject), the cross-reference family
  * (\label / \ref / \pageref / \autoref / \nameref), the named contents lists (\tableofcontents and friends),
  * \footnote, and the floating inserts (\topinsert / \midinsert / \botinsert). */
private[parser] def registerFlowPrimitives(proc: Processor, handler: TypesetterHandler): Unit =
  val t = handler.typesetter

  // Simple commands (0 args)
  proc.registerPrimitive("newpage", SimplePrimitive(() => t.newpage()))

  // needspace {dim} - LaTeX's \needspace: end the paragraph, and if less than `dim` is left on the page, start a new
  // one, so the next `dim` of material — a heading and its first lines, the last items of a list — is not split from
  // itself by a page break. On a page holding nothing yet, or inside a box, there is nothing to break and it does
  // nothing. The room is \pageroom's, so footnotes and floats already on the page count against it.
  proc.registerPrimitive(
    "needspace",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val need = points(proc.evalSignedArgumentExpr(pos)).getOrElse(handler.error("\\needspace expects a dimension", pos))
        t.paragraph()
        t.mode match
          case page: PageMode if page.hasContent && page.roomForBox < need => t.newpage()
          case _                                                         =>
    },
  )

  // keeptogether {body} - set the body on one page: it is built as a \vbox at the current measure, a page break goes
  // before it if the room left is too little, and it goes on the page whole, so no break falls inside it — a listing
  // and the output box below it, a short table and its note. Nothing else about it changes: its lines stand as far
  // from the text around them as they would without the command (see KeptBox), and its footnotes, floats and marks go
  // to the page. A body taller than a whole page cannot be kept on one,
  // so it is set loose instead, breaking where it must, as it would have without the command. In a box (a \vbox, a
  // column) there is no page break to avoid, and the body is set as it stands.
  proc.registerPrimitive(
    "keeptogether",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.paragraph()
        val body = proc.readArgument(pos)
        t.vbox(null, null)
        proc.handler.uncaptured(processBodyBreakingInScope(proc, t, body))
        // the list as it stood before packing, its glue still flexible, for a body that must be set loose
        val raw = t.mode.asInstanceOf[Builder].list
        t.mode.exit match
          case vb: VerticalBox =>
            val (migrating, own) = vb.boxes.partition(KeptBox.migrates)
            val kept             = new KeptBox(own)

            t.mode match
              // nothing to space from or keep whole: a mark, a \vskip
              case page: PageMode if kept.firstLine.isEmpty => page.contributeList(raw)
              case page: PageMode                           => page.addKept(kept, migrating, raw)
              case _ =>
                if kept.firstLine.isEmpty then own.foreach(t.add) else t.add(kept)
                migrating.foreach(t.add)
          case _ =>
    },
  )
  proc.registerPrimitive("noindent", SimplePrimitive(() => t.noindent))
  proc.registerPrimitive("indent", SimplePrimitive(() => t.indent))

  // \endparenv ends a block that is part of the paragraph around it — a list — as LaTeX's \@endparenv does: it breaks
  // the open paragraph and leaves the indent off, so text written straight after the block continues the paragraph
  // flush, while text after a blank line is a new paragraph and indented. Unlike \noindent it opens no paragraph, so
  // the blank line that follows can still turn the indent back on (see TypesetterHandler.endParEnv).
  proc.registerPrimitive("endparenv", SimplePrimitive(() => handler.endParEnv()))

  // \leavevmode begins a paragraph if one is not open, respecting the running \indent state — TeX's macro of the
  // same name, made a primitive here. Use it before inline material that would otherwise strand on the vertical
  // list, chiefly a box (a paragraph led by a superscript or an \hbox) where a plain character would have left
  // vertical mode on its own. Horizontal glue and shifted boxes leave vertical mode themselves (see leaveVmode).
  proc.registerPrimitive("leavevmode", SimplePrimitive(() => t.leaveVmode))

  // \@ sets the space factor to 1000 where it stands (TeX's `\spacefactor1000`, LaTeX's \@): a period after it ends a
  // sentence even after a capital, whose code 999 would otherwise keep the space after the period ordinary — so
  // `written in C\@. Then` takes a sentence space. In vertical mode it does nothing; it begins no paragraph. See
  // SpaceFactor.
  proc.registerPrimitive(
    "@",
    SimplePrimitive(() =>
      t.mode match
        case h: HorizontalMode => h.spaceFactorReset()
        case _                 =>,
    ),
  )

  // \frenchspacing turns sentence spaces off for the rest of the group — every typed space is the ordinary interword
  // space, after a period too — and \nonfrenchspacing turns them back on (the default). Both set the `frenchspacing`
  // parameter, as plain TeX's macros of the same names set the \sfcode table.
  proc.registerPrimitive("frenchspacing", SimplePrimitive(() => t.set("frenchspacing", 1.0)))
  proc.registerPrimitive("nonfrenchspacing", SimplePrimitive(() => t.set("frenchspacing", 0.0)))

  // \strut adds an invisible box one baselineskip tall (and zero wide) to the current line, so the line keeps a
  // regular height and depth no matter its glyphs — TeX's \strut. In vertical mode it begins a paragraph first.
  proc.registerPrimitive("strut", SimplePrimitive(() => { t.leaveVmode; t.add(t.strut) }))

  // \nointerlineskip suppresses the interline glue before the next box on the vertical list, and only that one —
  // plain TeX's `\prevdepth-1000pt`. Like \prevdepth it belongs to a vertical list: inside \noalign it reaches the
  // list the table's rows go to; in a paragraph or an \hbox it is an error, as TeX's "Improper \prevdepth" is.
  proc.registerPrimitive(
    "nointerlineskip",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case _: VerticalMode | _: HAlignMode => t.add(new IgnoreDepth)
          case _ => handler.error("\\nointerlineskip belongs between boxes on a vertical list, not in a line", pos)
    },
  )

  // \offinterlineskip turns interline glue off for the rest of the group: boxes on a vertical list then stack with
  // nothing between them, as plain TeX's `\lineskip0pt \lineskiplimit\maxdimen` makes every gap take the zero
  // \lineskip. Plain also sets \baselineskip to -1000pt, which only guarantees the same outcome; texish leaves
  // baselineskip alone because \strut is sized from it, and a strutted \halign is what \offinterlineskip is for.
  proc.registerPrimitive(
    "offinterlineskip",
    SimplePrimitive(() => {
      t.set("lineskip", Glue(0))
      t.set("lineskiplimit", 16383.99998)
    }),
  )

  // \par ends the current paragraph — the explicit form of the blank line that ordinarily breaks a
  // paragraph in the source. It ends the open paragraph (the same break \eject and the vertical glue
  // commands trigger) so a following run starts a fresh one; where no paragraph is open it does nothing.
  // Useful inside a macro, or anywhere a literal blank line would be awkward, as in TeX.
  proc.registerPrimitive("par", SimplePrimitive(() => t.paragraph()))

  // Paragraph writing direction. \rtl sets a right-to-left base — the paragraph flushes right and its
  // words read right to left, with embedded Latin and numbers handled by the bidirectional algorithm —
  // and \ltr restores the default left-to-right base. Like \leftskip, the setting persists until changed.
  proc.registerPrimitive("rtl", SimplePrimitive(() => t.set("pardir", 1.0)))
  proc.registerPrimitive("ltr", SimplePrimitive(() => t.set("pardir", 0.0)))
  proc.registerPrimitive("cr", SimplePrimitive(() => t.op("newLine")))
  proc.registerPrimitive("hfil", SimplePrimitive(() => { t.leaveVmode; t.fil }))
  proc.registerPrimitive("hfill", SimplePrimitive(() => { t.leaveVmode; t.fill }))
  proc.registerPrimitive("hss", SimplePrimitive(() => { t.leaveVmode; t.add(InfGlue) }))

  // \ldots / \dots — a text ellipsis (the … glyph) or, in math, low dots. The math font carries no … glyph
  // (unlike the centred \cdots, which keeps its own), so the low dots are built from three period glyphs spaced a
  // little apart and set as one inner atom. \ldots is always low; \dots is context-sensitive like amsmath's — it
  // sets the centred \cdots when an operator or relation follows (a + \dots + z) and low dots otherwise (a, \dots, z).
  def addLowDots(m: MathMode): Unit =
    def dot = m.mathFont.glyphBox('.'.toInt)
    def gap = HSpaceBox(m.mathFont.size * 2.0 / 18.0)
    m.addNode(MathAtom(MathClass.Inner, HBox(Vector(dot, gap, dot, gap, dot))))

  // Whether the next input token is a binary operator or a relation — the case amsmath's \dots sets with centred
  // dots. The classification reuses the math symbol table: the first character of a text run, or a whole
  // control-sequence symbol, is looked up and its atom class inspected.
  def nextIsBinOrRel(proc: Processor, m: MathMode): Boolean =
    def binRel(node: Option[MathNode]): Boolean = node match
      case Some(a: MathAtom) => a.cls == MathClass.Bin || a.cls == MathClass.Rel
      case _                 => false
    proc.skipSpaces() // a space is insignificant in math, so look past it to the next real token
    proc.hasMoreTokens && (proc.peekToken() match
      case Token.Text(s, _) =>
        binRel(s.dropWhile(_.isWhitespace).headOption.flatMap(c => MathSymbols.charNode(m.mathFont, c.toInt)))
      case Token.ControlSeq(name, _) => binRel(MathSymbols.commandNode(m.mathFont, name))
      case _                         => false)

  proc.registerPrimitive(
    "ldots",
    new Primitive with FixedText {
      def text = "…" // in text; math mode builds its own atom and is not a value
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case m: MathMode => addLowDots(m)
          case _           => handler.text("…")
    },
  )
  proc.registerPrimitive(
    "dots",
    new Primitive with FixedText {
      def text = "…"
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case m: MathMode => if nextIsBinOrRel(proc, m) then m.addCommand("cdots") else addLowDots(m)
          case _           => handler.text("…")
    },
  )

  // The vertical glue commands end an open paragraph first, as in TeX: \vfill issued mid-paragraph would
  // otherwise add its glue to the paragraph itself, where it sets as horizontal space inside the last line and
  // the vertical list never sees it.
  proc.registerPrimitive(
    "vfil",
    SimplePrimitive(() => {
      t.paragraph()
      t.fil
    }),
  )
  proc.registerPrimitive(
    "vfill",
    SimplePrimitive(() => {
      t.paragraph()
      t.fill
    }),
  )
  proc.registerPrimitive(
    "vss",
    SimplePrimitive(() => {
      t.paragraph()
      t.add(InfGlue)
    }),
  )

  // \nobreak forbids a page break at this point; \eject ends the paragraph and forces one (\vfill\eject fills
  // the rest of the page first). Both are penalties under the hood — see \penalty.
  proc.registerPrimitive("nobreak", SimplePrimitive(() => t.add(Penalty(Penalty.Inhibit))))

  // \addpenalty {n} puts a penalty ABOVE the space at the foot of the vertical list rather than after it, as LaTeX's
  // \addpenalty does, so the space stays as it was and the penalty decides whether a page may end above it. Where
  // LaTeX's handles the one skip its \addvspace leaves, texish does not merge consecutive spaces, so this goes above
  // the whole run of them — a listing's space below and its environment's after it — and above any labels, marks and
  // anchors among them. `\addpenalty{10000}` written after a block has ended keeps what follows with the block's last
  // line, spacing unchanged; the solutions package keeps an exercise's "(Solution on page N.)" with it so. Inside a
  // paragraph or a horizontal box there is no vertical list, and it does nothing. (The page builder leaves a space
  // that overflows waiting for the next box, so the space is still there to go below the penalty — see PageMode.add.)
  proc.registerPrimitive(
    "addpenalty",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        evalArg(proc, pos) match
          case Value.Num(n) =>
            t.mode match
              case v: VerticalMode =>
                var i = v.length
                while i > 0 && (v.boxAt(i - 1) match
                    case _: Glue | _: VSpaceBox => true
                    case b                      => Breakpoint.bookkeeping(b)
                  )
                do i -= 1
                v.insert(i, Penalty(n.toInt))
              case _ =>
          case _ => handler.error("\\addpenalty expects a number", pos)
    },
  )

  proc.registerPrimitive(
    "eject",
    SimplePrimitive(() => {
      t.paragraph()
      t.add(Penalty(Penalty.Force))
    }),
  )

  // shipout {material} - set the material as an hbox and ship it at once as a page of its own, its top-left at the
  // page's top-left corner: no margins, no running head or foot, and no advance of the folio (pageno). Like TeX's
  // \shipout it bypasses the page builder, so whatever is still on the galley waits for the next page; a caller
  // that wants the page to stand alone ends the current one first with \eject. A full-page drawing is a \picture
  // width:\paperwidth height:\paperheight inside it, and what the drawing puts beyond the page's edges is cut off by
  // the sheet. The book package's \frontcover is built on it.
  proc.registerPrimitive(
    "shipout",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val body = proc.readArgument(pos)
        t.hbox(null)
        proc.handler.uncaptured(proc.processTokenList(body))
        t.mode.exit match
          case b: Box => t.shipFrame(b)
          case null   =>
    },
  )

  // mark - 1 arg: label this point in the document; as pages ship, topmark/firstmark/botmark track which
  // labels each page covers, so a running header can show e.g. "\the\firstmark — \the\botmark", and headmark
  // the label in force at the page's top
  proc.registerPrimitive(
    "mark",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.add(MarkBox(titleArg(proc, pos)))
    },
  )

  // submark - 1 arg: the same, in a second, independent stream, read back as topsubmark/firstsubmark/botsubmark.
  // Two streams are what a two-sided running head needs: a book marks the chapter with \mark and the section with
  // \submark, and its head then names the chapter on the verso and the section on the recto, as LaTeX's
  // \leftmark and \rightmark do. Neither stream disturbs the other, so a chapter clears the section showing under
  // it by issuing an empty \submark itself.
  proc.registerPrimitive(
    "submark",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.add(MarkBox(titleArg(proc, pos), sub = true))
    },
  )

  // \label - 1 arg: bind a name to the current reference point so a later \ref/\pageref/\autoref/\nameref can name
  // its number, page, kind and title. The reference text is whatever `currentlabel` holds right now — a sectioning
  // command sets it to the section number, just as LaTeX's \refstepcounter sets \@currentlabel — captured here so a
  // counter that steps afterwards does not change it. `currentlabeltype` (the display word \autoref prefixes, e.g.
  // "Section") and `currentlabelname` (the title \nameref prints) are captured the same way, each empty when no
  // surrounding command set it. The page is unknown until shipout, so an invisible LabelBox rides the vertical list
  // to the page the label lands on (see ReferenceTable / PageMode).
  //
  // A name labelled in two places in one pass is warned of, as LaTeX warns "Label multiply defined"; the later
  // declaration replaces the earlier, and every reference prints it. The place is where the \label and its name were
  // written, so one \label run twice — in a caption measured and then set, in a title captured and then set — is
  // one place, and a \label in a macro body is a different place for each name it is handed.
  proc.registerPrimitive(
    "label",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        def varText(name: String): String = t.get(name) match
          case Some(v) => Value.display(v)
          case None    => ""

        val arg     = proc.readArgument(pos)
        val name    = Value.display(proc.evalTokensExpr(stripOuterBraces(arg), pos))
        val site    = (pos +: arg.map(Token.pos)).filter(_ != null).toVector
        val text    = varText("currentlabel")
        val kind    = varText("currentlabeltype")
        val refName = varText("currentlabelname")

        if t.references.declaredElsewhere(name, site) then
          def shown(e: String) = if e.isEmpty then "nothing" else s"'$e'"
          val first = shown(t.references.declaredText(name).getOrElse(""))
          t.warnAt(
            s"label '$name' is defined more than once, first as $first and again as ${shown(text)}; " +
              "every reference to it uses the last",
            null,
          )

        t.references.declare(name, text, kind, refName, site)
        t.add(new LabelBox(name))
    },
  )

  // Every cross-reference prints through this: in PDF output its text links to the label's destination (the
  // LabelBox), drawn in `linkcolor` when that is set and in the surrounding colour otherwise, since a printed book's
  // references look like its text. A label known only from \newlabel lives in another document, so its reference
  // is plain text — there is nothing here to jump to.
  def refOut(name: String, text: String, emit: String => Unit = handler.text): Unit =
    if t.references.isLocal(name) then
      handler.link(AnchorBox.labelDest(name), internal = true, handler.linkColor("linkcolor", None))(emit(text))
    else emit(text)

  def titleOut(title: String): Unit = handler.titleText(proc, title)

  // How deep the PDF outline goes: a contents line or bookmark at a level up to `outlinedepth` (default 1 — parts,
  // chapters and sections; 2 adds subsections) becomes an outline item.
  def inOutline(level: Int): Boolean =
    level <= t.get("outlinedepth").flatMap(Value.number).map(_.toInt).getOrElse(1)

  // \newlabel - 5 args (key, number, kind, title, page): declare a label this document does not contain, so a
  // reference to it still prints — a fascicle names chapters printed in another. The number is what \ref prints, the
  // kind the word \autoref puts before it ("Chapter"), the title what \nameref prints and the page what \pageref
  // prints; any may be empty. Every argument is read verbatim. A label the document's own text declares wins over
  // one declared here, and a reference to a declared label is not a link. `texish --write-labels` writes a file of
  // these lines from a full render, for the parts to \include.
  proc.registerPrimitive(
    "newlabel",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name   = Value.display(evalArg(proc, pos))
        val number = proc.readRawArgument(pos).trim
        val kind   = proc.readRawArgument(pos).trim
        val title  = proc.readRawArgument(pos).trim
        val page   = proc.readRawArgument(pos).trim

        t.references.declareExternal(name, number, kind, title, page)
    },
  )

  // \hyperlink - 2 args (destination, text): set the text as a link to a named destination in this document — one
  // placed with \hypertarget, or one the engine names (a label's is `ref:<label>`, a contents line's `<list>:<index>`,
  // which is how the contents and index link their page numbers). Drawn in `linkcolor`, or the surrounding colour.
  // In an expression it is just its text.
  proc.registerPrimitive(
    "hyperlink",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val dest = Value.display(evalArg(proc, pos))
        val body = proc.readArgument(pos)

        // in an expression a body of plain text is that text exactly — a folio such as 6-2 is not a subtraction
        val inner = body.filter { case Token.BeginGroup(_) | Token.EndGroup(_) => false; case _ => true }
        val plain = inner.forall { case Token.Text(_, _) | Token.Space(_, _) => true; case _ => false }

        if handler.outputSuppressed then
          if plain then
            val text = inner.map { case Token.Text(s, _) => s; case _ => " " }.mkString
            proc.setResult(Value.Text(text))
            handler.text(text) // still captured where text is being collected
          else proc.processTokenList(body)
        else handler.link(dest, internal = true, handler.linkColor("linkcolor", None))(proc.processTokenList(body))
    },
  )

  // \hypertarget - 2 args (name, text): place a named destination here for \hyperlink to jump to, then set the text.
  proc.registerPrimitive(
    "hypertarget",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        val body = proc.readArgument(pos)

        t.add(new TargetBox(name))
        proc.processTokenList(body)
    },
  )

  // \pdfbookmark [level:<n>] title: add an item to the PDF outline (the viewer's bookmark sidebar) here, with no
  // contents line — for a heading the contents leaves out, such as \chapter*. Level as for contents lines (part -1,
  // chapter 0, section 1; default 0), and only up to `outlinedepth`. Numbered headings need none: their contents
  // lines are outline items already.
  proc.registerPrimitive(
    "pdfbookmark",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts  = proc.readOptionalParams(pos)
        val level = opts.get("level").flatMap(Value.number).map(_.toInt).getOrElse(0)
        val title = titleArg(proc, pos)

        if inOutline(level) then t.add(new BookmarkBox(level, title))
    },
  )

  // The text a box sets: its characters in order, a space for each space.
  def boxText(b: Box): String = b match
    case c: CharBox     => c.text
    case l: LinkBox     => boxText(l.box)
    case h: HBox        => h.boxes.map(x => if x.isSpace then " " else boxText(x)).mkString
    case v: VerticalBox => v.boxes.map(boxText).mkString(" ")
    case _              => ""

  // \pdfinfo - 2 args (field, text): set a PDF document-information field — title, author, subject, keywords or
  // creator. The document package's \title and \author set the first two.
  proc.registerPrimitive(
    "pdfinfo",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val key  = Value.display(evalArg(proc, pos)).trim.toLowerCase
        val body = proc.readArgument(pos)

        // The text may be markup — a title holding a logo — so it is typeset, but at the end of the document and
        // into a box that is thrown away: set where \title is written, in the preamble, the box would start the
        // content (fixing the paper size before a \geometry) and the logo's boxes could reach the page. What the
        // box holds, its characters and its spaces, is the field's text.
        t.endHooks += { () =>
          val saved = handler.outputSuppressed
          handler.suppressOutput(false)
          t.hbox(null)
          t.enter()
          try proc.processTokenList(body)
          finally
            t.exit()
            handler.suppressOutput(saved)
          val box = t.mode.exit
          t.setInfo(key, if box eq null then "" else boxText(box).replaceAll("\\s+", " ").trim)
        }
    },
  )

  // \ref - 1 arg: print the reference text bound to a label (a section/figure number). Forward references resolve
  // on a later pass; until then, and for a name that was never labelled, it prints "??" — LaTeX's placeholder and
  // the cue to rerun.
  proc.registerPrimitive(
    "ref",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        val text = t.references.refText(name).getOrElse("??")

        proc.setResult(Value.Text(text))
        refOut(name, text)
    },
  )

  // \pageref - 1 arg: print the folio of the page a label sits on — the page as printed, the \thepage expansion when
  // that page shipped ("iv", "6-2"), not the bare pageno. Like \ref it shows "??" until a pass has shipped the page
  // that carries the label.
  proc.registerPrimitive(
    "pageref",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        val text = t.references.refFolio(name).getOrElse("??")

        proc.setResult(Value.Text(text))
        refOut(name, text)
    },
  )

  // \eqref - 1 arg: print a label's reference text wrapped in parentheses, the form amsmath uses for equation
  // numbers — "(3.2)". Like \ref it shows "(??)" until a forward reference resolves on a later pass.
  proc.registerPrimitive(
    "eqref",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        val text = s"(${t.references.refText(name).getOrElse("??")})"

        proc.setResult(Value.Text(text))
        refOut(name, text)
    },
  )

  def tiedOut(kind: String, rest: String): Unit = handler.tiedText(kind, rest)

  // \autoref - 1 arg: print a label's reference text with its kind word in front — "Section 3.2", "Figure 1". The
  // kind and number are tied, as LaTeX's hyperref ties them, so they never split across a line, and the kind word is
  // never hyphenated. The kind is the `currentlabeltype` captured at \label; when none was set (a bare \label) it
  // falls back to a plain \ref. The number resolves across passes like \ref.
  proc.registerPrimitive(
    "autoref",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        val text = t.references.refText(name).getOrElse("??")
        t.references.refKind(name).filter(_.nonEmpty) match
          case Some(kind) =>
            proc.setResult(Value.Text(s"$kind $text"))
            refOut(name, s"$kind $text", _ => tiedOut(kind, text))
          case None =>
            proc.setResult(Value.Text(text))
            refOut(name, text)
    },
  )

  // \autopageref - 1 arg: hyperref's "page 84": the word `pagename` (default "page") tied to the folio of the page a
  // label sits on, so the two never split across a line. Resolves across passes like \pageref.
  proc.registerPrimitive(
    "autopageref",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name  = Value.display(evalArg(proc, pos))
        val folio = t.references.refFolio(name).getOrElse("??")
        val word  = t.get("pagename").map(Value.display).map(_.trim).filter(_.nonEmpty).getOrElse("page")

        proc.setResult(Value.Text(s"$word $folio"))
        refOut(name, s"$word $folio", _ => tiedOut(word, folio))
    },
  )

  // \nameref - 1 arg: print the title bound to a label (the section heading or caption text), not its number. Uses
  // the `currentlabelname` captured at \label, and shows "??" when there is none.
  proc.registerPrimitive(
    "nameref",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val name = Value.display(evalArg(proc, pos))
        val text = t.references.refName(name).getOrElse("??")

        proc.setResult(Value.Text(if proc.readingTitle then text else AnchorBox.titleValue(text)))
        refOut(name, text, titleOut)
    },
  )

  // \addcontentsline - 4 args (list, level, number, title): note this point for a named contents list ("toc", "lof",
  // "lot"). Like a label its page is learned at shipout, via an invisible TocMarkBox; a sectioning or caption command
  // issues one so the entry's folio is the page its heading or float starts on.
  proc.registerPrimitive(
    "addcontentsline",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val list   = Value.display(evalArg(proc, pos))
        val level  = argInt(proc, pos)
        val number = Value.display(evalArg(proc, pos))
        val title  = titleArg(proc, pos)

        t.add(new TocMarkBox(list, level, number, title, list == "toc" && inOutline(level)))
    },
  )

  // \tocentry - 3 args (level, number, title): note this point for the table of contents — \addcontentsline into the
  // "toc" list. A sectioning command issues one so the entry's folio is the page its heading starts on.
  proc.registerPrimitive(
    "tocentry",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val level  = argInt(proc, pos)
        val number = Value.display(evalArg(proc, pos))
        val title  = titleArg(proc, pos)

        t.add(new TocMarkBox("toc", level, number, title, inOutline(level)))
    },
  )

  // \tableofcontents / \listoffigures / \listoftables - 0 args: replay the entries collected for one named list on
  // the previous pass. The engine owns the collection and the iteration; the document language owns the look, through
  // a format macro it must define — \tocformat / \lofformat / \lotformat, each called once per entry as
  // macro{level}{number}{title}{page}, where page is the folio as printed (the \thepage expansion when the entry's
  // page shipped). On the first pass a list is empty, so this emits nothing and the contents simply appear once the
  // document has been set through.
  //
  // The page each line is handed is a \hyperlink to the line's TocMarkBox, so in PDF output a contents page number
  // jumps to its heading; it sets exactly as the bare folio would.
  def pageLink(list: String, index: Int, folio: String): String =
    s"\\hyperlink{${t.references.entryDest(list, index)}}{$folio}"

  def contentsListPrimitive(list: String, formatMacro: String): Primitive =
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val entries = t.references.list(list)

        if entries.nonEmpty then
          val src = entries.zipWithIndex
            .map((e, i) => s"\\$formatMacro{${e.level}}{${e.number}}{${e.title}}{${pageLink(list, i, e.folio)}}")
            .mkString

          proc.processContent(src)
    }

  proc.registerPrimitive("tableofcontents", contentsListPrimitive("toc", "tocformat"))
  proc.registerPrimitive("listoffigures", contentsListPrimitive("lof", "lofformat"))
  proc.registerPrimitive("listoftables", contentsListPrimitive("lot", "lotformat"))

  // \contentslist - 2 args (list, format-macro): the general form of \tableofcontents. Replays the entries collected
  // for any named list — the name passed to \addcontentsline — through a format macro named at the call site, invoked
  // once per entry as macro{level}{number}{title}{page}, exactly as \tableofcontents drives \tocformat. A document
  // that keeps several independent contents lists (a separate table of contents per language, say) files into each
  // with \addcontentsline and replays each with its own \contentslist. Like the built-in lists it emits nothing on
  // the first pass, when no entries have been collected yet.
  proc.registerPrimitive(
    "contentslist",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val list        = Value.display(evalArg(proc, pos))
        val formatMacro = Value.display(evalArg(proc, pos))
        val entries     = t.references.list(list)

        if entries.nonEmpty then
          val src = entries.zipWithIndex
            .map((e, i) => s"\\$formatMacro{${e.level}}{${e.number}}{${e.title}}{${pageLink(list, i, e.folio)}}")
            .mkString

          proc.processContent(src)
    },
  )

  // \indexlist - [group:<macro>] 2 args (list, format-macro): the index form of \contentslist. Where \contentslist
  // replays a named list line by line in document order, an index wants the same entries gathered: one line per
  // distinct term, in order, carrying every page the term was written on. Each entry's title is read in makeindex's
  // syntax — `key@display`, `main!sub`, `|encap`, `|(` and `|)`, `|see{…}`; IndexBuilder says how — and the format
  // macro is called once per term and once per subterm, a term before its subterms, as
  // macro{level}{number}{display}{pages}: the same four-argument shape \contentslist uses, with `level` the depth
  // (1 for a main entry, 2 for a subentry, …), `display` the term as it prints, markup and all, and `pages` the
  // term's page list as source to set — folios as printed (the \thepage expansion when each page shipped), in the
  // order the pages were printed (entries are recorded as their pages ship, so that is the physical sequence
  // whatever \pageno did), each once, consecutive ones merged into ranges, encapsulated ones set through their
  // command, and cross-references last. A term with only subterms has empty pages. `number` is whatever the first
  // entry of the term carried (empty, for an \index that files no number).
  //
  // With group:<macro>, that macro is called as macro{heading} ahead of the first main entry of each letter group —
  // the initial letter, or `Numbers` / `Symbols` — which is where an index puts its letter headings.
  //
  // Like every contents list it reads the previous pass's collection, so an index emits nothing on the first pass.
  proc.registerPrimitive(
    "indexlist",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts        = proc.readOptionalParams(pos)
        val groupMacro  = opts.get("group").map(Value.display).filter(_.nonEmpty)
        val list        = Value.display(evalArg(proc, pos))
        val formatMacro = Value.display(evalArg(proc, pos))
        val entries     = t.references.list(list)

        if entries.nonEmpty then
          val refs = entries.zipWithIndex.map { (e, i) =>
            (e.title, IndexBuilder.Ref(IndexBuilder.Encap.Page(""), e.folio, e.number, i))
          }
          val src  = new StringBuilder
          var last = Option.empty[String]

          for line <- IndexBuilder.lines(refs, Some(i => t.references.entryDest(list, i))) do
            for gm <- groupMacro; g <- line.group if !last.contains(g) do
              src ++= s"\\$gm{$g}"
              last = Some(g)

            src ++= s"\\$formatMacro{${line.level}}{${line.number}}{${line.display}}{${line.pages}}"

          proc.processContent(src.toString)
    },
  )

  // \marginalnote - 3 args (offset, width, body): set the body in the margin beside the line it was written in. The
  // body is typeset immediately into a vertical box of the given width and rides the vertical list as a zero-size
  // item (see MarginalBox), so the line it annotates is set, and the page broken, exactly as if the note were not
  // there. `offset` is measured from the left edge of the text block — \hsize plus a gap puts the note in the right
  // margin, a negative offset puts it in the left — and an optional `rise:` lifts the note above the point where it
  // lands, a rise of one baseline levelling its first line with the line it annotates. The document language's
  // \marginpar is the everyday form, which is where the outer-margin choice of a two-sided document is made.
  proc.registerPrimitive(
    "marginalnote",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val opts   = proc.readOptionalParams(pos)
        val rise   = opts.get("rise").flatMap(points).getOrElse(0.0)
        val offset = points(evalArg(proc, pos)).getOrElse(0.0)
        val width  = points(evalArg(proc, pos)).getOrElse(0.0)
        val body   = proc.readArgument(pos)

        // typeset now, in its own scope and its own measure, exactly as a float's body is: the note is detached, so
        // neither its font and spacing changes nor a \noindent inside it may flow back into the running text
        val savedIndent = t.indentParagraph
        val savedHsize  = t.getNumber("hsize")

        t.enter()
        t.set("hsize", width)
        t.vbox()
        processBodyBreakingInScope(proc, t, body)

        val content = t.mode.exit

        t.exit()
        t.set("hsize", savedHsize)
        t.indentParagraph = savedIndent

        if content ne null then t.add(new MarginalBox(content, offset, rise))
    },
  )

  // footnote - an optional [marker] then 1 body arg: a raised marker in the running text, with the body typeset at
  // the foot of whatever page the marker lands on. With no [marker] the note auto-numbers (a running counter in
  // `footnoteno`); with an explicit [marker] that content is the caller instead — a letter, a symbol, an italic
  // sigil — and the counter is left alone, so a document can follow a translation's own scheme (Louis Segond's
  // per-passage italic letters, say) rather than one global sequence. The body is typeset immediately, at
  // footnotesize, into a block that rides the vertical list as a zero-size insert (see InsertBox); the page builder
  // counts its height against the page and moves it below the separator rule at shipout.
  proc.registerPrimitive(
    "footnote",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val markerToks = readBracketTokens(proc)
        val body       = proc.readArgument(pos)
        val auto       = markerToks.isEmpty
        val n          = if auto then t.getNumber("footnoteno").toInt + 1 else 0

        if auto then t.set("footnoteno", n.toDouble)

        val textFont = t.currentFont
        val noteFont = t.makeFont(textFont.typeface, textFont.size * t.getNumber("footnotescale"), textFont.style)

        // Build the marker: the running number when auto, otherwise the given content typeset in the note font.
        // The foot entry opens with the same marker, so `label` reproduces it in the note's own paragraph.
        def markerBox(): Box =
          t.enter()
          t.currentFont = noteFont
          t.hbox(null)
          markerToks match
            case Some(toks) => proc.processTokenList(toks)
            case None       => t.add(t.charBox(n.toString))
          val b = t.mode.exit
          t.exit()
          b

        t.leaveVmode add ShiftBox(markerBox(), -textFont.size / 3)

        // the body is typeset now, into its own vertical box at the footnote size, behind a "N." prefix; the
        // scope brackets the font switch and its dependent spacing so the surrounding text resumes unaffected
        t.enter()
        t.currentFont = noteFont
        t.set("baselineskip", Glue(noteFont.size * t.getNumber("footnoteleading")))
        t.setInterwordSpacing(noteFont)
        // The note is set on its own measure, flush at the foot, whatever the indentation of the line the marker
        // fell on — a marker inside a poetry line, a list item or a quotation must not carry that block's
        // leftskip / indent into the note. The scope above restores them for the surrounding text.
        t.set("leftskip", ZeroGlue)
        t.set("rightskip", ZeroGlue)
        t.set("parindent", 0.0)
        t.set("hangindent", 0.0)
        // Colour is context too: a marker that fell inside coloured text (red words of Jesus, say) must not tint
        // the note at the foot. Reset to the document's own pen — not a fixed black, which would be invisible on
        // a document set in light ink — so the note reads in body colour whatever coloured span the marker sat
        // in. The scope restores the surrounding colour for the text after the marker.
        t.currentColor = t.documentColor
        // A note set solid has no room for a tall glyph: an accented capital on a wrapped line would trip the
        // \lineskip floor and open the line above it, just as it did between notes. Disable the floor inside the
        // note so every line sits exactly a footnote-leading below the last, the accent tucking into the line above.
        t.set("lineskiplimit", -1.0e6)
        t.vbox()
        // the foot entry opens with the same marker as the in-text mark: "N." when auto-numbered, else the caller
        t.noindent
        markerToks match
          case Some(toks) => proc.processTokenList(toks)
          case None       => t.add(t.charBox(s"$n."))
        t.add(t.getGlue("spaceskip"))
        // a footstrut holds the first line to a full footnote-baselineskip height, so its baseline sits the same
        // distance below the separator rule (and below the note before it) whatever the note's opening glyphs are
        t.add(t.strut)
        processBodyBreakingInScope(proc, t, body)

        val note = t.mode.exit

        t.exit()

        // The note carries its own leading so consecutive footnotes stack a footnote-baselineskip apart, tighter
        // than the body — the same footnoteleading used within a note, not the body's 1.2.
        if note ne null then t.start add InsertBox(note, noteFont.size * t.getNumber("footnoteleading"))
    },
  )

  // topinsert / midinsert / botinsert - an optional [htb] placement spec then 1 body arg: a block (a figure, a
  // table) that detaches from the running text and floats to a page edge. The body is typeset immediately into its
  // own vertical box, which rides the vertical list as a zero-size float (see FloatBox); the page builder counts its
  // height against the page and, at shipout, lifts a top float above the body or sinks a bottom float below the
  // footnotes. The spec (any of h=here, t=top, b=bottom, order significant) overrides the command's default: a
  // here-preferring float stays inline where it sits if the page can still hold it, otherwise falls to its next edge.
  def floatPrimitive(default: String): Primitive =
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val spec = readPlacementSpec(proc).filter(_.nonEmpty).getOrElse(default)
        val body = proc.readArgument(pos)

        // the body is typeset now, into its own vertical box; the scope brackets any font or spacing changes the
        // body makes so the surrounding text resumes unaffected. The indent flag is bracketed too: a float is
        // detached, so a \noindent inside it (a caption opens with one) must not flow out and flush the paragraph
        // that follows the float in the running text.
        val savedIndent = t.indentParagraph
        t.enter()
        t.vbox()
        processBodyBreakingInScope(proc, t, body)

        val content = t.mode.exit

        t.exit()
        t.indentParagraph = savedIndent

        // contributed to the current list directly: between paragraphs that is the vertical list (a float is a
        // zero-size control item, so no interline glue attaches), and inside a paragraph it rides the line and
        // migrates out to the vertical list with the other migrating items
        if content ne null then t.add(new FloatBox(content, spec.toList))
    }

  proc.registerPrimitive("topinsert", floatPrimitive("t"))
  proc.registerPrimitive("midinsert", floatPrimitive("ht"))
  proc.registerPrimitive("botinsert", floatPrimitive("b"))
