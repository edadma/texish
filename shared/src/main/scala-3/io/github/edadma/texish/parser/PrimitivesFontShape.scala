package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.texish.*

/** Font-shape and decorated-box primitives: the shape-wrapping commands (\bold / \italic / \smallcaps /
  * \slanted), the shape and family declarations (\itshape / \bfseries / \rmfamily / …), the role-text
  * forms (\mono / \sans / \serif), \glyphwidth, text scripts (\textsub / \textsup), verbatim and code
  * (\verb / \code), \underline, and the framing and transform boxes (\fbox / \colorbox / \rotatebox /
  * \scalebox / \resizebox / \raisebox and friends). */
private[parser] def registerFontShapePrimitives(proc: Processor, handler: TypesetterHandler): Unit =
  val t = handler.typesetter

  // The shape-wrapping commands (\bold / \italic / \smallcaps / \slanted), each taking one body argument. The
  // switch runs inside its own scope: re-selecting a font also refreshes the glue parameters that track it
  // (\baselineskip, \spaceskip), and without the enclosing scope those writes — from both the switch and the
  // restore — would land in the surrounding scope, silently replacing a document's own leading. The body's
  // braces open a further scope of their own, as at any { } in the input.
  def shapeText(name: String, switch: Typesetter => Unit): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          val body = proc.readContentArgument(pos)
          // a line break before the command is a space in the font around it, not in the span's (see \mono below)
          if !t.mode.isInstanceOf[MathMode] then handler.flushPendingSpace()
          t.enter()
          switch(t)
          handler.withShortSpanTied(body, "shapebreaklimit", 0)(proc.processTokenList(body))
          t.exit()
      },
    )

  shapeText("bold", _.bold())
  shapeText("italic", _.italic())
  shapeText("smallcaps", _.smallcaps())
  shapeText("allsmallcaps", _.allsmallcaps())
  // \slanted sets its content in the slanted (oblique) shape, the upright body face sheared rather than the
  // separately-drawn italic. The shape axis: \slanted and \italic both flip it, so this is the text-mode
  // partner of \italic for a face that has a slanted cut (Latin Modern Roman does).
  shapeText("slanted", _.slanted())

  // Font-shape and -series declarations (LaTeX \itshape / \bfseries / …). Unlike \italic{…} and \bold{…}, which
  // wrap an argument, these flip the current font for the *rest of the enclosing group* and take no argument. Font
  // state is saved on every group open and restored on close (Typesetter.enter/exit), so a declaration reverts at
  // the closing brace — or at an environment's \end, which closes a group too. That is what lets an environment set
  // its whole body in one shape: `\newenvironment thm {\bfseries Theorem.\ \itshape}{}` leaves the body italic and
  // the heading bold, both reverting at \end. The on-switches add a style; the resets remove one (\upshape clears the
  // shape axis — italic and small caps — and \mdseries clears the bold weight); \normalfont returns to the plain face.
  def declarePrimitive(name: String, switch: Typesetter => Unit): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit = switch(t)
      },
    )

  declarePrimitive("itshape", _.italic())
  declarePrimitive("slshape", _.slanted())
  declarePrimitive("bfseries", _.bold())
  declarePrimitive("scshape", _.smallcaps())
  declarePrimitive("allscshape", _.allsmallcaps())
  declarePrimitive("upshape", _.removeStyle("italic", "slanted", "smallcaps", "allsmallcaps"))
  declarePrimitive("mdseries", _.nobold())
  declarePrimitive("normalfont", t => { t.removeStyle("italic", "slanted", "bold", "smallcaps", "allsmallcaps"); t.serif() })

  // Family-role declarations (LaTeX \rmfamily / \sffamily / \ttfamily). These flip the family-role axis for the
  // rest of the group, selecting the roman, sans-serif or typewriter member of the current super-family while
  // keeping the weight and slope — so \bfseries\ttfamily is bold typewriter when that cut exists.
  declarePrimitive("rmfamily", _.serif())
  declarePrimitive("sffamily", _.sans())
  declarePrimitive("ttfamily", _.mono())

  // \mono / \sans / \serif - 1 body arg: set the content in the typewriter, sans-serif or roman member of the
  // current super-family, at the current size and keeping the weight and slope. The switch is scoped, so the text
  // resumes in the previous font afterwards; the interword space is reset to the chosen cut's own space (the mono
  // face is fixed-width, the others proportional). \mono is the common case — inline code, file names, URLs.
  //
  // In a formula they set text, exactly as \text{\mono{…}} does: the argument is set in a text box in that face and
  // enters the math list as an Ord atom, so $100 \times \mono{people}$ puts code-face "people" in the formula. (Before
  // 0.34.8 the switch changed the text font a formula ignores, and the letters came out as math italic.)
  //
  // A \mono span of at most `monobreaklimit` characters (default 20, spaces counted; 0 turns it off) is never broken
  // across lines: its spaces are set as ties. A longer one may still break at a space.
  val MonoBreakLimit = 20.0
  def roleText(name: String, switch: Typesetter => Font): Primitive =
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val body = proc.readContentArgument(pos)
        t.mode match
          case parent: MathMode =>
            proc.pushBack((Token.BeginGroup(pos) +: Token.ControlSeq(name, pos) +: body) :+ Token.EndGroup(pos))
            buildBox(proc, t, vertical = false, top = false, pos) match
              case b: Box => parent.add(b)
              case null   =>
          case _ =>
            // A line break before the span is an interword space of the text around it. Left pending, it was set
            // by the span's first character, after the switch — so `and⏎\mono{2>}` put a monospace space (half an
            // em, rigid) before the code instead of the text face's, a visibly wider gap than its neighbours.
            handler.flushPendingSpace()
            t.enter()
            val font = switch(t)
            t.setInterwordSpacing(font)
            // A short span never breaks inside: `7 > 6` or `x != 0` split over two lines reads as two pieces of
            // code. \mono's limit is `monobreaklimit` characters (default 20); \sans and \serif follow the shape
            // spans' `shapebreaklimit` (default 0, off).
            if name == "mono" then handler.withShortSpanTied(body, "monobreaklimit", MonoBreakLimit)(proc.processTokenList(body))
            else handler.withShortSpanTied(body, "shapebreaklimit", 0)(proc.processTokenList(body))
            t.exit()
    }
  proc.registerPrimitive("mono", roleText("mono", _.mono()))
  proc.registerPrimitive("sans", roleText("sans", _.sans()))
  proc.registerPrimitive("serif", roleText("serif", _.serif()))

  // \ttdefault{family} / \sfdefault{family} - name the typewriter and sans-serif families that \mono / \ttfamily
  // and \sans / \sffamily fall back to when the current typeface carries no such member of its own, the way
  // LaTeX's \ttdefault / \sfdefault name a code and sans family independent of the text family. So a document set
  // in EB Garamond can put its inline code in JetBrains Mono with \ttdefault{jetbrains}; Latin Modern is the
  // default for each. The named family may be a super-family with a mono/sans member (Latin Modern) or a
  // standalone monospaced family whose plain cut is the typewriter (JetBrains Mono) — both resolve. A family that
  // has its own such member still uses that member; the default applies only where one is missing.
  def familyDefault(name: String, set: (Typesetter, String) => Unit): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          val fam = Value.display(proc.evalArgumentExpr(pos))
          if t.hasTypeface(fam) then set(t, fam)
          else handler.error(s"\\$name: typeface '$fam' is not loaded", pos)
      },
    )
  familyDefault("ttdefault", (t, f) => t.monoDefaultTypeface = f)
  familyDefault("sfdefault", (t, f) => t.sansDefaultTypeface = f)

  // \glyphwidth{typeface}{size}{codepoint} - the width of one glyph's inked image, in points, at the given size:
  // the distance from the glyph's origin to the right edge of its ink (x-bearing + ink width). Returns a number
  // for \set / \calc, so a drawing can size itself to a real glyph rather than a guessed constant — the music
  // package reads a notehead's width this way to seat a stem on its right edge whatever the music font.
  //
  // \glyphheight and \glyphdepth are its vertical companions, with the same three arguments: how far the glyph's
  // ink reaches above its baseline, and how far below it (0 for a glyph that sits on the baseline). Together they
  // let a drawing seat a glyph against something else by the glyph's real extent rather than by numbers copied
  // from one font's metadata, so it stays right when the font is changed.
  def glyphMetric(name: String, measure: TextExtents => Double): Unit =
    proc.registerPrimitive(
      name,
      new Primitive {
        def execute(proc: Processor, pos: CharReader): Unit =
          val face = Value.display(proc.evalArgumentExpr(pos))
          val size = num1(proc, pos)
          val cp   = num1(proc, pos).toInt
          val font = t.makeFont(face, size, Set.empty[String])
          val rf   = font.renderFont.asInstanceOf[t.RenderFont]
          val ext  = t.glyphExtents(rf, t.glyphIndex(rf, cp))
          // Through valueResult, so what is typeset is the value's own display: a Double's toString writes a
          // measured 6 as "6.0", where every other numeric primitive writes "6".
          valueResult(proc, Value.Num(measure(ext)))
      },
    )
  // Extents follow the usual raster convention, y growing downward: yBearing is the (negative) offset from the
  // baseline to the ink's top, and height the ink's full height.
  glyphMetric("glyphwidth", ext => ext.xBearing + ext.width)
  glyphMetric("glyphheight", ext => math.max(0.0, -ext.yBearing))
  glyphMetric("glyphdepth", ext => math.max(0.0, ext.height + ext.yBearing))

  // \char{codepoint} - the character with that Unicode codepoint, set as text in the current font exactly as if it
  // had been typed. For a character that is awkward or impossible to type in source — a private-use music symbol,
  // a combining mark — so it can be set inside ordinary text and boxes, measured with them, and kerned like them.
  proc.registerPrimitive(
    "char",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val cp = num1(proc, pos).toInt
        if !Character.isValidCodePoint(cp) then handler.error(s"\\char: $cp is not a Unicode codepoint", pos)
        else handler.text(String(Character.toChars(cp)))
    },
  )

  // textsub / textsup - 1 body arg: a text subscript or superscript. The body is set in a smaller version of
  // the current font — scriptScale of its size — and its box is shifted below (sub) or above (sup) the baseline.
  // The size is derived from the current font, so a script adapts to the body size rather than a fixed point
  // size: H\textsub{2}O, the 1\textsup{st}, a chemical formula's atom counts. A box, so it stays attached to the
  // preceding character with no interword space.
  def scriptPrimitive(drop: Boolean): Primitive =
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val body = proc.readContentArgument(pos)
        val base = t.currentFont
        t.enter()
        t.currentFont = t.makeFont(base.typeface, base.size * scriptScale, base.style)
        t.hbox(null)
        proc.processTokenList(body)
        val box = t.mode.exit
        t.exit()
        if box ne null then
          val shift = if drop then base.size * subDrop else -(base.size * supRise)
          // a script is a shifted box, i.e. horizontal material: in vertical mode it opens a paragraph rather than
          // stranding on the vertical list, so a paragraph led by a superscript (a verse number, a footnote-style
          // mark) sets with the running indent.
          t.leaveVmode
          handler.addBox(new ShiftBox(box, shift))
    }
  proc.registerPrimitive("textsub", scriptPrimitive(drop = true))
  proc.registerPrimitive("textsup", scriptPrimitive(drop = false))

  // \verb<delim>…<delim> - inline verbatim. The character right after \verb is the delimiter; everything up to its
  // next occurrence is set literally in the typewriter face, with no comment, escape, active-character or macro
  // processing — so \verb|a_b//c| reproduces those characters exactly. Like LaTeX's \verb, it must be written on the
  // input directly (its text is read raw from the tokenizer), not produced by a macro.
  proc.registerPrimitive(
    "verb",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val s = proc.readVerb(pos)
        // verbatim text is text: in vertical mode it opens a paragraph, as a typed character would, rather than
        // stranding on the vertical list as a line of its own ahead of the paragraph it begins
        t.leaveVmode
        handler.flushPendingSpace()
        // the mono switch runs in its own scope, like the shape wrappers: selecting a font refreshes the
        // glue parameters that track it, and those writes must not survive into the surrounding text
        t.enter()
        t.mono()
        val box = new CharBox(t, s, t.currentFont, t.currentColor)
        t.exit()
        handler.addBox(box)
    },
  )

  // \code[language]{raw body} - typeset a code listing. The body is read raw (so backslashes, braces and // all
  // survive), set in the JetBrains Mono code face, one source line per output line. With a [language] it is
  // syntax-highlighted using that language's TextMate grammar — a `language.tmLanguage.json` beside the document
  // or in an installation's grammars/ folder, else the bundled one — and the current theme (\set codetheme);
  // without one it is plain. The braces in the body must balance — for code that does not, use the code
  // environment (\begin{code} … \end{code}), which reads to \end{code} and takes its language from \set codelang.
  // Like \verb, the body must be written on the input directly (read raw), not produced by a macro.
  proc.registerPrimitive(
    "code",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val lang = proc.readOptionalRawBracket().getOrElse("")
        val body = proc.readRawArgument(pos)
        handler.placeCode(lang, body, pos, proc.currentDir)
    },
  )

  // \codefile lang:L lines:A-B region:R {path} and \verbatimfile lines:A-B region:R {path} - a listing read from a
  // file, so a book shows the very source its tests run. The path is relative to the directory of the file holding
  // the command (an \include'd chapter names its code relative to itself); an absolute path is used as given. The
  // whole file is taken, or a 1-based inclusive line range, or a region marked in the source by `// tag::R[]` …
  // `// end::R[]` comment lines (see CodeFile); marker lines never appear. A whole file keeps every leading space; a
  // \codefile region or line range has its common indentation stripped; \verbatimfile never strips. \codefile
  // highlights it as \code[L] does, the language defaulting to the file's extension when a grammar of that name
  // exists (else plain); \verbatimfile sets it plain, as the verbatim environment does. An excerpt is coloured as its
  // lines stand in the whole file, so one that starts inside a block comment, a multi-line string or a declaration's
  // body is coloured as it is there — unless `lang:` names a language other than the file's own, a program inside a
  // document, say: the file around it is then not in that language, and the excerpt is read alone.
  def readListing(cmd: String, allowed: Set[String], pos: CharReader): (Map[String, String], String, CodeFile.Excerpt) =
    val dir  = proc.sourceDir // before the arguments are read, while the command's own file is still on the stack
    val opts = proc.readOptionalParams(pos).map { (k, v) =>
      if !allowed(k) then
        handler.error(s"\\$cmd: unknown option '$k:' (it takes ${allowed.toSeq.sorted.map(_ + ":").mkString(", ")})", pos)
      k -> (v match
        case Value.Num(n) if n == n.toLong => n.toLong.toString
        case _                              => Value.display(v).trim)
    }
    val path = evalArg(proc, pos) match
      case Value.Text(p) if p.trim.nonEmpty => p.trim
      case _                                => handler.error(s"\\$cmd expects a file path", pos)
    val file =
      val p = io.github.edadma.path.Path(path)
      if p.isAbsolute then path else (io.github.edadma.path.Path(dir) / p).toPlatformString
    val text =
      try new String(java.nio.file.Files.readAllBytes(java.nio.file.Paths.get(file)), "UTF-8")
      catch case _: Exception => handler.error(s"\\$cmd: cannot read file '$path' (looked for $file)", pos)
    // A whole file is set exactly; only a \codefile excerpt (a region or line range from inside a function) is
    // dedented. Program output (\verbatimfile) is always set byte for byte, as LaTeX's \verbatiminput sets it.
    val excerpt = cmd == "codefile" && (opts.contains("lines") || opts.contains("region"))
    CodeFile.excerpt(text, opts.get("lines"), opts.get("region"), dedent = excerpt) match
      case Right(taken) => (opts, path, taken)
      case Left(msg)    => handler.error(s"\\$cmd{$path}: $msg", pos)

  proc.registerPrimitive(
    "codefile",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val (opts, path, taken) = readListing("codefile", Set("lang", "lines", "region"), pos)
        val guess = CodeFile.languageFor(path)
        val lang = opts.getOrElse(
          "lang", {
            if guess.nonEmpty && CodeHighlight.forLanguage(guess, proc.currentDir).isRight then guess else ""
          },
        )
        handler.placeCodeFile(lang, taken, inContext = lang == guess, pos, proc.currentDir)
    },
  )

  proc.registerPrimitive(
    "verbatimfile",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val (_, _, taken) = readListing("verbatimfile", Set("lines", "region"), pos)
        handler.placeVerbatim(taken.lines)
    },
  )

  // underline - 1 body arg. In math mode it draws a full-width rule under a math sub-formula (the companion of
  // \overline); in text it wraps the content in an underlined hbox. The rule case keeps the content's class
  // spacing by entering as an Ord atom.
  proc.registerPrimitive(
    "underline",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        t.mode match
          case parent: MathMode =>
            val inner = handler.mathSubFormula(proc, parent.style, proc.readMathArgument(pos))
            if inner ne null then parent.addNode(MathAtom(MathClass.Ord, parent.makeBar(inner, over = false)))
          case _ =>
            val body = proc.readContentArgument(pos)
            // horizontal material: in vertical mode it opens a paragraph (see captureHBox)
            t.leaveVmode
            handler.flushPendingSpace()
            t.hbox(null)
            proc.processTokenList(body) // scoping happens automatically from { } tokens
            val box = t.mode.exit
            if box ne null then handler.addBox(new UnderlineBox(t, box))
    },
  )

  // fbox / framebox - typeset the body and draw a rectangular frame around it, with \fboxsep of padding between
  // the content and the rule and a rule \fboxrule thick (LaTeX defaults 3pt / 0.4pt). \framebox is the same here
  // (its optional [width][pos] sizing is not supported). The frame colour is the current pen colour.
  def frameBoxPrimitive: Primitive =
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        captureHBox(proc, t, handler, pos) match
          case b: Box =>
            val sep  = numVarOr(t, "fboxsep", 3.0)
            val rule = numVarOr(t, "fboxrule", 0.4)
            handler.addBox(new FrameBox(b, sep, rule, t.currentColor, null))
          case null =>
    }
  proc.registerPrimitive("fbox", frameBoxPrimitive)
  proc.registerPrimitive("framebox", frameBoxPrimitive)

  // colorbox [alpha] color body - fill the body's background (padded by \fboxsep) with the colour, no frame. The
  // colour may be a #RRGGBBAA code or carry an optional [alpha] (0–1), so the fill can be translucent.
  proc.registerPrimitive(
    "colorbox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val alpha = readOptionalNumber(proc)
        evalArg(proc, pos) match
          case Value.Text(name) =>
            val bg = withAlpha(Color(name), alpha)
            captureHBox(proc, t, handler, pos) match
              case b: Box => handler.addBox(new FrameBox(b, numVarOr(t, "fboxsep", 3.0), 0.0, null, bg))
              case null   =>
          case _ => handler.error("\\colorbox expects a colour name or #RRGGBB code", pos)
    },
  )

  // fcolorbox framecolor backgroundcolor body - draw a frame in the first colour around a body filled with the
  // second, padded and ruled like \fbox.
  proc.registerPrimitive(
    "fcolorbox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        (evalArg(proc, pos), evalArg(proc, pos)) match
          case (Value.Text(frame), Value.Text(bg)) =>
            captureHBox(proc, t, handler, pos) match
              case b: Box =>
                handler.addBox(new FrameBox(b, numVarOr(t, "fboxsep", 3.0), numVarOr(t, "fboxrule", 0.4), Color(frame), Color(bg)))
              case null =>
          case _ => handler.error("\\fcolorbox expects two colour names or #RRGGBB codes", pos)
    },
  )

  // rotatebox angle body - rotate the body counter-clockwise by `angle` degrees about its left baseline (LaTeX's
  // default origin), reserving the bounding box of the rotated result.
  proc.registerPrimitive(
    "rotatebox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val argPos = argumentPos(proc, pos)
        Value.number(evalArg(proc, pos)) match
          case Some(deg) =>
            captureHBox(proc, t, handler, pos) match
              case b: Box =>
                val rad = deg * math.Pi / 180.0
                val c   = math.cos(rad)
                val s   = math.sin(rad)
                // Device y is down, so a visually counter-clockwise turn is a clockwise matrix in device space:
                // (x,y) -> (x cos + y sin, -x sin + y cos); the backend gets the matching rotate(-rad).
                handler.addBox(new TransformBox(b, c, s, -s, c, _.rotate(-rad)))
              case null =>
          case None => handler.error("\\rotatebox expects an angle in degrees", argPos)
    },
  )

  // scalebox factor [yfactor] body - scale the body horizontally by `factor` and vertically by `yfactor`
  // (defaulting to `factor`, so a single argument scales uniformly).
  proc.registerPrimitive(
    "scalebox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val argPos = argumentPos(proc, pos)
        Value.number(evalArg(proc, pos)) match
          case Some(sx) =>
            val sy = readOptionalNumber(proc).getOrElse(sx)
            captureHBox(proc, t, handler, pos) match
              case b: Box => handler.addBox(new TransformBox(b, sx, 0, 0, sy, _.scale(sx, sy)))
              case null   =>
          case None => handler.error("\\scalebox expects a scale factor", argPos)
    },
  )

  // reflectbox body - mirror the body left-to-right (a horizontal scale of -1), the common case of \scalebox.
  proc.registerPrimitive(
    "reflectbox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        captureHBox(proc, t, handler, pos) match
          case b: Box => handler.addBox(new TransformBox(b, -1, 0, 0, 1, _.scale(-1, 1)))
          case null   =>
    },
  )

  // resizebox width height body - scale the body to the given width and height. A `!` for either dimension keeps
  // the aspect ratio set by the other, so \resizebox{2in}{!}{...} scales to 2in wide without distortion.
  proc.registerPrimitive(
    "resizebox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val wOpt = resizeDim(proc, pos)
        val hOpt = resizeDim(proc, pos)
        captureHBox(proc, t, handler, pos) match
          case b: Box =>
            val natW = b.width
            val natH = b.height
            val (sx, sy) = (wOpt, hOpt) match
              case (Some(w), Some(h)) => (if natW > 0 then w / natW else 1.0, if natH > 0 then h / natH else 1.0)
              case (Some(w), None)    => val f = if natW > 0 then w / natW else 1.0; (f, f)
              case (None, Some(h))    => val f = if natH > 0 then h / natH else 1.0; (f, f)
              case (None, None)       => (1.0, 1.0)
            handler.addBox(new TransformBox(b, sx, 0, 0, sy, _.scale(sx, sy)))
          case null =>
    },
  )

  // raisebox lift body - raise the body by `lift` (lower it when negative), adjusting the box's reported height
  // and depth to its new position (unlike \raise / \lower, which leave the metrics alone).
  proc.registerPrimitive(
    "raisebox",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val argPos = argumentPos(proc, pos)
        points(proc.evalSignedArgumentExpr(pos)) match
          case Some(lift) =>
            captureHBox(proc, t, handler, pos) match
              case b: Box => handler.addBox(new RaiseBox(b, lift))
              case null   =>
          case None => handler.error("\\raisebox expects a dimension", argPos)
    },
  )
