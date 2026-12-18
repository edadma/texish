package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.texish.*

/** Register the standard typesetting primitives (\newpage, \hbox, \font, \bold, ...) with a processor.
  *
  * These are the language-level bindings to the typesetting API — the builtin vocabulary any document language gets
  * for free. Applications register their own primitives on top.
  *
  * The vocabulary is large, so it is split across companion files, each a `registerXxxPrimitives` function over the
  * same `(proc, handler)` pair, with the shared helpers gathered in `PrimitivesSupport.scala`:
  *   - [[registerFlowPrimitives]]      — paragraph/page control, cross-references, contents lists, footnotes, floats
  *   - [[registerWrapPrimitives]]      — text-wrap cutouts and wrapped figures
  *   - [[registerContentPrimitives]]   — \penalty, hyphenation, font selection, images, links, colour
  *   - [[registerBoxPrimitives]]       — glue, rules, box builders, minipage, lengths, phantoms, columns, \geometry
  *   - [[registerRegisterPrimitives]]  — box registers, \kern, discretionaries, leaders, math spaces, \lower/\raise
  *   - [[registerMathPrimitives]]      — math-mode constructs (see `PrimitivesMath.scala`)
  *   - [[registerFontShapePrimitives]] — font-shape declarations, role text, scripts, verbatim/code, framed boxes
  *   - [[registerPictureGraphicsPrimitives]] — the picture/drawing layer (see `PrimitivesPicture.scala`)
  */
def registerTypesettingPrimitives(proc: Processor, handler: TypesetterHandler): Unit =
  val t = handler.typesetter

  // Expose whether this backend can render images, so a document can choose an inline bitmap (\defbitmap) when it
  // can and a drawn fallback when it cannot (e.g. the JS layer).
  t.set("imagessupported", if t.imagesSupported then 1.0 else 0.0)

  registerFlowPrimitives(proc, handler)
  registerWrapPrimitives(proc, handler)
  registerContentPrimitives(proc, handler)
  registerBoxPrimitives(proc, handler)
  registerRegisterPrimitives(proc, handler)
  registerMathPrimitives(proc, handler)
  registerFontShapePrimitives(proc, handler)

  // Running headers and footers: if the document defines a headline or footline macro, each shipped page builds
  // an hbox to hsize from its body at shipout time — pageno is already set to the shipping page's number, so
  // \the\pageno in the macro is always current. The hbox is built on a temporary mode pushed over whatever is
  // being typeset and popped with exit (not done), so the box never lands in the page being broken; the handler's
  // pending-newline state is isolated the same way, so a newline pending in the document doesn't put a stray
  // space at the front of the header.
  t.pageDecorator = () =>
    def line(name: String): Box | Null =
      t.get(name) match
        case Some(Value.Macro(_, body, _)) =>
          handler.isolated {
            // The header/footer runs in its own group, so a \font, \set or colour change in the running-head or
            // -foot macro stays local to it and does not leak into the document — without this a `\def footline
            // {\font … \the\pageno}` would leave the body font (and its baselineskip) changed for everything set
            // after the page ships.
            t.enter()
            try
              t.hbox(t.getNumber("hsize"))
              proc.processTokenList(body)
              t.mode.exit
            finally t.exit()
          }
        case _ => null

    (line("headline"), line("footline"))

  // \thepage - 0 args: the page as printed — LaTeX's \thepage. The primitive prints pageno in arabic; a document that
  // numbers its pages otherwise redefines it as a macro (`\def thepage {\roman{\the\pageno}}` for front matter,
  // `\def thepage {\secno-\the\pageno}` for a sectioned manual), and a macro overrides the primitive.
  proc.registerPrimitive(
    "thepage",
    new Primitive {
      def execute(proc: Processor, pos: CharReader): Unit =
        val text = t.getNumber("pageno").toInt.toString

        proc.setResult(Value.Text(text))
        proc.handler.text(text)
    },
  )

  // The folio a label or contents entry records is \thepage expanded when its page ships, as LaTeX's \label and
  // \addcontentsline write \thepage into the .aux file from inside the output routine. The expansion is collected as
  // text in its own group (a \font or \set inside it stays local) with the pending-space state isolated, like the
  // running head; surrounding spaces from a multi-line definition are not part of the folio.
  t.pageFolio = () =>
    t.get("thepage") match
      case Some(Value.Macro(_, body, pos)) =>
        handler.isolated {
          t.enter()
          try Value.display(proc.evalBodyExpr(body, pos)).trim
          finally t.exit()
        }
      case _ => t.getNumber("pageno").toInt.toString

  // Active characters

  // $ toggles math mode, as in TeX. A single $ delimits inline math; a doubled $$ delimits a display, set on
  // its own centred line. A second $ immediately following is recognised here and consumed, so the doubled
  // delimiter reads as one token to the rest of the machinery — opening or closing a display either way. While text
  // is being captured (a caption's text filed for \nameref and the list of tables) the formula is captured as its
  // source rather than set; see TypesetterHandler.captureMath.
  proc.registerActive(
    '$',
    new Active {
      def execute(proc: Processor, c: Char, pos: CharReader): Unit =
        val display = proc.peekToken() match
          case Token.Active('$', _) => proc.nextToken(); true
          case _                    => false

        if !handler.captureMath(proc, display, pos) then handler.toggleMath(display, pos)
    },
  )

  // ^ and _ attach a superscript / subscript to the preceding math atom. They matter only inside $…$; in
  // ordinary text they stand for themselves, so a document that uses ^ or _ in prose is unaffected.
  proc.registerActive(
    '^',
    new Active {
      def execute(proc: Processor, c: Char, pos: CharReader): Unit = handler.mathScript(proc, superscript = true, pos)
    },
  )
  proc.registerActive(
    '_',
    new Active {
      def execute(proc: Processor, c: Char, pos: CharReader): Unit = handler.mathScript(proc, superscript = false, pos)
    },
  )

  // # and & are alignment-active only when an \halign is the current mode: # marks the template placeholder,
  // & separates columns. Anywhere else (ordinary prose, an \hbox, a picture) they are literal characters, so a
  // document can write "AT&T" or "C#" without escaping. \# and \& force the literal even inside a table.
  proc.registerActive(
    '#',
    new Active {
      def execute(proc: Processor, c: Char, pos: CharReader): Unit =
        t.mode match
          case _: HAlignMode => t.op("placeholder")
          case _             => handler.text(c.toString)
    },
  )

  proc.registerActive(
    '&',
    new Active {
      def execute(proc: Processor, c: Char, pos: CharReader): Unit =
        t.mode match
          case _: HAlignMode => t.op("newColumn")
          case _             => handler.text(c.toString)
    },
  )

  registerPictureGraphicsPrimitives(proc, handler)
