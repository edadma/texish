---
title: "Command Reference"
weight: 2
---

Every command, grouped by topic. Those marked *(format)* require `\use{document}` (or the named
package); the rest are engine primitives available in any document. The engine variables they read
are in [Parameters and Variables](/reference/parameters/), and the `\picture` drawing commands are in the
[Drawing Reference](/reference/drawing/).

## Document structure *(format)*

| Command | Effect |
|---------|--------|
| `\title{…}` `\subtitle{…}` `\author{…}` `\date{…}` | set the title-block fields |
| `\thetitle` `\thesubtitle` `\theauthor` `\thedate` | what those recorded, to set anywhere else (a cover, a running head) |
| `\maketitle` | typeset the centered title block (a subtitle, if given, under the title, smaller); a line too long for the measure breaks onto centred lines |
| `\begin{abstract}…\end{abstract}` | a centered, indented summary |
| `\section{…}` `\subsection{…}` `\subsubsection{…}` | auto-numbered headings (each has a starred, unnumbered form) |
| `\paragraph{…}` `\subparagraph{…}` | bold run-in headings below the numbered levels, `paragraphskip` (6pt plus 2pt minus 2pt, a `\medskip`) and `subparagraphskip` (3pt plus 1pt minus 1pt, a `\smallskip`) below the line above; `\set paragraphskip {0}` adds no space, setting the heading one baseline below the text |
| `\appendix` | letter the top level from here on — `A`, `B`, … (in `book`, the chapters) |
| `\begin{itemize}` `\begin{enumerate}` `\item` | bulleted and numbered lists; an item's run-over lines hang under its text, one `listindent` (22pt) in per level |
| `\begin{description}` `\item[Term]` | terms with hanging definitions: the term starts at the enclosing margin, the definition's run-over lines one `listindent` in |
| `\set listtopsep {8pt plus 2pt minus 4pt}` `\set listitemsep {4pt plus 2pt minus 1pt}` `\set sublisttopsep {…}` `\set sublistitemsep {…}` | the space above and below a list and between its items (LaTeX's `\topsep` / `\itemsep`); the `sub` pair for a list nested in an item (4pt and 2pt by default) |
| *(after a list)* | as in LaTeX, text that carries straight on after `\end{…}` of a list continues the interrupted paragraph and starts flush, and text after a blank line is a new paragraph, indented. The list environments end with `\endparenv` |
| `\begin{center}` `\begin{flushleft}` `\begin{flushright}` | centred, ragged-right and ragged-left text. A box standing on its own between paragraphs — a `\picture`, a `\railroad` diagram, an `\hbox` — is centred in `center` and set to the right in `flushright`, as a line of text is (inside a `\vbox` the rows keep their places, and the vbox is placed whole) |
| `\begin{quote}` `\begin{quotation}` | indented quotation blocks. Like `center`, `flushleft` and `flushright`, they begin with `\par` and end with `\endparenv`, as a list does: text straight after `\end{…}` continues flush, text after a blank line is a new paragraph, indented |
| `\footnote{…}` | a numbered footnote |
| `\marginpar{…}` | a note in the margin beside the line, taking no room in the text |
| `\figure[htb]{…}` `\table[htb]{…}` `\caption{…}` | floats with numbered captions. A float body has no paragraph indent. A caption is a block of its own, `abovecaptionskip` (10pt) below what precedes it — so written straight after a picture or table it sets beneath it; laid out as LaTeX does, centred when it fits on one line and a justified paragraph from the margin when it does not (whatever the float's `\centering`); inside a line (`\centerline{\caption{…}}`) it sets in place. "Figure~1" is tied. `\captionnumber` is the number it prints and records; `\makecaption{text}` lays it out and may be redefined |

List labels change with depth and each is a macro of its own, so redefining one changes that level
throughout: `\labelenumi`…`\labelenumiv` are `1.`, `(a)`, `i.`, `A.`, and `\labelitemi`…`\labelitemiv`
are `•`, `–`, `∗`, `·`. Each `enumerate` level counts on its own counter (`enumi`…`enumiv`), so a
nested list never disturbs the one around it. `\marginparwidth`, `\marginparsep` and
`\marginparstyle` are the margin note's measure, gap and setting; a two-sided document puts its notes
in the outer margin.

## Book structure *(format: `book`)*

A `book` is two-sided by default — chapters and parts open on a recto, folios sit in the outer
corner — and `\geometry twoside:off` makes it one-sided. A `\geometry` that does not mention
`twoside` (or `inner`/`outer`) leaves it two-sided.

| Command | Effect |
|---------|--------|
| `\frontmatter` `\mainmatter` `\backmatter` | open a matter division on a recto: roman folios from i and unnumbered chapters; arabic from 1 and numbered; unnumbered with the folio running on. An unnumbered `\chapter` of the front and back matter still has a contents line, with no number; a `\chapter*` never has one. In a book the bibliography, glossary and index headings file contents lines too. `\thepage` is the folio as printed, so `\pageref`, index, contents and solution page numbers read roman in the front matter |
| `\part{…}` `\part*{…}` `\chapter{…}` `\chapter*{…}` | a part page (numbered in roman, a `\label` after it captures the numeral, listed in the contents; the starred form is title only), a chapter opening on a recto (the starred form unnumbered and out of the contents) |
| `\frontcover[colour][bleed]{…}` `\backcover[colour][bleed]{…}` | a page covering the whole trim — no margins, head or folio, outside the page numbering — painted `colour` and drawing its body as a page-sized `\picture` (origin at the trim's bottom-left; `coverwidth`, `coverheight`, `coverbleed` in points); a `bleed` insets the trim by that much on a paper that includes it |
| `\halftitle` | the title alone on a recto, no head or folio; its verso left blank (`\set halftitlesubtitle {1}` adds the subtitle) |
| `\maketitle` | the title page, on a recto, no head or folio; the subtitle under the title. A title (or subtitle, author, date) wider than the measure breaks onto centred lines, as do a half-title and a part title; a long chapter title breaks flush left |
| `\copyrightpage{…}` | the title page's verso: its paragraphs set small at the foot, no head or folio |
| `\dedication{…}` | after the copyright page, a recto of its own with a blank verso (no head or folio, counted in the numbering): the text centred, line by line, a third of the way down. `\dedicationfont` (a one-argument style macro, italic) and `dedicationdrop` (the space above it, a fraction of the text height, 0.33) restyle it |
| `\epigraph{text}{source}` | an opening quotation after a `\chapter`: italic, on a narrower measure at the right, the source flush right after an em dash (`epigraphwidth` 0.55 of the measure, `epigraphskip` 18pt after, `\epigraphfont` and `\epigraphsourcefont` one-argument style macros). The text after it opens flush left, as after a heading, and on the same page |

Without a `\copyrightpage` the title's verso is left blank by whatever opens next; no
arrangement of these pages leaves two blank pages in a row.

## Exercises and solutions *(`\use{solutions}`)*

Exercises are a theorem-package environment (`\newtheorem{exercise}{Exercise}[section]`);
the solutions package keeps each one's solution for the back of the book.

| Command | Effect |
|---------|--------|
| `\begin{solution} … \end{solution}` | written after an exercise (or inside it, at the end): the body is not set here but kept, raw, under the exercise's number; it may hold paragraphs, lists, math, `\code` and `\begin{code}` |
| `\printsolutions` | set every kept solution in order, under a heading per chapter ("Chapter 8 · Lists"), each run in after "Exercise 8.2.3 (page 141)" |
| `\set solutionmarkers {1}` | (`\global`) also note "(Solution on page N.)" where each solution is written; off by default |
| `\solutionexercisenumber` | the number a solution is filed under: the theorem package's `\thmnumber` for the exercise it follows, so it matches the exercise's own head |
| `\solutionformat`, `\solutionsgroupformat`, `\solutionmarker` | the macros that set a solution's run-in head, a chapter's heading and the marker; redefine for another look |

## Citations, bibliography and index *(format)*

Both resolve across passes, like every other cross-reference: an index or a citation of something the
pass has not reached yet appears once the document has been set through.

| Command | Effect |
|---------|--------|
| `\begin{thebibliography}…\end{thebibliography}` | a numbered reference list, under `\bibname` |
| `\bibitem{key}` | open one entry, numbered, and label it under `key` |
| `\cite{key}` `\cite{key other}` | print the entry numbers in one bracketed group — `[1]`, `[1, 2]` |
| `\use{bibliography}` | entries from a BibTeX database, cited in a numeric or author–year style; replaces `\cite` below (see the [guide](/guide/document-format/#a-bibliography-from-a-database)) |
| `\bibliographydata{refs.bib}` | *(bibliography)* read a `.bib` file's entries (relative to the file it is written in); may be used for several files |
| `\bibliographystyle{authoryear}` `\bibliographystyle{numeric}` `\bibliographystyle[citation]{numeric}` | *(bibliography)* the style of citations and list: author–year (default), or numbered in author order or in order of first citation |
| `\cite[note]{keys}` `\citep[note]{keys}` | *(bibliography)* "(Abelson and Sussman 1985, 1996; Hoare 1969, p. 12)", or "[1, 4, p. 12]"; keys by spaces or commas; 3+ authors cite as "et al."; an unknown key prints `key?` in bold and warns |
| `\citet[note]{keys}` | *(bibliography)* "Abelson and Sussman (1985)", or "Abelson and Sussman [1]" |
| `\nocite{keys}` | *(bibliography)* put entries in the list without citing them |
| `\printbibliography[options][title]` | *(bibliography)* the list of entries cited, under `\bibheading`; options are words — `all` (every entry), `backrefs` ("Cited on pages 4, 17."), `annotations` (each entry's `annotation` beneath it); the title replaces `\bibname`. A list with no entries (nothing cited, and not `all`) prints nothing at all, not even its heading |
| `\set bibbackrefs {1}` `\set bibannotations {1}` `\set bibcitenames {2}` `\set bibhang {18}` | *(bibliography, `\global`)* back-references / annotations in every list; authors named before "et al."; the author–year hanging indent in points. "et al." is tied to the name and within itself, and an author–year citation's year to the name, so neither breaks |
| `\set bibannotationindent {12}` `\bibannotationskip` `\bibannotationstyle` | *(bibliography)* an annotation is set apart from its entry: indented this many points further than the entry's run-over lines, after `\bibannotationskip` (`\vskip 2pt plus 1pt`), in `\bibannotationstyle` (`\small`); `\global\set` / `\def` to change |
| `\bibformatauthors` `\bibformattitle` `\bibformatbook` `\bibformatarticle` `\bibformatincollection` `\bibformatthesis` `\bibformatpublisher` `\bibformatlinks` `\bibformatbackref` `\bibformatannotation` `\bibitemskip` | *(bibliography)* the pieces an entry is set from, each redefinable; they read the entry as `\bibE` |
| `\readbibtex{file.bib}` | low-level: a BibTeX database as a map from key to entry — `key`, `kind`, `entrytype`, each field decoded from TeX markup to text (`url`, `doi` as written), and `authors`/`editors` as sequences of `{first, von, last, jr}` maps |
| `\indexterm{…}` | an entry's source text, expanded: macros expand, variables and computed values (`\nth`, `\seq`, `\calc`, …) become their value, markup commands stay written. What `\index` files |
| `\index{term}` | mark this point as a place `term` is discussed; draws nothing. The entry is expanded first (see `\indexterm`), so a computed term merges with the same term written plainly. makeindex syntax: `key@display`, `term!sub`, `\|bold`, `\|(` … `\|)`, `\|see{…}`, `\|seealso{…}` |
| `\printindex` | set the collected terms in `\indexcolumns` flowing columns, alphabetically under letter headings, each with its pages |
| `\indexlist group:<macro> {list}{format}` | low-level: gather a named list in makeindex syntax and call `format{level}{number}{display}{pages}` once per term and subterm (`level` 1, 2, …), `pages` being the page list as source — printed order, each folio once, consecutive folios merged into `a–b` ranges, encapsulated pages set as `\cmd{…}`, cross-references `\cmd{text}` last. `group:` calls `\macro{A}` (or `Numbers` / `Symbols`) before each letter group |
| `\marginalnote rise:… {offset}{width}{…}` | low-level: the box `\marginpar` is built on, placed at `offset` from the left edge of the text block |

In `book` the reference list, the index and the glossary open as chapters rather than sections, and
`\bibname` is "Bibliography" rather than "References".

## Glossary *(package: `\use{glossary}`)*

Terms are declared once, marked where the text uses them, and collected at the back. Only terms
marked in the document are printed, so a part of a book rendered on its own carries only its own
terms. Like the index it resolves across passes.

| Command | Effect |
|---------|--------|
| `\glossaryentry term:… plural:… sort:… {key}{definition}` | declare a term. All three options are optional: the term defaults to the key, the plural to the term plus `s`, the sort text to the term. The definition is kept as source (markup and `\mono` allowed) and set where the glossary prints it. Declare before the first use — usually in a file the document `\include`s |
| `\gls{key}` `\glspl{key}` | print the term / its plural, and record the use's page |
| `\Gls{key}` `\Glspl{key}` | the same with a capital first letter, for the start of a sentence |
| `\printglossary` | under `\glossaryheading` (`\glossarytitle`, "Glossary"), every used term in sorted order as a hanging paragraph: the term in bold, its definition, "First used on page N." — "page~N" tied, so the number is never alone on a line |
| `\printglossary pages:all` / `pages:none` | "Page 4." / "Pages 4, 7–9." — every page the term is marked on — or no page at all |
| `\glsfirstformat`, `\glsformat` | the look of the first use (italic, labelled `gls:key`, the page "First used on" refers to) and of every later one (plain); redefine for another look |
| `\global\set glossaryindex {1}` | also file an index entry for the term (under its sort text) at every marked use, so the index and the glossary agree |
| `\glossaryformat`, `\glossarypagenote` | the macros that set one entry and its page note; `\glossaryhang`, `\glossaryskip` its hanging indent and the space above it |

An undeclared key prints **??key** in the text and writes a warning; it never stops the document.

## Cross-references and contents *(format)*

The document is typeset twice over a shared label table, so forward references resolve.

| Command | Effect |
|---------|--------|
| `\label{name}` | bind a name to the current section/figure number, kind, title and page; a name labelled in two places is warned of, and every reference uses the last |
| `\ref{name}` | print that number (`??` until resolved) |
| `\pageref{name}` | print the page the label landed on, as that page's folio prints it — the `\thepage` it shipped with |
| `\thepage` | the page as printed: `pageno` in arabic by default. Redefine it to number pages otherwise — `\def thepage {\roman{\the\pageno}}` for front matter, `\def thepage {\secno-\the\pageno}` for a manual numbered by section — and every `\pageref`, contents line and index entry records it, expanded when its page ships, as LaTeX's `\thepage` |
| `\eqref{name}` | print the number in parentheses, as for an equation |
| `\autoref{name}` | print the number with its kind in front (e.g. `Section 3`, `Figure 1`), tied as LaTeX's `Section~3`: the two never part at a line end, and the kind word is never hyphenated |
| `\autopageref{name}` | `page 84`: the word `pagename` (default `page`) tied to the label's folio, so the two never part at a line end. Plain `\pageref` after a typed word needs a tie of its own: `page~\pageref{name}` |
| `\nameref{name}` | print the title of the labelled section, chapter or caption — an unnumbered chapter's (front or back matter, or `\chapter*`) too, forward or backward. A formula in the title (`\caption{Heron's method for $\sqrt{2}$}`) is kept as its source when the title is filed, and set as math here and in the contents lists |
| `\tableofcontents` `\contents` | a contents list built from the section headings |
| `\listoffigures` `\listoftables` | lists of captioned figures / tables (`\listoffigs` `\listoftabs` add the heading) |
| `\addcontentsline{list}{level}{number}{title}` `\tocentry{level}{number}{title}` | low-level: file an entry into a named list (`toc`/`lof`/`lot`) — sectioning and `\caption` call these |
| `\contentslist{list}{format}` | low-level: replay any named list through a format macro called as `format{level}{number}{title}{page}`, `page` being the folio as printed (`\thepage`) — the general form of `\tableofcontents`, for keeping several independent contents lists (e.g. one per language) |
| `\newlabel{name}{number}{kind}{title}{page}` | declare a label that lives in another document (a fascicle's references to chapters it does not print): `\ref` prints `number`, `\autoref` `kind number`, `\nameref` `title`, `\pageref` `page` (any may be empty). A label the document's own text declares wins; a reference to a declared label is not a link. `texish --write-labels <file> main.texish` writes every label of a full render as these lines, for a part to `\include` |
| `\hyperlink{dest}{text}` `\hypertarget{dest}{text}` | a link to a named destination in this document, and the destination itself |
| `\pdfbookmark level:n {title}` | an item in the PDF outline with no contents line (level: part -1, chapter 0, section 1; default 0) — the book's unnumbered chapters and article's `\section*` issue one |
| `\set outlinedepth {n}` | how deep the PDF outline goes: contents lines and bookmarks up to level `n` (default 1, sections; 2 adds subsections) |
| `\set linkcolor {name}` | colour internal links (references, citations, contents and index page numbers); unset or empty, they look like the surrounding text |
| `\pdfinfo{field}{text}` | a PDF document-information field: `title`, `author`, `subject`, `keywords`, `creator` — `\title` and `\author` set the first two |

## Text and markup

| Command | Effect |
|---------|--------|
| `\italic{…}` `\bold{…}` `\slanted{…}` `\smallcaps{…}` `\allsmallcaps{…}` | italic, bold, slanted, small caps (lowercase only), small caps for capitals too |
| `\serif{…}` `\sans{…}` `\mono{…}` | roman / sans-serif / typewriter member of the family |
| `\textsub{…}` `\textsup{…}` | text subscript / superscript |
| `\color[alpha]{name}` `\textcolor[alpha]{name}{…}` | pen colour (CSS name, `#RRGGBB`, `#RRGGBBAA`, or `transparent`; optional `[alpha]` 0–1) |
| `\pagecolor[alpha]{name}` | colour painted across the whole page under all content (translucent or `transparent` for overlays); set in the preamble |
| `\thecolor` `\thepagecolor` | the pen and the page colour in force, as a `#RRGGBB` string (`#RRGGBBAA` when translucent) — read them where you draw, so a figure can follow the document's scheme rather than name a colour of its own |
| `\href{url}{text}` `\url{url}` | clickable links (real PDF annotations), blue — `\set urlcolor {name}` changes the colour, and an empty `urlcolor` (the book package's default) draws them like the surrounding text. A link is horizontal material: between paragraphs it begins one |
| `\TeX` `\LaTeX` `\TeXish` | the logos *(`\use{document}`)* |
| `\dropcap[lines][gap]{X}{rest}` | drop cap spanning `lines` lines (default 2), sized by measurement; `rest` continues the word through the redefinable `\dropcaptext` (small caps by default) *(`\use{document}`)* |
| `` ``…'' `` `--` `---` `...` `~` | quotes, dashes, ellipsis, tie. A spaced em dash (`word --- word`) is kept with the word before it — the space before the dash never breaks, the space after it may — unless `\set emdashtie 0` |
| `\@` | sets the space factor to 1000 where it stands, as LaTeX's `\@`: before a period after a capital it makes the space after the period a sentence space (`written in C\@. Then`), where a capital otherwise marks an initial (`Edward A. Maxedon`) and keeps an ordinary space |
| `\frenchspacing` `\nonfrenchspacing` | turn sentence spaces off (every typed space the ordinary interword space) and back on, for the rest of the group; on is the default |
| `\space` | one interword space, set even straight after another space (a typed space right after it adds nothing) |
| `\ ` (backslash space) | control space, as TeX's: an interword space that is always set — at the start of a paragraph too — and never widened to a sentence space, so `Mr.\ Smith` or `e.g.\ this` spaces like an ordinary word gap. A backslash ending a line is the same command |
| `\$` `\&` `\#` `\%` `\{` `\}` `\\` `\~` | literal special characters (`$ & # % { } \ ~`), in a title wherever it is repeated too. A bare `~` is a tie everywhere, in a title wherever it is repeated (the running head, `\nameref`, the contents) and in `\mono{…}` too (as in LaTeX's `\texttt`), so a path in monospace writes its tilde `\mono{\~/bin}`; `\verb`, `\code` and `\url` read raw and take `~` as it is |

## Fonts and font shape

`\bold`/`\italic`/`\smallcaps`/`\slanted` wrap an argument; the declarations switch the font for
the rest of the enclosing group (so an environment can set its whole body in one shape) and revert
at the closing brace or `\end`. Family roles select the roman/sans/typewriter member of the current
super-family, keeping weight and slope.

Small caps come from a real cut when the family has one (Latin Modern, Alegreya SC); otherwise, if
the current face carries the OpenType `smcp` feature (EB Garamond and most modern text romans),
`\smallcaps`/`\scshape` synthesise true small capitals from that feature rather than
falling back to ordinary lowercase. A face with neither (Noto Serif) sets ordinary lowercase and
warns, once per font: `No small capitals in font noto: \smallcaps sets lowercase at line N`.

`\smallcaps` turns lowercase letters into small capitals and leaves capitals full size.
**`\allsmallcaps{…}`** (declaration form `\allscshape`) turns capitals into small capitals too, for
acronyms (`\allsmallcaps{ASID}`); fontspec's `Letters=UppercaseSmallCaps` plus `SmallCaps`. It shares
the caps axis with `\smallcaps`, so the innermost of the two wins, and `\nosmallcaps`, `\upshape` and
`\normalfont` clear it. How the capitals are set depends on the face:

- a face with `c2sc` (EB Garamond, New Computer Modern, Alegreya, Playfair Display, …) maps each capital
  to its small capital through `c2sc`; figures and punctuation set exactly as under `\smallcaps`;
- a family with a real small-caps cut (Latin Modern, Alegreya SC) is a separate file whose *lowercase*
  slots hold the small capitals, so the capitals are lowercased into the cut. The run's text stays as
  written;
- a face with `smcp` but no `c2sc` has its capitals lowercased and set through `smcp`, with a warning
  (`No c2sc feature in font <name>: \allsmallcaps lowercases capitals and sets them through smcp`);
- a face with none of these sets ordinary letters and warns as `\smallcaps` does.

An index term keys by its source letters, so `\index{\allsmallcaps{TLB}}` files under "TLB" and merges
with `\index{TLB}`; the small capitals show only where the term is printed.

Text is pair-kerned from the face's own kerning, as TeX kerns from a font's metrics: the OpenType
`kern` feature (glyph-pair and class-pair adjustments), or the legacy `kern` table of a face without
one. A kern applies between adjacent letters of one font, so "AV" and "To" close up as they do in
pdfTeX; nothing kerns across a space or a change of font, size or colour. A hyphenation point or a
`\-` that is not taken leaves the pair across it kerned as if it were not there; one that is taken
sets the hyphen kerned against the letter before it. Arabic, Hebrew and the Indic scripts are placed by
their own shapers and take no pair kerning.

Bold is synthesised the same way when a face has none. Asking `bold` — or `semibold`, `demibold`,
`extrabold` or `black` — of a face with no such cut (a one-weight face such as the music font
`bravura`) draws its glyphs emboldened, filled and outlined, instead of setting them at regular
weight. A missing light weight falls back to regular.

`\mono`/`\ttfamily` and `\sans`/`\sffamily` fall back to a document-level typewriter or sans
family when the current family has no such member (Garamond, Cinzel, Amiri …), so an inline
`\mono` never fails. `\ttdefault{name}`/`\sfdefault{name}` name those fallback families (Latin
Modern by default); the target may be a super-family with a typewriter/sans member or a standalone
family whose plain cut is the typewriter (`\ttdefault{jetbrains}`).

`\set monofont {jetbrains}` goes further: `\mono` and `\ttfamily` are set in the family it names
**whatever the text family**, even one with a typewriter member of its own (Latin Modern's), so
inline code matches listings set in `codefont`. Bold and italic map to that family's cuts (JetBrains
Mono's bold is core; its italics come with the bundled catalogue, and without them the upright cut
stands in). The text around the span is untouched. Unset, empty, or naming a family that is not
loaded, it does nothing.

A line break before `\mono{…}`, `\bold{…}` and the other wrapping commands is a space in the text
face around them, the same width as a space typed there.

| Command | Effect |
|---------|--------|
| `\font{face}{size}{style}` | select typeface, size and style together |
| `\fontsize{size}` | change only the size, keeping the typeface and shape |
| `\fontscale{factor}{style}` | re-select the current typeface at the current size × factor |
| `\typeface{name}` | select a typeface by name |
| `\loadfont{name}{path}` | register a font file from disk under a typeface name |
| `\bold{…}` `\italic{…}` `\slanted{…}` `\smallcaps{…}` | shape-wrapping commands |
| `\serif{…}` `\sans{…}` `\mono{…}` | roman / sans / typewriter member of the super-family |
| `\itshape` `\slshape` `\bfseries` `\scshape` `\allscshape` | declare italic / slanted / bold / small-caps / all-small-caps for the group |
| `\upshape` `\mdseries` `\normalfont` | clear the shape axis / clear bold / return to the plain face |
| `\rmfamily` `\sffamily` `\ttfamily` | declare roman / sans / typewriter for the group |
| `\ttdefault{name}` `\sfdefault{name}` | name the fallback typewriter / sans family for `\mono` / `\sans` |
| `\set monofont {name}` | set `\mono` / `\ttfamily` in this family always, even under a text family with its own typewriter member (`\set monofont {jetbrains}`) |
| `\set monoscale {factor}` `\set monoscale {matchlowercase}` | size `\mono` / `\ttfamily` against the text around them, as fontspec's `Scale`: by a factor (`0.85`), or by `matchlowercase`, the text face's x-height over the typewriter face's, so both lowercases stand the same height. Applied once, on switching into the typewriter face (a `\ttfamily` or `\bold` inside `\mono` keeps the size), and never to a listing, which keeps `codefont`'s own size |
| `\accent{mark}{char}` | combine an accent mark with a base character |

### Bundled text faces

Four faces are **core** — compiled into the artifact, so they are there whatever a host has installed:

- `\font lmroman` — Latin Modern, the default body face, with its sans and typewriter roles and its
  small-caps and slanted cuts.
- `\font lmmath` — Latin Modern Math, the default math font.
- `\font newcm` — New Computer Modern, also the glyph-fallback face (see below).
- `\font jetbrains` — JetBrains Mono, the face `\code` sets a listing in, in regular and bold.

Every other bundled face is **catalogue**: it comes from a font tree on disk, and a host asks for the
set with `loadBundledCatalogue()` (the command-line tool does this for you). Among the Latin text
faces there:

- `\font cinzel` — an all-capitals inscriptional titling serif in the Trajan tradition, for titles
  and chapter openings, in six weights (`regular`, `medium`, `semibold`, `bold`, `extrabold`,
  `black`).
- `\font ebgaramond` — a Garamond revival for running text, with italic, the medium/semibold/
  extrabold weights and their italics, a real bold, and true small caps through the `smcp` feature.
- `\font alegreya`, `\font gentium`, `\font gentiumbook`, `\font noto`, `\font pt`, and the rest of
  JetBrains Mono's weight range.
- `\font chess` — Noto Sans Symbols 2, named for what the `chess` package stamps its pieces from. No
  text face covers the Miscellaneous Symbols chess block (U+2654–265F).
- `\font emoji` — Noto Emoji (SIL OFL), Google's monochrome emoji: outlines, not colour bitmaps, so an
  emoji prints in the ink of the text around it. Also the last face of the glyph fallback below.

Naming a catalogue face on an installation that has no font tree is an error that says so, naming the
file it went looking for. Any face texish does not bundle is brought in with `\loadfont{name}{path}`.

### Glyph fallback (Cyrillic, Greek, symbols, CJK, emoji)

A codepoint the current face has no glyph for is set from New Computer Modern (`\font newcm`) rather
than drawn as a missing-glyph box, so **Cyrillic and Greek work in ordinary text with no setup** —
`Привет`, `αβγ` — and, because New Computer Modern *is* Computer Modern, the substituted glyphs sit
invisibly beside Latin Modern.

The substitution matches the weight and slope of the text around it: Cyrillic inside a `\bold{…}`
heading is set from the fallback's bold cut, so the weight does not break mid-phrase. The family role
is the one thing not carried over — the fallback stands in for a face's *coverage*, not its family, so
Cyrillic inside `\mono` is set in the fallback's roman rather than sent to the typewriter family, which
is no likelier to have the glyph.

A codepoint New Computer Modern lacks too is looked for along the rest of the chain, the first face
that has it winning:

| Face | For |
|---|---|
| Latin Modern Math (`lmmath`) | the relations `≤ ≥ ≠` and the like |
| Noto Sans Symbols 2 (`chess`) | pictorial marks: stars `★ ☆`, check marks and crosses `✓ ✗`, card suits, dice, geometric shapes |
| Noto Serif (`noto`) | what the Computer Modern faces leave out — the replacement character `�` (U+FFFD) among it |
| Noto Serif CJK SC, JP, KR (`cjksc`, `cjkjp`, `cjkkr`) | Han, kana, the fullwidth forms; Hangul from the Korean face |
| Noto Emoji (`emoji`) | emoji, in one monochrome outline design |

A character that presents as emoji — one Unicode gives an East Asian Wide width outside the CJK scripts
(`😀 👩 💻`), or any character followed by the emoji selector U+FE0F (`❤️`) — goes to Noto Emoji first,
so every emoji in a text shares one design; `❤` with no selector is a text symbol and comes from Noto
Sans Symbols 2. A variation selector or joiner no face has is dropped, since it draws nothing anyway, so
an emoji sequence joined by U+200D (`👩‍💻`) sets as its parts side by side, and a flag as its two
regional-indicator letters. Colour emoji, skin-tone and joined sequences are not composed.

Every face after Latin Modern Math is part of the font tree, so an installation with no tree stops
there. **A character no face of the chain has is reported** — `Missing character: There is no … in
font …`, with its codepoint and the source line, once per character and face — and drawn as the face's
missing-glyph box. That holds alike in running text, `\mono`, and the listings: `verbatim`,
`\verbatimfile`, `\code` and `\codefile`.

**In a monospaced run** — a listing, `\mono`, any face whose characters are one width — a character
from a fallback face takes whole cells of the face's own advance, the way a terminal draws it: **two
cells** for a character Unicode classes East Asian Wide or Fullwidth (Han, kana, Hangul, the fullwidth
forms, emoji), **one cell** for any other, the glyph centred in its cells. A glyph wider than its cells
is set smaller to fit them, so the suits in `Q♠ 10♥` keep clear of the characters beside them; only
box-drawing and block characters, and the pieces tall brackets are built from, keep their size, since they have to
join up. So program output padded by
display width — `日本語   |` — lines its bars up with the ASCII lines above and below it. A combining mark
takes no cell: `e` followed by U+0301 sets as `é` in one cell, the accent placed on the letter by the
face's own mark anchors (or centred over it where the face has none).

## Chinese, Japanese and Korean

Chinese and Japanese text has no spaces between characters, so the line breaker inserts its own break
opportunities between adjacent characters and applies kinsoku — a closing mark never starts a line and
an opening mark never ends one — then justifies the line by stretching the inter-character space. This
happens automatically for any run of Chinese or Japanese text; the line breaker is otherwise unchanged.

Noto Serif CJK is bundled with a face for each region, since Han (kanji/hanja) has region-specific
glyph forms and Korean adds the Hangul syllables the Chinese faces do not carry:

- `\font cjksc` — Simplified Chinese (also the default `noto`-adjacent face for Han)
- `\font cjktc` — Traditional Chinese
- `\font cjkjp` (alias `\font japanese`) — Japanese, with the Japanese kanji forms and the kana
- `\font cjkkr` (alias `\font korean`) — Korean Hangul (and Hanja)

Each has a regular and a bold cut (`\font cjkjp 12 bold`). **Korean breaks differently:** it is written
with interword spaces, so its lines break at those spaces the way Latin does, rather than between
syllables. A break inside a Korean word is offered only as a last resort, at a heavy penalty, so a run
with no space in it still wraps instead of overflowing. Any other CJK font can be brought in with
`\loadfont{name}{path}`.

## Devanagari (Hindi)

Devanagari text is shaped a syllable at a time: consonants fuse into conjuncts and half-forms, the
short-i sign and a word-initial reph are reordered, a nukta composes with its consonant, and the
vowel signs are positioned by the font — all automatically from text typed in Unicode order. Noto
Serif Devanagari is bundled: `\font devanagari 12 regular` (or the alias `\font hindi`), with a
bold cut (`\font devanagari 12 bold`). See [Devanagari (Hindi)](/guide/devanagari/) for the full
treatment.

## Bengali–Assamese

Bengali text is shaped a syllable at a time: consonants fuse into conjuncts, the pre-base i/e/ai
signs are reordered, the two-part o and au signs are split into a front and a trailing part, a
word-initial reph and a post-base ya-phalaa are formed, a nukta composes with its consonant, and the
vowel signs are positioned by the font — all automatically from text typed in Unicode order. Noto
Serif Bengali is bundled: `\font bengali 12 regular` (or the alias `\font assamese`), with a bold cut
(`\font bengali 12 bold`). See [Bengali–Assamese](/guide/bengali/) for the full treatment.

## Gujarati

Gujarati is Devanagari's closest relative here, written without the shirorekha, and is shaped the
same way: consonants fuse into conjuncts and half-forms, the pre-base i sign is reordered ahead of
its syllable, and a syllable-initial *ra* with a virama rises as a reph above the base — closing the
cluster after any post-base vowel sign, as Devanagari's does rather than as Bengali's does. Every
vowel sign is a single codepoint, so nothing is split. All of it happens automatically from text
typed in Unicode order. Noto Serif Gujarati is bundled: `\font gujarati 12 regular`, with a bold cut
(`\font gujarati 12 bold`). See [Gujarati](/guide/gujarati/) for the full treatment.

## Gurmukhi (Punjabi)

Gurmukhi text is shaped a syllable at a time: a consonant joined by the virama takes a subjoined
*pairin* form beneath the base, the pre-base sihari (i-sign) is reordered, and the addak, the nasal
tippi and bindi, and the vowel signs are positioned by the font — all automatically from text typed
in Unicode order. Unlike Devanagari and Bengali, Gurmukhi has no reph. Noto Serif Gurmukhi is
bundled: `\font gurmukhi 12 regular` (or the alias `\font punjabi`), with a bold cut
(`\font gurmukhi 12 bold`). See [Gurmukhi (Punjabi)](/guide/gurmukhi/) for the full treatment.

## Kannada

Kannada builds downward like Telugu: a consonant joined by the virama is drawn as the *ottakshara*
beneath the base, so the base of a conjunct is its *first* consonant rather than its last, and a
consonant and its vowel sign commonly fuse into a single drawn glyph. A vowel sign belongs to the
base and is moved back across the subscripts to reach it. Where it differs from Telugu is that it
forms a reph — a syllable-opening *ra* is lifted out as the *arkavattu* and set after the syllable,
taking its own room on the line rather than floating above it as Devanagari's does — and that five of
its vowel signs are written as combinations of others, one of them nesting two deep (`ೋ` is `ೊ` plus
a length mark, and `ೊ` is an e sign plus a uu sign). All of it happens automatically from text typed
in Unicode order. Noto Serif Kannada is bundled: `\font kannada 12 regular`, with a bold cut
(`\font kannada 12 bold`). See [Kannada](/guide/kannada/) for the full treatment.

## Telugu

Telugu builds downward: a consonant joined by the virama is drawn as a subscript beneath the base, so
the base of a conjunct is its *first* consonant rather than its last, and a consonant and its vowel sign
commonly fuse into a single drawn glyph. A vowel sign belongs to the base, so it is moved back across
the subscripts to reach it — `ప్రేమ` joins its vowel to the *pa*, not to the subjoined *ra*. The ai sign
is split into the two parts the font draws, and a word-initial *ra* with a virama forms no reph. All of
it happens automatically from text typed in Unicode order. Noto Serif Telugu is bundled:
`\font telugu 12 regular`, with a bold cut (`\font telugu 12 bold`). See [Telugu](/guide/telugu/) for
the full treatment.

## Tamil

Tamil keeps its virama on the page as the *pulli*, a dot above the consonant it silences, rather than
folding that consonant into a half-form or subjoining it beneath the base. A silenced consonant is
therefore a letter in its own right, and a pre-base vowel sign moves before the consonant it belongs
to rather than to the front of the syllable: `க்கே` sets *ka*, pulli, the ee sign, *ka*. The two-part
o, oo and au signs are split into the parts the font draws, the u signs fuse with their consonant,
the short-i and long-i signs take width-matched forms, and the two surviving conjuncts (`க்ஷ` and
`ஸ்ரீ`) are drawn as single ligatures — a pre-base sign does reach the front of those, since the
ligature has swallowed the pulli. A word-initial *ra* with a virama forms no reph. All of it happens
automatically from text typed in Unicode order. Noto Serif Tamil is bundled:
`\font tamil 12 regular`, with a bold cut (`\font tamil 12 bold`). See [Tamil](/guide/tamil/) for the
full treatment.

## Ethiopic (Amharic, Tigrinya, Ge'ez)

Ethiopic needs no shaping: it is a syllabary, so the vowel is written into the letterform rather than
hung on it as a sign, and one codepoint is one glyph. Nothing reorders, nothing joins, there is no
bidirectional work — the text takes the plain path through the engine and breaks at its spaces like a
roman paragraph. Noto Serif Ethiopic is bundled: `\font ethiopic 12 regular` (or the aliases
`\font amharic` and `\font tigrinya`), with a bold cut (`\font ethiopic 12 bold`). It covers the
Ethiopic block along with the Supplement and both Extended blocks. Ethiopic's own punctuation (`፡`
`።` `፣` `፤`) and numerals (`፩ ፪ ፫`) are typed literally. See [Ethiopic](/guide/ethiopic/) for the
full treatment.

## Thai

Thai is written without spaces between words and uses them to separate phrases instead, so a run of it
would reach the line breaker as one box and overflow the measure. The breaker offers somewhere to break
between orthographic clusters, and never parts a vowel or tone mark from its consonant, nor strands a
pre-posed vowel from the consonant that follows it. Charm is bundled: `\font thai 12 regular` (or
`\font charm`), with a bold cut.

Vowels and tone marks are placed on their consonant by the font's anchors, so the stacked combinations
Thai builds set correctly.

**One limitation to know.** Thai lines properly break at *word* boundaries, and finding those needs a
dictionary, which texish does not carry — so a cluster break may land inside a word. Because of that it
is offered only as a last resort, at a heavy penalty: text with normal phrase spacing breaks at those
spaces and never sees one.

## Right-to-left scripts

`\rtl` and `\ltr` set the paragraph base direction. Faces are bundled for both scripts, each in a
regular and a bold cut: `\font hebrew` (Noto Serif Hebrew) and `\font arabic` (Noto Naskh Arabic),
with the traditional book hands `\font amiri` (a Naskh alternative to Noto for Arabic) and
`\font ezra` (Ezra SIL, the Biblia Hebraica Stuttgartensia face, with vowel points and cantillation
marks) alongside them. Hebrew niqqud, Arabic cursive joining, the lam-alef and Allah ligatures, and
Arabic harakat are all applied automatically from the text in logical order — see
[Right-to-left text](/guide/right-to-left/) for the full treatment.

## Text symbols

| Command | Symbol |
|---------|--------|
| `\copyright` `\textregistered` `\texttrademark` | © ® ™ |
| `\dag` `\ddag` `\S` `\P` | † ‡ § ¶ |
| `\pounds` `\textdegree` `\textbullet` | £ ° • |
| `\textemdash` `\textendash` | — – |
| `\char{codepoint}` | the character with that Unicode code point (`\char{8364}` is €), set as ordinary text in the current font |

## Mathematics

| Command | Effect |
|---------|--------|
| `$…$` `$$…$$` | inline and display math |
| `^` `_` | super/subscript |
| `\displaystyle` `\textstyle` `\scriptstyle` `\scriptscriptstyle` | set the style for the rest of the enclosing sub-formula; `{\displaystyle …}` enlarges one part of a formula |
| `\frac{a}{b}` `a \over b` `a \atop b` | fractions (`\atop` stacks with no rule) |
| `\frac rule:<dim> left:<delim> right:<delim> style:<style> {a}{b}` | a fraction with the bar thickness (`0` for none), fences around the stack, and the style all chosen — the general form the others are presets of |
| `\dfrac{a}{b}` `\tfrac{a}{b}` | forced display-style / text-style fractions |
| `\binom{n}{k}` `\dbinom` `\tbinom` | binomial coefficients |
| `\sqrt{x}` `\sqrt[3]{x}` | roots |
| `\sum` `\int` `\prod` `\limits` `\nolimits` | big operators (`\nolimits` forces scripts to the side) |
| `\sin` `\cos` `\arcsin` `\arctan` `\log` `\exp` `\lim` `\max` `\det` `\Pr` … | the standard upright operator names |
| `\operatorname{…}` | an upright custom operator (like `\sin`, with operator spacing) |
| `\bmod` `\pmod{m}` `\mod{m}` `\pod{m}` | modular-arithmetic forms |
| `\implies` `\impliedby` `\iff` | spaced implication arrows |
| `\ldots` `\cdots` `\vdots` `\ddots` `\dots` | ellipses (`\dots` is the low one, as `\ldots`) |
| `\left( … \right)` | stretchy delimiters, sized to the formula between them |
| `\big(` `\Big(` `\bigg(` `\Bigg(`, each with `l`, `r` or `m` (`\bigl(` … `\bigr)`, `\bigm\|`) | a delimiter at one of TeX's four fixed sizes, by plain TeX's rule, scaled with the type; the suffix makes it an opener, a closer or a relation, none an ordinary symbol. The delimiter follows bare or braced; `.` draws nothing |
| `\fence size:<n> class:<open\|close\|rel\|ord> {(}` | a delimiter at a size you choose, for a fence that stands on its own; `size:0` is the plain glyph and each step climbs the font's variants (default `size:1`). The class follows the delimiter unless `class:` overrides it |
| `\hat` `\vec` `\widehat` | accents |
| `\overbrace{…}` `\underbrace{…}` | a horizontal brace spanning the content, above or below it; a script on it rides over the brace (`\overbrace{a+b}^{n}`) |
| `\vcenter{…}` | set a box centred on the math axis rather than on the baseline |
| `\overset{a}{b}` `\underset{a}{b}` `\substack{a \\ b}` | stack material above / below / in a script pile |
| `\boxed{…}` | a framed formula |
| `\overline{…}` `\underline{…}` | a rule over / under the content; both also work in text, where `\overline` is the bar of an active-low signal name (`R/\overline{W}`) |
| `\text{…}` `\mathcal{…}` | upright / calligraphic |
| `\mono{…}` `\sans{…}` `\serif{…}` | in a formula, text in that face, as `\text{\mono{…}}`: `$100 \times \mono{people}$` sets "people" in code type |
| `\mathbf` `\mathit` `\mathrm` `\mathsf` `\mathtt` `\mathbb` `\mathfrak` | math alphabets (bold, italic, roman, sans, mono, blackboard, fraktur) |
| `\phantom` `\hphantom` `\vphantom` | reserve a box's size without drawing it |
| `\smash{…}` | draw a box but report zero height and depth |
| `\longrightarrow` `\rightleftharpoons` | long / equilibrium arrows |
| `\,` `\:` `\;` `\!` `\quad` `\qquad` | thin / medium / thick / negative-thin / 1em / 2em space. As in TeX, `\quad` and `\qquad` begin a paragraph when met between paragraphs (they are `\hskip`s); the four thin spaces do not, as LaTeX's `\,` is a vertical kern there |
| `<n>mu` | a math unit, 1/18 em — the unit those spaces are measured in, usable wherever a dimension is (`\hskip 3mu`, `\set g {0mu plus 6mu}`) |
| `\matrix` `\pmatrix` `\bmatrix` `\vmatrix` `\Vmatrix` `\Bmatrix` `\smallmatrix` | matrices |
| `\cases{ a & if $b = 0$ \cr … }` | plain TeX's piecewise definition: first column math, second column **text** (upright, a quad over; `$…$` inside opens math) |
| `\begin{cases}…\end{cases}` | amsmath's piecewise definition: both columns math, `\\` between rows, words in `\text{…}` |
| `\begin{aligned}…\end{aligned}` | equations aligned on their `&` relations (`\\` between rows); also `gathered` (centred rows) and `split` |
| `\begin{array}{spec}…\end{array}` | LaTeX's array: one column per `l`, `c` or `r` in the spec (flush left, centred, flush right), `|` for a vertical rule between columns (`||` doubles it); `&` between cells, `\\` between rows, `\hline` at the start of a row (or after the last `\\`) for a rule across. Cells are set in text style, each column padded by half an em on both sides. A row with more cells than the spec has columns is an error |
| `\begin{align*}…\end{align*}` `\begin{gather*}…` `\begin{equation*}…` | amsmath's unnumbered displays, used between or within paragraphs (not inside math): `align*` is `$$\begin{aligned}…\end{aligned}$$`, `gather*` the same with `gathered`, `equation*` a plain `$$…$$` |
| `\eqno(…)` `\leqno(…)` | display equation number, flushed to the right margin / the left |

## Boxes, spacing, and pages

| Command | Effect |
|---------|--------|
| `\hbox` `\vbox` `\vtop` | explicit boxes; a bare `\hbox` between paragraphs is a line of its own |
| `\mbox{…}` | an unbreakable horizontal box of its natural width; like every LR box (`\makebox`, `\fbox`, `\colorbox`, `\rotatebox`, `\raisebox`, …) it is horizontal material, so between paragraphs it begins one, as in LaTeX |
| `\makebox[width][l\|c\|r\|s]{…}` | a box of a set width, content aligned (width = a dimension or a `\linewidth` factor) |
| `\parbox[t\|c\|b][height][t\|c\|b\|s]{width}{…}` | set text (one or more paragraphs) in a box of the given width, aligned on the baseline; the optional `[height]` fixes the box height and `[inner-pos]` places the content within it (top/centre/bottom/stretch, default = outer pos) |
| `\begin{minipage}[t\|c\|b][height][t\|c\|b\|s]{width}…\end{minipage}` | the environment form of `\parbox`, same optional `[height]`/`[inner-pos]` (over the `\beginminipage`/`\endminipage` primitives) |
| `\wrapbox{side}{width}{…}` | anchor a box at the left/right margin so following text wraps beside it |
| `\wrapshape{shape}{side}{width}{…}` | the same, with text following a non-rectangular silhouette |
| `\cutout{width}{height}{side}` `\cutshape{shape}{width}{height}{side}` | reserve a rectangular / shaped hole in the running text |
| `\clearwrap` | drop past the foot of the current wrap before the next full-width block |
| `\newlength{name}` `\setlength{name}{d}` `\addtolength{name}{d}` | declare / set / adjust a length (a dimension variable, read back as `\name`) |
| `\centerline` `\leftline` `\rightline` `\centering` | alignment |
| `\centerpar{…}` `\leftpar{…}` | a display line that may be too long: exactly `\centerline` / `\leftline` when it fits the measure, else a paragraph of centred / ragged-right lines broken to it (a font switch inside sets their leading). The titles of `document` and `book` use them |
| `\rlap` `\llap` | zero-width overlap boxes |
| `\kern` `\hskip` `\vskip` | rigid / glue spacing; `\kern` is horizontal in a paragraph or `\hbox` and vertical on the page or in a `\vbox`/`\vtop` |
| `\strut` | an invisible zero-width box one baselineskip tall, so a line keeps a regular height and depth whatever its glyphs |
| `\nointerlineskip` | no interline glue before the next box on the vertical list (that one box only), so it sits directly under what precedes it — as after an `\hrule`, which does the same, as in TeX. Works inside `\noalign` |
| `\offinterlineskip` | no interline glue between any boxes for the rest of the group (`lineskip` 0, `lineskiplimit` at its maximum), so strutted `\halign` rows and their `\vrule`s meet exactly. `baselineskip` is left as it is, so `\strut` keeps its size |
| `\smallskip` `\medskip` `\bigskip` | named vertical gaps |
| `\par` | end the current paragraph (the explicit form of a blank line; useful inside a macro) |
| `\indent` `\noindent` | force / suppress the next paragraph's indent |
| `\endparenv` | end a block that is part of the paragraph around it, as LaTeX's `\@endparenv` ends a list: the open paragraph is broken and the indent left off, so text written straight after continues flush, while a **blank line** after it makes the next paragraph indented. A line in between that sets nothing (a `\label`) does not end the watch. Unlike `\noindent` it opens no paragraph. The list environments and the code listings end this way. The flush start reaches no further than the environment the block ends: after the `\end` of an environment whose body ends with a listing or a list (an exercise ending in `\code{…}`), what follows opens as it would after that environment ending in text |
| `\leavevmode` | begin a paragraph if none is open, keeping the running indent state — for inline content led by a box (e.g. a superscript) that a plain character would otherwise have started |
| `\rtl` `\ltr` | set the paragraph base direction right-to-left / left-to-right (see [Right-to-left text](/guide/right-to-left/)) |
| `\newpage` | end the current page and start a new one |
| `\needspace{dim}` | end the paragraph, and start a new page if less than `dim` is left on this one (LaTeX's `\needspace`) — before the last items of a list, say `\needspace{4\baselineskip}`, so they are not split. Nothing on an empty page or inside a box |
| `\keeptogether{…}` | set the body on one page: built as a `\vbox`, moved to the next page if it does not fit, and never broken inside — a `\codefile` listing and the `\verbatimfile` output after it. Its lines are spaced from the text around them as they would be without it, and its footnotes, floats and marks go to the page. A body taller than a page is set loose instead, breaking where it must |
| `\ignorespaces` | swallow the spaces that follow, expanding macros on the way and counting a single line break as a space (a blank line still ends the paragraph) — at the end of a macro body, or before an argument (`\ignorespaces\t`) so `\f{` with its text on the next line starts flush |
| `\vfil` `\vfill` `\vss` `\hfil` `\hfill` `\hss` | stretchable fill |
| `\lower` `\raise` | shift a box vertically; the box may come from a macro or a register (`\box`, `\copy`), and the amount may be signed (`\lower-\d`), as may `\kern`, `\hskip`, `\vskip` and a `to:` size |
| `\setbox` `\box` `\copy` `\unhbox` `\unvbox` `\wd`/`\ht`/`\dp` `\isvoid` | box registers, their dimensions, splicing, and the empty test. As in TeX, `\unhbox` between paragraphs begins one, and `\unvbox` inside a paragraph ends it first |
| `\vsplit name to:<dim> [minlines:<n>]` | cut a saved vbox at a page-style breakpoint. `minlines:` forbids a cut that leaves fewer than `n` lines on either side — a line being any item with height that is not space (a line of a paragraph, a display, a picture, a nested box); with no cut that honours it the whole box is the top piece |
| `\beginvbox name` … `\endvbox` | the environment form of `\setbox name \vbox{…}`: the material between them is set at the current `\hsize` into a vbox saved in register `name`. The body is read straight from the input, so an environment can wrap it and `\code`/`\verb` in it still read raw; the pairs nest |
| `\pageroom` | how tall a box contributed now may be and still fit on the current page, as a dimension (TeX's `\pagegoal` less `\pagetotal`): the text height less everything on the page, footnotes and floats included, and less the `lineskip` above a tall box; `\vsize` on an empty page. Inside a box there is no page, and it is `16383.99998pt` |
| `\columns {n} {…}` | set the body as *n* columns that flow across pages, the last page balanced (`gap:<dim>` before `{n}` sets the gutter) |
| `\leaders` `\cleaders` `\xleaders` | fill horizontal space by tiling a box |
| `\dotfill` `\hrulefill` | a dotted / ruled leader (e.g. contents lines) |
| `\discretionary{pre}{post}{no}` `\softhyphen` | author-controlled break points |
| *(between paragraphs)* | horizontal material begins a paragraph, keeping the running indent state, as in TeX: text, `\hskip` and the `\hfil` family, `\quad`/`\qquad`, `\vrule`, the leaders, `\discretionary`/`\softhyphen`, `\unhbox`, `\href`/`\url`, the LR boxes (`\mbox`, `\fbox`, …), `\raise`/`\lower`, `\includegraphics`/`\image`/`\usebitmap`. A bare `\hbox`, `\vbox`, `\parbox` or minipage does not — they are boxes on the vertical list |
| `\shipout{…}` | set the material as an hbox and ship it at once as a page of its own at the page's top-left corner — no margins, no head or foot, no advance of `pageno`; what is still on the current page waits for the next one (TeX's `\shipout`) |
| `\penalty` `\nobreak` `\eject` | page- and line-break control (breaks are chosen by cost); in a paragraph `\penalty -10000` ends the line there, keeping the glue before it, so `\hfil\penalty -10000` leaves the line ragged. A space between paragraphs is a break only after material; marks and anchors (`\label`, `\index`, contents entries, bookmarks, `\mark`) are looked through, so one written after a `\nobreak` opens no break |
| `\addpenalty{n}` | put a penalty above the space at the foot of the vertical list — the whole run of it, and any labels or marks among it — rather than after it, as LaTeX's `\addpenalty` does. `\addpenalty{10000}` after a block has ended keeps what follows with the block's last line, spacing unchanged. Does nothing inside a paragraph |
| `\topinsert` `\midinsert` `\botinsert` | plain-TeX edge floats (the `float` package builds `\figure`/`\table` on these). A float the current page cannot hold waits for the next page, and the text after it goes on filling this one, as in LaTeX; floats keep their order, and a forced break (`\eject`, a new chapter) first ships any that are waiting, on pages of their own |
| `\set intextsep {12pt plus 2pt minus 2pt}` | the space above and below a float kept here (`h` placement) in the running text (default 1.2em plus 0.2em minus 0.2em, LaTeX's `\intextsep`); none above at the head of a page. Top and bottom floats keep `floatsep` / `textfloatsep` |
| `\addvspace{glue}` | vertical space between blocks: ends an open paragraph and adds the glue to the vertical list, but inside a horizontal box (an `\hbox`, a `\centerline`) does nothing, where `\vskip` would set the glue sideways. `\caption` sets its space above with it |
| `\mark{…}` | drop a mark for running heads (`topmark`/`firstmark`/`botmark`/`headmark`) |
| `\submark{…}` | the same in a second, independent stream (`topsubmark`/`firstsubmark`/`botsubmark`/`headsubmark`), so a two-sided head can name a division on one side of an opening and a subdivision on the other |

The framing primitives read `fboxsep` / `fboxrule`; box and page behaviour is tuned through the
[parameters](/reference/parameters/) (`hsize`, `parindent`, `baselineskip`, `tolerance`, the page-break
penalties, and so on).

## Rules, frames, and transforms

| Command | Effect |
|---------|--------|
| `\hrule` `\vrule` | a horizontal / vertical rule; `width:…`, `height:…`, `depth:…` size it; as in TeX, `height:` and `depth:` may be negative (the ink runs from −depth to height, and nothing is painted when their sum is not positive — `height:2.8 depth:-2.3` is a raised 0.5pt bar). As in TeX, `\hrule` is 0.4pt high and 0pt deep and runs to the width of its box, and the box after it gets no interline glue (strut a table's rows); `\vrule` is 0.4pt wide and runs to the height and depth of its line. `\vrule` is horizontal material: between paragraphs (or at the top of a float or `\vbox`) it begins a paragraph, keeping the running indent state, as in TeX. `\hrule` is vertical: inside a paragraph it ends the paragraph and goes on the vertical list below it, as in TeX (inside an `\hbox` it stays in the box) |
| `\fbox{…}` `\framebox{…}` | frame the content (padding `fboxsep`, rule `fboxrule`, current pen colour) |
| `\colorbox[alpha]{color}{…}` | fill the content's background with a colour, no frame (translucent via `[alpha]` or `#RRGGBBAA`) |
| `\fcolorbox{frame}{bg}{…}` | frame in one colour around a body filled with another (either may be `#RRGGBBAA`) |
| `\rotatebox{deg}{…}` | rotate the content counter-clockwise about its left baseline |
| `\scalebox{factor}[yfactor]{…}` | scale the content (one factor scales uniformly) |
| `\reflectbox{…}` | mirror the content left-to-right |
| `\resizebox{w}{h}{…}` | scale to a width and height (`!` for either keeps the aspect ratio) |
| `\raisebox{lift}{…}` | raise the content, adjusting its reported height and depth |

## Tables

| Command | Effect |
|---------|--------|
| `\halign{template \cr rows}` | a column-aligned table; `#` marks the cell slot in the template, `&` separates cells, `\cr` ends a row. Each cell — its template around the entry — is set in a group of its own, so a declaration in a cell ends with it and `{\ttfamily#}` sets the entry in mono; a `\vrule` with no height runs the full height and depth of its row. Met inside a paragraph, `\halign` ends the paragraph first, as in TeX |
| `\noalign{…}` | between rows of an `\halign`, insert material (often an `\hrule`) outside the column alignment |
| `\omit` | at the start of a cell, skip its template and set the cell plain |
| `\tabular{cols}{body}` | the LaTeX form: `cols` is `l`/`c`/`r` columns and `\|` rules; the body uses `&`, `\\` and the rules below. As in LaTeX it sets **one box in horizontal mode**: between paragraphs it opens one (so `\centering` centres it, `\noindent` sets it flush), and in a line it is centred on the math axis — `pos:t` hangs it from its first row, `pos:b` stands it on its last (`\tabular pos:t {ll}{…}`). Each column is padded by `tabcolsep` on both sides with any `\|` rule outside the padding, and every row carries a strut of the surrounding `baselineskip`, the rows meeting with no interline glue, so vertical rules run unbroken. Only a `\\` outside every brace ends a row: inside a group of a cell it is a literal backslash (`\mono{C:\\dir}`). `\textbackslash` (or `\backslash`) is a backslash by name that works anywhere, a cell included. `\verb` does not work in a cell (the body is read as tokens first); use `\mono{…}` |
| `\hline` | in a `\tabular`, a 0.4pt rule across the whole table, touching the rows |
| `\toprule` `\midrule` `\bottomrule` | in a `\tabular`, the booktabs rules: top and bottom 0.08em heavy, mid 0.05em, with 0.4ex of space above a rule and 0.65ex below it (none above the top rule, none below the bottom one) — the look a textbook table wants, with no vertical rules |
| `\set tabcolsep {6pt}` | the padding on each side of a `\tabular` column (default 6pt, LaTeX's `\tabcolsep`); `\set tabcolsep {0}` makes columns abut |

## Verbatim and code

| Command | Effect |
|---------|--------|
| `\verb<delim>…<delim>` | inline verbatim: the char after `\verb` delimits, the text is set literally in monospace |
| `\code[language]{…}` | a code listing in the code face; `[language]` syntax-highlights it (see the code environment for unbalanced braces) |
| `\codefile lang:L lines:A-B region:R {path}` | a code listing read from a file, set as `\code` sets one; the language defaults to the file's extension when a grammar of that name exists (else plain) — `.py` is `python`, `.sh` `bash`, `.sc` `scala`, `.h` `c`, `.scm`, `.ss` and `.sld` `scheme`, `.lsp` and `.cl` `lisp`, `.f`, `.for`, `.f77` and `.f90` `fortran`, `.hs` `haskell`, `.sml`, `.sig` and `.fun` `sml`, `.st` `smalltalk`, `.sim` `simula`, `.alg` and `.a60` `algol`, `.bnf` `bnf`, `.sql` `sql`, `.pl`, `.pro` and `.prolog` `prolog`, `.erl` and `.hrl` `erlang`, `.go` `go`, `.rs` `rust`, and `.clj`, `.cljs`, `.cljc` and `.edn` `clojure` |
| `\verbatimfile lines:A-B region:R {path}` | a file set plain in the typewriter face, as the `verbatim` environment sets its body — in the same `verbatim…` listing style, not `code…` — for a program's output |

`\codefile` and `\verbatimfile` resolve a relative path against the directory of the file that
holds the command, so an `\include`d chapter names its code relative to itself. A body kept by a
`\newrawenvironment` and read again later with `\scantokens dir:D {…}` — `D` being the `rawdir`
kept with it — still counts as written in its own file; that is how a `solution` printed at the
back resolves the paths it was written with. All options are
optional: with none the whole file is set. `lines:` takes a 1-based inclusive range — `5`, `3-10`,
`3-` (to the end) or `-10` — numbered as an editor shows the file. `region:` takes the lines between
`tag::R[]` and `end::R[]` marker lines (Asciidoctor's convention), each a line comment on its own
line: `// tag::loop[]`, `# end::loop[]` (`//`, `#`, `--` and `;` open one). A region may be tagged
more than once (its pieces are joined) and regions may nest. Marker lines — of every region — never
appear in the listing, and leading and trailing blank lines are dropped. Every other character is
kept: a whole file is set byte for byte, leading spaces included, as LaTeX's `\verbatiminput` and
`\lstinputlisting` set it — program output whose every line begins with spaces keeps them. Only a
`\codefile` excerpt, `lines:` or `region:`, has the indentation common to its lines stripped, so a
region cut from inside a function sits at the margin; `\verbatimfile` never strips. An excerpt is
coloured as its lines stand in the whole file, so one that starts inside a block comment, a multi-line
string or a class body is coloured as it is there. The exception is a `lang:` other than the file's own
language, for a program quoted inside some other kind of file: the excerpt is then read alone. A missing file,
an unknown or unclosed region, an empty range, and `lines:` with `region:` together are errors.

In every listing — `\code`, the `code` and `verbatim` environments, `\codefile` and
`\verbatimfile` — a tab expands to the next 8-column stop, as a terminal shows it
(`one⇥two` is `one     two`), rather than being set as one space.

`\verb` and `\code` read their text raw from the input, so — like LaTeX's `\verb` — they cannot be produced by a
macro. `\code` styles a listing by the theme named in `codetheme` (`\set codetheme {print}`); the
`code` environment takes its language from `codelang`.

| Theme | For |
|-------|-----|
| `onelight` (the default), `github-light`, `solarized-light`, `gruvbox-light` | colour, on a white page |
| `onedark`, `github-dark`, `solarized-dark`, `gruvbox-dark`, `monokai`, `dracula`, `nord`, `tokyo-night`, `catppuccin-mocha` | colour, on a dark background |
| `print` | a book printed in black ink only (Amazon KDP's standard black-and-white interior), where every colour theme's hues print as greys a reader cannot tell apart |

The colour themes vary only the ink. `print` varies the cut instead: keywords are **bold** black,
comments *italic* mid-grey (`#666666`), strings regular dark grey (`#4d4d4d`), and everything else
regular black — so keyword, identifier, string and comment stay distinct in pure black ink, and no
grey is light enough to break up on the press. The bold and italic are JetBrains Mono's own cuts;
an installation without the font tree has only the regular and bold cuts compiled in, and there a
comment falls back to upright grey.

texish bundles TextMate grammars for `algol` (ALGOL 60), `avin`, `b`, `bash`, `bnf` (Backus–Naur form, as the ALGOL 60 report writes it), `c`, `clojure`, `erlang`, `fortran`, `go`, `haskell`, `java`, `json`, `lisp` (Common Lisp), `prolog`, `python`, `rust`, `scala`,
`scheme`, `simula`, `smalltalk`, `sml` (Standard ML), `sql`, `sysl` and
`texish` — `b` being Thompson and Ritchie's language before C, with its `*n`-style escapes. Any other
language is highlighted by putting its grammar, named `<language>.tmLanguage.json`, beside the
document — or in a `grammars/` folder under the installation or `$TEXISHHOME`. A file found there
shadows the bundled grammar of the same name, so a document can also carry a newer grammar than texish
was built with. The search is the one `\usehyphenation` makes for a pattern file.

### Listing style

A listing's look is set with variables, read when the listing is set. `code…` styles `\code` and the
`code` environment (and `\codefile`); `verbatim…` styles the `verbatim` environment and `\verbatimfile` — the same names with that prefix —
so a book can show code one way and the output it prints another. The two families are independent.
Every one is unset by default, and with none set a listing looks exactly as it always has. For one
listing, set them in a group: `{\set codebackground none \code{…}}`.

| Variable | Effect |
|----------|--------|
| `codefont` | the typeface the listing is set in (default `jetbrains`, JetBrains Mono). `verbatimfont` defaults to the typewriter member of the current family (Latin Modern Mono), so `\set verbatimfont {jetbrains}` sets program output in the same face as the code |
| `codesize` | the listing face's size in points (default: the running size) |
| `codeleading` | baseline-to-baseline distance in the listing (default: 1.2 × `codesize`) |
| `codeabove`, `codebelow` | extra space before and after the listing. A page may break at the space below a listing, never at the space above it, so the line that introduces a listing is not left at the foot of a page without it |
| `codebackground` | a tint behind the listing (a colour; `none` turns it off) |
| `codeframe`, `codeframewidth` | a frame round the listing in this colour, this thick (default 0.4pt) |
| `codebar`, `codebarwidth` | a rule down the left side, this colour, this thick (default 2pt) |
| `codepadding` | space between a decoration and the text, on all four sides (default 4pt when decorated) |
| `codeminlines` | the fewest non-blank lines of a listing a page break may leave at either end (default 1: no control); `2` means a break never strands one line at the foot or head of a page. A blank line does not count, so `import avin.io`, a blank line and the program never breaks after the blank line with the import alone above it |
| `codekeeplines` | a listing of at most this many lines is never broken (default 0: off): it moves whole to the next page, and a box that breaks across pages (`box`'s `framed` and its kinds) does not cut it. `10` keeps any listing of up to ten lines whole |
| `codelinepenalty` | the penalty for a page break between two lines of the listing (default 0) |
| `codeblankpenalty` | the penalty for a page break straight after a blank line of the listing (default 0); negative is a bonus |
| `verbatimfont`, `verbatimsize` … `verbatimkeeplines` | the same, for the `verbatim` environment and `\verbatimfile` |

**Breaking a listing at a blank line.** A listing breaks across pages between any two lines, by the
page builder's usual cost (badness plus penalty). A positive `codelinepenalty` and a negative
`codeblankpenalty` make it prefer the blank line between two functions to a break that leaves a doc
comment at the foot of one page and its function at the head of the next. Penalties only trade
against a page's badness, so on a ragged-bottom page give `topskip` some stretch, as plain TeX's
`\raggedbottom` does — then a page ends at a blank line a few lines short rather than mid-function:

```
\set raggedbottom {1}
\topskip 10pt plus 60pt
\set codelinepenalty 100
\set codeblankpenalty -100
```

In a decorated listing (one with a tint, a frame or a bar), empty lines beside the break are dropped, as
the space at a page break is, so neither piece begins or ends with an empty strip.

With those values a page gives up as much as about 75pt (six lines at 12pt leading) to end at a blank line. Lines inside
the `codeminlines` margins stay unbreakable whatever the penalties; those margins count only non-blank
lines, so the blank-line bonus can never leave a lone first or last line of code. A listing no longer
than `codekeeplines` is not broken at all.

A decorated listing spans the measure, and the decorations combine (a tint with a bar, a frame with
a tint). A listing breaks across pages between any two lines (subject to `codekeeplines`,
`codeminlines` and the penalties above); each page's
piece keeps its tint, side rules and bar and has `codepadding` above and below its text, but a frame
is left **open** at the break — its top edge belongs to the first piece, its bottom edge to the last. Colours in hex
are braced: `\set codebackground {#f2f2f2}`. A listing line wider than the measure (less the
decoration's insets) is set as written and reported as `overfull listing line N`, as an overfull
`\hbox` is; that warning is given whatever the style.

Whatever the style, a listing belongs to the paragraph around it, as with LaTeX's `listings`: text
written straight after it continues flush, and only after a blank line (or a line holding only `}`)
does a new, indented paragraph begin. The face switch is confined to the listing, so the text after
it is spaced and led exactly as before it.

## Language

These set the document's language, which decides both the hyphenation patterns the line breaker uses
and the typography the language sets its punctuation by. A document starts in `en-us`, as in TeX.

| Command | Effect |
|---------|--------|
| `\usehyphenation{tag}` | load the patterns texish bundles for a language tag (`en-us`, `de-1996`, `hi`, …) and make it the document language; `\usehyphenation{none}` turns hyphenation off |
| `\loadhyphenation{lang}{path}` | load Liang patterns from a `.tex` file and make `lang` the document language |
| `\language{lang}` | switch to an already-loaded language (`en-us` always is); `\language{none}` turns hyphenation off |

texish bundles 78 languages. Five — `en-us`, `es`, `fr`, `it`, `pt` — are compiled into the binary
and the rest are files in the installation's `hyphenation/` folder; `\usehyphenation` reaches both
alike, so a document names a language without knowing which tier it is in. The full list, and what a
pattern file carries besides its patterns, is in the [Hyphenation guide](/guide/hyphenation/).

Declaring French — `\usehyphenation{fr}`, or any regional tag built on it — also switches on French
spacing of high punctuation. French sets a space before the colon, semicolon, exclamation and question
marks, and inside its guillemets: a full space before the colon, a narrower one before the rest. That
space neither stretches when the line is justified nor offers the line breaker a place to break, so the
mark cannot drift from its word or be carried alone to the head of the next line. Type the space or
leave it out as you prefer — `« Oui ! »` and `«Oui!»` set alike — and the comma and full stop, which
French sets tight as English does, are left alone.

## Hooks

| Command | Effect |
|---------|--------|
| `\addtohook{name}{code}` | append an unevaluated code fragment to a named hook |
| `\usehook{name}` | run every fragment registered on a hook, in order |

## Page geometry

`\geometry` sets the page frame the way LaTeX's geometry package does, but with texish
`name:value` options instead of a `key=value` list. It resolves the sheet, the text size,
and the margins, then sets `paperwidth`/`paperheight`, `hsize`/`vsize` and `hoffset`/`voffset`
globally — so a `\geometry` in the preamble holds for the whole document, and a later call
re-frames the pages that follow it (as LaTeX's `\newgeometry` does).

Each axis is three lengths that add up to the sheet — `left` + `textwidth` + `right` = `paperwidth`,
`top` + `textheight` + `bottom` = `paperheight` — and `\geometry` solves for whichever were not given:

- **Two given:** the third is the remainder. `\geometry left:2in right:1in` makes the text what is left.
- **The text size alone:** the block is centred, as in LaTeX.
- **One margin alone:** the opposite margin keeps its current value and the text takes the rest, so
  `\geometry paper:a5 left:2cm` keeps the 1in right margin.
- **Nothing on the axis:** both margins keep their current values and the text follows the sheet. So
  `\geometry paper:a5` on its own keeps the default 1in margins and sets a 276pt text width, and a
  frame set by an earlier `\geometry` or by a package survives a later change of paper.
- **All three given:** they must add up to the sheet.

`margin` fills in whichever margins of both axes are not named (`hmargin`/`vmargin` for one axis).
`headsep` and `footskip` place the running head and foot within the top and bottom margins; they are
not part of the solve. It is an error, naming the lengths involved, when the three lengths do not add
up, when the solution leaves a negative margin or no room for text, when an option is not one listed
below (the message lists the valid ones), when a length option is given something that is not a
length, and when the paper changes after page content has begun — the output surface is sized from
the paper at the first content.

| Option | Effect |
|--------|--------|
| `paper:<name>` | a named sheet: `letter`, `legal`, `a3`, `a4`, `a5`, `a6`; the trade names `us-trade` (6x9), `digest` (5.5x8.5), `royal` (6.14x9.21), `crown-quarto` (7.44x9.69), `executive` (7x10); or any `<width>x<height>` in inches, with an optional unit suffix (`in`, `mm`, `cm`, `pt`) |
| `paperwidth:<dim>` `paperheight:<dim>` | the sheet size explicitly |
| `landscape:on` `portrait:on` | swap the sheet to its wider / taller orientation |
| `margin:<dim>` | one length for all four margins (`hmargin`/`vmargin` for one axis); a margin named individually wins |
| `left:` `right:` `top:` `bottom:<dim>` | the four margins individually; one alone keeps the opposite margin |
| `textwidth:` `textheight:<dim>` (or `width:`/`height:`) | the text-block size directly |
| `centering:on` | centre the text block (`hcentering`/`vcentering` for one axis) |
| `headsep:` `footskip:<dim>` | the running-head and running-foot gaps |
| `twoside:on` | print both sides: the text block is mirrored on verso (even-folio) pages |
| `inner:` `outer:<dim>` | the horizontal margins named by their relation to the binding; either one turns `twoside` on |

The `<width>x<height>` form covers the print-on-demand paperback trims (Amazon KDP, IngramSpark): `paper:5x8`,
`paper:5.5x8.5`, `paper:6x9`, `paper:6.14x9.21`, `paper:7x10`, `paper:8.5x11` and the rest, and `paper:148x210mm`
for a metric sheet.

Example: `\geometry paper:a4 margin:2cm` or `\geometry left:2in right:1in top:1.5in bottom:1in`.

Two-sided, the frame given is the *recto*, and every verso reflects it about the page's vertical
centre — the recto's outer margin becomes the verso's inner one, carrying the running head and foot
with the body. So `\geometry paper:a5 inner:22mm outer:14mm` leaves 22mm against the spine on every
page of the book, not on every odd one. The reflection is of the resolved frame, so it holds however
the margins were specified, and it follows `pageno`, the folio a page prints, rather than a count of
sheets. The `document` format's `\ifrecto{…}{…}` and `\cleardoublepage` build on the same parity:
the first chooses a branch by side, the second opens the next material on a recto, inserting a blank
leaf when it would otherwise fall on a verso.

## Page arrangement

`\arrange` chooses how finished logical pages are placed onto physical sheets — the output
routine. The default ships one page per sheet; the booklet arrangements and `nup` group several.
It must appear in the preamble, before any content, because the arrangement fixes the physical
sheet size when the output surface is created. Imposition happens in box space, above the
rendering backend, so it works on every output target.

| Form | Effect |
|------|--------|
| `\arrange simple` | one logical page per sheet (the default) |
| `\arrange two-up-booklet` | pages two-up in saddle-stitch folding order on a sheet twice as wide, each sheet folded once; the whole book nests as one signature |
| `\arrange four-up-booklet` | the two-up layout stacked two folded sheets high, on a sheet twice as tall as well; print, cut in half across the middle, then fold as the two-up booklet |
| `\arrange <booklet> duplexshift:<len>` | pull the front side `<len>` left to cancel a printer's front-to-back registration error (either booklet arrangement) |
| `\arrange two-up-booklet signature:<4k>` | fold into fixed groups of `4k` pages instead of one nested stack (also on `four-up-booklet`) |
| `\arrange nup rows:<r> cols:<c>` | tile an `r`×`c` grid of pages per sheet, in reading order |

The `two-up-booklet` arrangement sets the logical page with `\geometry` and lets the arrangement
size the sheet: for a pocket A6 booklet folded from A5 paper, `\geometry paper:a6 margin:10mm`
then `\arrange two-up-booklet` gives A5-landscape sheets carrying two A6 pages each. Print
double-sided, fold each sheet once down the middle, nest, and staple, and the pages read in order.
A run is padded with blank pages to a whole number of sheets. The name describes the imposition,
not the paper, so the same arrangement serves any page size — quarter-letter pages two-up on
half-letter sheets, say. Both booklet arrangements take `duplexshift:<len>` to cancel a duplexer's
front-to-back drift (see below).

The `four-up-booklet` arrangement prints the same booklet on the next paper size up for cutting: it
stacks the two-up layout two folded sheets high, so A6 pages fall four to an A4 sheet. Print
double-sided, cut the sheet in half across the middle into two half-height sheets, then fold and
nest those exactly as the two-up booklet — no page prints upside-down and nothing is slit. The
back is laid out for long-edge duplex; if a fold-test dummy comes out mis-collated, switch the
printer to long-edge binding. Padding blanks fall just before the last page, so the front and back
covers always land on the outermost sheet. If a duplexer lands the front a millimetre or two off
the back, `duplexshift:<len>` pulls every front side that far left to bring the two into register.

## Images and graphics

| Command | Effect |
|---------|--------|
| `\includegraphics[width=,height=,scale=]{path}` | place a PNG or JPEG; a missing or unreadable file is an error naming it |
| `\image{path}` | place an image at its natural size; like `\includegraphics` and `\usebitmap`, between paragraphs it begins one |
| `\defbitmap{name}{w}{h}{depth}{base64}` | define an inline bitmap from embedded data (so a package can carry a glyph) |
| `\usebitmap width:… height:… {name}` | place a bitmap defined by `\defbitmap` |
| `\picture {…}` | open a vector-graphics drawing, its box the size of its ink; `width:` / `height:` fix a size and keep the document's coordinates on that axis (ink spilling past a fixed size is reported), `padding:` adds space round the ink |

The drawing commands available inside `\picture` (paths, shapes, strokes, fills, transforms, text,
arrows) are listed in the [drawing reference](/reference/drawing/).

## Two-dimensional barcodes *(`\use{qrcode}`, `\use{datamatrix}`)*

| Command | Effect |
|---------|--------|
| `\qrcode[options]{data}` | encode the data and place the symbol, drawn as one vector rectangle per dark module |
| `\qrmatrix[options]{data}` | encode without drawing; the rows land in `qrmatrixvalue` as strings of `.` and `#` |

The data is read **verbatim**, so a URL's `//` is not a comment and `%`, `~` and `#` reach the
encoder as themselves. Options ride one optional `[key:value …]` bracket, and each has a document
variable behind it that sets the default for every later call:

| Option | Variable | Effect |
|---|---|---|
| `ecc:q` | `qrecc` | error correction `l`, `m`, `q` or `h` — default `q`, and raised automatically to the strongest level the chosen size still holds |
| `cell:3pt` | `qrcell` | the side of one module, in any length `\calc` understands |
| `quiet:4` | `qrquiet` | the light border, in modules — 4 is the standard's minimum |
| `dark:` | `qrdark` | the module colour; the pen colour in force by default |
| `light:white` | `qrlight` | the background; `light:none` leaves the page showing through |

The encoder is written in the document language rather than built into the engine — the mode
selection, the Reed-Solomon check codewords and the mask search are all `\calc`, `\for` and `\put`
over sequences.

### Data Matrix

| Command | Effect |
|---------|--------|
| `\datamatrix[options]{data}` | encode the data and place an ECC200 symbol |
| `\dmxmatrix[options]{data}` | encode without drawing; the rows land in `dmxmatrixvalue` |

A Data Matrix packs the same payload into rather less area than a QR code, which is why it is the
symbology of shipping labels and of parts marked directly. It has no error-correction setting —
ECC200 fixes it by symbol size — and so takes four options rather than five:

| Option | Variable | Effect |
|---|---|---|
| `cell:3pt` | `dmcell` | the side of one module |
| `quiet:1` | `dmquiet` | the light border, in modules — 1 is what the standard requires |
| `dark:` | `dmdark` | the module colour; the pen colour in force by default |
| `light:white` | `dmlight` | the background; `light:none` leaves the page showing through |

**Square symbols from 10×10 to 48×48**, carrying up to 174 codewords — a few hundred characters, or
twice that in digits, since a pair of digits costs one codeword. The rectangular symbols and the two
largest square ones are not built; a payload too long is reported rather than silently truncated.
Text is encoded as UTF-8, so a symbol carrying only ASCII is unambiguous, and no ECI is emitted.

## Book barcodes *(`\use{isbn}`)*

| Command | Effect |
|---------|--------|
| `\isbn[options]{978-…}` | the EAN-13 barcode of an ISBN, with the number as written over it and its digits under it. A wrong check digit is an error naming the right one; with twelve digits the check digit is worked out and added |
| `\ean[options]{digits}` | the same symbol for any EAN-13 number, with no line over it |

| Option | Variable | Effect |
|---|---|---|
| `scale:1` | `isbnscale` | the magnification of the standard size (37.3mm wide, bars 22.85mm long); 0.8 to 2 is within the standard |
| `height:` | `isbnheight` | the length of the bars, in any length `\calc` understands; follows the scale by default |
| `addon:` | `isbnaddon` | the five-digit add-on at the right: `90000` for no price, `51995` for US$19.95 |
| `dark:black` | `isbndark` | the colour of the bars and the text |
| `light:white` | `isbnlight` | the background; `light:none` leaves the page showing through |

Both packages load `barcode`, which holds what they share: the payload as bytes, and Reed-Solomon
over GF(256). Nothing calls `\use{barcode}` directly.

## Floats and text wrapping *(`\use{float}`)*

The package loads `document`, whose `\figure`/`\table` are the edge floats and whose `\caption`
it uses, and adds in-flow figures the text flows around, all sharing one caption sequence
(`\caption`, numbered on independent figure and table counters, filing into the lists of figures
and tables).

| Command | Effect |
|---------|--------|
| `\figure[htb]{…}` `\table[htb]{…}` | detach the body to a page edge (here / top / bottom) |
| `\wrapfigure{side}{width}{…}` `\wraptable{side}{width}{…}` | anchor the body at the margin (`side` = `l`/`r`); running text wraps beside it |
| `\wrapfigure[shape]{side}{width}{…}` | wrap text along a non-rectangular silhouette (`shape` = `ellipse`/`triangleup`/`triangledown`/`diamond`/`rect`) |
| `\caption{…}` | a numbered caption; the float it sits in decides whether it counts as a figure or a table |

Captions file into the lists of figures and tables that `document`'s `\listoffigs` / `\listoftabs`
print, resolved on the second typesetting pass.

## Framed boxes *(`\use{box}`)*

Tinted, ruled, titled boxes in the manner of LaTeX's tcolorbox and mdframed — notes, rule boxes,
biographies — that break across pages, and numbered kinds of them with labels and lists. See the
[document guide](/guide/document-format/#framed-and-tinted-boxes) for worked examples.

| Command | Effect |
|---------|--------|
| `\begin{framed}[settings][title]…\end{framed}` | a box around the body (paragraphs, lists, math, `\code`, a `\wrapfigure`); `settings` is run inside the box first (`\set boxbg {#eef4fb}`), `title` heads it. A box taller than the room left on the page is cut with `\vsplit` to fill it and continues on the next; the cut edges are open (no rule across them, square corners) and the title is on the first piece only. A box is never cut so that a piece is shorter than `boxminpiece`, so a short box moves whole to the next page instead |
| `\newboxkind{name}{Heading}{list}[within]{settings}` | define a numbered environment `\begin{name}[title]`: its own counter (within `chapter` or any counter given), the title `Heading N: title`, an entry in contents list `list`, and the number for a following `\label` (`\autoref` prints `Heading N`) |
| `\contentslist{list}{lofformat}` | the list of a kind's boxes (e.g. a "List of Biographies"), from the engine's general contents lists |
| `\boxkindtitle{heading}{number}{title}` `\boxtitleformat{title}` | the title's form and its style (bold); `\def` either to restyle |

| Variable | Default | Effect |
|----------|---------|--------|
| `boxbg` | `none` | background tint (a colour, or `none`) |
| `boxframe` | `all` | `all` (a rule on every side), `left` (a bar down the left only), or `none` |
| `boxrule` `boxrulecolor` | `0.6pt` `black` | the rule's width (for `left`, the bar's) and colour |
| `boxpad` | `6pt` | padding between the frame and the text, every side |
| `boxradius` | `0pt` | corner radius for `frame all` and for the tint of `frame none` |
| `boxtitlebg` `boxtitlecolor` | `none` `black` | the title bar's fill (`none`: a title line on the tint) and the title's colour |
| `boxabove` `boxbelow` | `8pt` `8pt` | space above and below the box |
| `boxparindent` `boxparskip` | `0pt` `4pt` | paragraph indent and paragraph space in the body; the body's first paragraph, after the title or at the top of an untitled box, always starts flush, as after a heading |
| `boxminpiece` | `36pt` | the least body height a piece may have when a box breaks |
| `boxminlines` | `1` (no control) | the fewest lines of the body a break may leave at either end, as `codeminlines` is for a listing. A line is a line of a paragraph (each list item's line counts), a display or a picture; `2` never strands one line — the last one-line item of a list, say — at the head or foot of a page. With no cut that honours it, the box moves on to the next page |
| `boxkeep` | `0` (off) | `1` keeps a box that fits on a page whole: rather than break it moves to the next page, as `codekeeplines` keeps a short listing. A box taller than a page breaks either way. Per box in its settings (`\begin{framed}[\set boxkeep {1}]`), per kind in `\newboxkind`'s settings (`\newboxkind{rule}{Rule}{rules}[chapter]{\set boxkeep {1}}`), or for every box with a `\set` before them |

Boxes shorter than a page are **not** kept whole by default: a box that does not fit in the room left is cut to fill
the page, as long as each piece keeps `boxminpiece` of body; only a box too short to cut that way moves whole.

## Theorems and proofs *(`\use{theorem}`)*

amsthm-style numbered environments — theorems, definitions, exercises — and proofs.

| Command | Effect |
|---------|--------|
| `\newtheorem{env}{Head}` | define environment `env`, numbered on a counter of its own: **Theorem 1.** |
| `\newtheorem{env}[other]{Head}` | share `other`'s counter (and its numbering) |
| `\newtheorem{env}{Head}[parent]` | number within `parent`, reset when it steps: `[chapter]` → 1.1, `[section]` in a book → 8.2.3 (a sectioning level prefixes its full number) |
| `\theoremstyle{plain\|definition\|remark}` | the style of the `\newtheorem`s after it: `plain` (default) bold head, italic body; `definition` bold head, upright body; `remark` italic head, upright body |
| `\begin{env}[note]…\end{env}` | a theorem, the note in parentheses in its head. A `\label` inside names the theorem: `\ref` its number, `\autoref` its head and number (`Exercise 2.1`), `\nameref` its note |
| `\begin{proof}[head]…\end{proof}` | italic run-in head (`\proofname`, "Proof", or the given one), upright body, the end-of-proof box at the end of its last line |
| `\qed` | the end-of-proof box, flush right; a proof that sets it itself gets no second one |
| `\setlength{theorempreskip}{…}` `\setlength{theorempostskip}{…}` | the space above / below every theorem and proof (each `3pt plus 1pt minus 1pt`) |
| `\thmenv` `\thmhead` `\thmnumber` `\thmnote` | the most recent theorem's environment, head word, formatted number (`8.2.3`) and note — set globally at each `\begin`, for packages that hang off a theorem |

## Chemistry *(`\use{chem}`)*

| Command | Effect |
|---------|--------|
| `\ce{CH4 + 2 O2 -> CO2 + 2 H2O}` | a reaction equation (mhchem-style) |
| `\dn{n}` `\up{n}` | formula subscript / superscript |
| `\atom{name}{x y}{label}` | place and label an atom |
| `\bond` `\dbond` `\tbond` | single / double / triple bond |

## Chess *(`\use{chess}`)*

The package keeps a position and plays algebraic notation into it, so a diagram is what the moves
before it reached. See the [chess guide](/guide/chess/).

| Command | Effect |
|---------|--------|
| `\newgame` | the initial array, White to move |
| `\fenboard{fen}` | set a position from a FEN string (placement field, and side to move if given) |
| `\mainline{moves}` | print a line of algebraic notation **and** play it |
| `\hidemoves{moves}` | play a line without printing it |
| `\showmoves{moves}` | print a line without playing it (a sideline) |
| `\showboard` | draw the current position as one picture box |
| `\fendiagram{fen}` | `\fenboard` and `\showboard` together |
| `\chessfen` | the current position written back as FEN |
| `\pieceat{sq}` | the piece letter on a square, FEN-cased, or `.` |

Configured with `\set` after `\use{chess}`: `chesssquare`, `chesscoords`, `chessflip`,
`chesshighlight`, `chesslight`, `chessdark`, `chessborder`, `chesshighlightink`, `chesspieceink`,
`chesspiecescale`, `chessfigurines`, `chessmovesize`.

## Music *(`\use{music}`)*

Staff notation in a SMuFL music font over the `\picture` layer. A score too long for the line breaks
at its barlines into justified systems stacked down the page. See the [music guide](/guide/music/).

| Command | Effect |
|---------|--------|
| `\score{notes}` | draw a staff of notes: `+`/`-`/`n` accidental, pitch `a`–`g`, `'`/`,` octaves, duration `1 2 4 8 16 32`, `.` dot, articulations `> ! = * ;`, `-` tie; `r` rest, `\|` `\|\|` `\|.` `\|:` `:\|` barlines, `[ ]` beam, `( )` slur, `!p` `!mf` … dynamics, `<` `>` … `=` hairpins, `"G7"` a chord name over the next note |
| `\lyrics{syllables}` | words under the next `\score`, one syllable per note (rests take none); `--` hyphenates, `_` skips a note |

Configured with `\set` after `\use{music}`: `musicgap`, `musicnote`, `musicleft`, `musicpad`,
`musiccolor`, `musicfont`, `musicclef`, `musickey`, `musictimenum`, `musictimeden`,
`musiclyricfont`, `musiclyricsize`, `musiclyricgap`, `musiclyricdrop`, `musicchordfont`,
`musicchordsize`, `musicchordweight`, `musicchordgap`, `musicchordrise`, `musicchordsupscale`,
`musicchordsupraise`, `musicwidth`, `musicsystemgap`.

## Plotting *(`\use{plot}`)*

| Command | Effect |
|---------|--------|
| `\xrange{min}{max}` `\yrange{min}{max}` | the plot's data ranges |
| `\autorange{x y x y …}` | derive both ranges from the data |
| `\xcategories{A B C …}` | name the x ticks instead of numbering them |
| `\xlabel{…}` `\ylabel{…}` `\plottitle{…}` | axis labels and title |
| `\xstep{s}` `\ystep{s}` | force a tick step (default: a *nice* step) |
| `\xtickformat{pre}{suf}` `\ytickformat{pre}{suf}` | wrap numeric tick labels (e.g. `\$`, `\%`) |
| `\plot{ … }` | draw the axes, ticks, grid, and labels, then the body's series |
| `\lineplot[colour][label]{x y x y …}` | a polyline through the data points |
| `\scatter[colour][label]{x y x y …}` | a marker at each point (shape from `plotmarkshape`) |
| `\bars[colour][label]{x y x y …}` | a vertical bar to each point (`plotvalues` labels them) |
| `\areaplot[colour][label]{x y x y …}` | the band under the curve, filled to the baseline |
| `\stepplot[colour][label]{x y x y …}` | a staircase holding each value to the next x |
| `\fnplot[colour][label]{expr in x}` | a sampled curve of a function |
| `\bubble[colour][label]{x y size …}` | a translucent disc at each point, sized by a third value |
| `\errorbars[colour][label]{x y err …}` | a capped y ± err whisker at each point |
| `\trendline[colour][label]{x y x y …}` | the least-squares line of best fit |
| `\hline[colour]{y}` `\vline[colour]{x}` | a dashed reference line at a data value |
| `\legend[ne\|nw\|se\|sw]` | draw a key for the labelled series |

Both bracket arguments are optional: with no colour (or `[]`) a series takes the next
palette colour, and a label adds a legend entry.

## Timing diagrams *(`\use{timing}`)*

Digital timing diagrams over the `\picture` layer: signals stacked on one time axis in clock
periods, each waveform a string of letters. See the [timing guide](/guide/timing/).

| Command | Effect |
|---------|--------|
| `\timing{ … }` | draw a diagram: the body declares the signals top to bottom, and the guides, states and arrows |
| `\signal[key]{label}{wave}` | a signal; a label beginning `/` is active low (drawn barred, referred to without the `/`) |
| `\bus[key]{label}{wave}{values}` | a signal whose `=`/`2`–`9` letters hold the values in turn (`{…}` groups a value with spaces) |
| `\clock[key]{label}{cycles}` | a clock of whole periods, rising first, whatever the step |
| `\guides{t t …}` | dashed vertical lines at those times (in periods), under the waveforms |
| `\states[start][width]{S0 S1 …}` | names along the top, one per `width` periods from `start` |
| `\timearrow[row][shift]{KEY t}{KEY t}{label}` | a double-headed arrow between edges on two signals, in the gap below the lower one (or below `row`), raised `shift` points |
| `\timingparam{name}{value}` | define a timing parameter once |
| `\tname{name}` `\tval{name}` `\tparam{name}` | its symbol *t*<sub>name</sub>, its value with `timingunit`, or both |

Wave letters, one per step of `timingstep` periods: `h`/`1` high, `l`/`0` low, `p`/`n` a clock
cycle rising/falling first, `z` high impedance, `x` don't care, `=` a bus value, `2`–`9` a tinted
bus value, `.` continue, `|` continue with a break mark; spaces are ignored and any other letter is
an error. Configured with `\set` after `\use{timing}`: `timingperiod`, `timingstep`, `timingrowh`,
`timingrowgap`, `timingslope`, `timinglabelw`, `timingpad`, `timingstateh`, `timinglinewidth`,
`timingcolor`, `timingguidecolor`, `timingarrowcolor`, `timingbusfill`, `timingxstyle`,
`timinghatchcolor`, `timinghatchgap`, `timingshade`, `timinglabelsize`, `timingvaluesize`,
`timingarrowsize`, `timingstatesize`, `timingunit`; the faces are the redefinable declarations
`timinglabelfont`, `timingvaluefont`, `timingarrowfont`, `timingstatefont`.

## Geographic maps *(`\use{map}`)*

Draws maps over the `\picture` layer in the Web Mercator projection the OpenStreetMap
tile ecosystem uses. You declare the geographic window in longitude/latitude with
`\mapbounds`, then draw inside `\map{…}`, writing real coordinates everywhere —
`\place{35.23}{31.78}{Jerusalem}` lands at the true point. Because Mercator is separable,
the projection is two one-argument macros (`\mapx`, `\mapy`), parallel to `plot`'s `\px`/`\py`.
Base coastlines/rivers/land are far too dense to project a point at a time, so they are
projected *offline* into a `\basemap` macro of pre-projected paths and `\include`d beside the
document; overlays and furniture are projected at run time and register exactly. While the
package is loaded its `\map{…}` shadows the keyed-map `\map`.

| Command | Effect |
|---------|--------|
| `\mapbounds{lon0}{lat0}{lon1}{lat1}` | declare the window (south-west then north-east corner) and derive the projection |
| `\map{ … }` | draw the map: the body holds the base linework, overlay, and furniture |
| `\mapx{lon}` `\mapy{lat}` | project one coordinate to a page point (a number or a variable) |
| `\place[anchor:auto]{lon}{lat}{name}` | a dot with a label at a coordinate |
| `\marker[color:…]{lon}{lat}` `\label[anchor:center]{lon}{lat}{text}` | the dot or the label on its own |
| `\route[color:…]{lon lat lon lat …}` | a polyline through a list of coordinates |
| `\region[color:…]{lon lat lon lat …}` | a filled polygon through a list of coordinates |
| `\graticule[step:1]` | a latitude/longitude grid every `step` degrees |
| `\scalebar[km:50]{x}{y}` `\northarrow{x}{y}` | a scale bar / north arrow at a page position |
| `\neatline` | a border framing the map |

The base file sets the size configuration and calls `\mapbounds` itself, so the offline
linework and the run-time overlay cannot drift out of register.

## Macros and programming

| Command | Effect |
|---------|--------|
| `\def name args {body}` | define a macro (`[name:default]` optional args, `<name>` a verbatim argument — read as written in the source, also inside another command's argument, but never built by a macro: `\railroad{\g}` in a body is refused). At the call site an optional arg is given by name — `\f name:value`, `\f name:{two words}`, any order, where the first optional parameter falls — or positionally as `[…]` |
| `\newenvironment name {begin}{end}` | define a `\begin`/`\end` environment; `\end` breaks the body's last paragraph, then runs the end-code |
| `\newenvironment name endinpar:1 {begin}{end}` | the end-code runs while the body's last paragraph is still open (to set something on its last line), and the paragraph is broken after it |
| `\newrawenvironment name {code}` | define an environment whose body is not processed: `\begin{name}` reads the source literally to `\end{name}`, puts it in `rawbody` as text and the directory of the file it was written in in `rawdir`, and runs `code` in a group — to keep a body for later (as `solution` does) |
| `\scantokens dir:D {text}` | read a text as fresh input, here — the counterpart of `\newrawenvironment` and `\detokenize`; raw readers in it (`\code`, `\verb`, `\begin{code}`) read as from the file. With the optional `dir:`, the text is read as if from a file in directory `D` (what `rawdir` held), so `\codefile` and `\verbatimfile` in it resolve relative paths as they would have where it was written; without it, against the file reading it now. `\include`, `\use` and images resolve against the document either way |
| `\let` `\global` `\gdef` | aliasing and global definitions |
| `\if` `\else` `\fi` | conditionals; `\if`, `\while` and `\filter` all test one rule — `0`, `false`, an empty string or sequence and an unset name are false. In a value position an `\if` is worth the branch it chose |
| `\ifx \a \b` | whether two names *mean* the same thing — alike macros, a `\let` copy and its original, two names that mean nothing at all |
| `\calc{…}` `\+ \- \* \/` | arithmetic |
| `\round{value}{places}` | round a number to a fixed number of decimals |
| `\= \!= \< \> \<= \>=` | comparisons (each yields a capturable boolean); `\=` compares sequences and maps by contents, and counts an unset name and an empty value as alike |
| `\for … \done` | iteration over a known sequence; in a value position it is worth the text it wrote |
| `\while {condition} {body}` | iteration until a condition goes false, re-read each time |
| `\the\name` | output a variable's value (`\the\pageno`, `\the\hsize`, …), or a box's size (`\the\wd box`, `\the\ht box`, `\the\dp box`); any other name is an error. Dimensions print as TeX prints them: up to five decimals of `pt`, trailing zeros dropped (`22.5pt`) |
| `\seq{…}` `\words{s}` `\head` `\tail` `\last` `\size` `\cat` `\range{a}{b}` | sequences; `\words` splits on whitespace, `\range` counts `a`–`b`, `\last` is the final element |
| `\detokenize{…}` | the argument's source text, unexpanded — commands as their names, braces as braces — so markup can be carried as a string and set later |
| `\upcase{…}` `\downcase{…}` `\trim{…}` | uppercase / lowercase / strip surrounding whitespace; a symbol command in the argument (`\textendash`, `\S`, `\&`, …) counts as its character, so `\upcase{a\textendash b}` is `A– B`: the value is the text typesetting would set, and a command does not swallow the space after it (write `\textendash{}` for none) |
| `\map{…}` `\mapset` `\mapget` `\maphas` `\mapdel` | keyed maps |
| `\keys{map}` `\values{map}` | a map's keys or values as a sequence |
| `\codesyntax` | in a package, after its header: every whitespace in the package's later macro bodies only separates and never sets text |
| `\space` | one ordinary interword space — how a `\codesyntax` package sets a space it means |
| `\message{…}` | write expanded text to standard error (a diagnostic; no page output) |
| `\warning{…}` | report the expanded text as a warning naming the document line being set ("… at line 42 of ch2.texish"), held and reported once in a multi-pass run like the engine's own warnings |
| `\error{…}` | stop with the expanded text as a document error at this position — how a package rejects input in its own words |
| `\oklch{L}{C}{h}` `\oklchof{color}` | build / read a colour in the Oklch space (lightness, chroma, hue) — derive shades by varying L |
| `\newcounter` `\setcounter` `\addtocounter` `\stepcounter` `\value` `\counterwithin` | named counters; `\counterwithin` resets a child when its parent steps |
| `\arabic`/`\roman`/`\Roman`/`\alph`/`\Alph`/`\fnsymbol` | format a number as digits / roman / letters / footnote symbols |
| `\use{name}` `\include{path}` | load a format / include raw input |
| `\usfm{path}` | typeset a Scripture file in USFM format through the `\usfm…` macros *(`\use{usfm}`)* |

**A package's layout is not text.** In a macro or environment body defined inside a package, a line
break — with the trailing spaces before it and the indentation after it — only separates (two
coordinates of a point, two `\seq` items) and sets no space, so package code can be laid out over as
many indented lines as reads well. A blank line is still a paragraph break, and a space typed within a
line is still set. `\codesyntax` extends this to every space, for a package that is pure code.

### Working with sequences and strings

**A string is the sequence of its characters**, so these take either and give back the kind they were
given. Characters means code points, so an emoji or a math alphanumeric is one item. **A number
counts as the characters it displays as**, since a run of digits becomes a number as soon as it is
stored — `\size{12345}` is 5 whether it is written out or read from a variable. **Positions count
from 1**, and `\indexof` answers `0` for "not found" — which is falsy, so one call both tests and
locates. **`\seq{\x}` where `\x` holds text** — a `\set` variable or a `\def` macro alike — splits that
text into items exactly as the words written out would be, so `\set w {one two three}` (or
`\def w {one two three}`) then `\seq{\w}` has three items.

| Command | Effect |
|---------|--------|
| `\nth{items}{n}` | the nth item or character (Undefined past either end) |
| `\slice{items}{from}{count}` | `count` items from position `from`, clamped at both ends |
| `\reverse{items}` | the items in the opposite order |
| `\append{seq}{item}` `\prepend{seq}{item}` | the sequence with one more item on either end |
| `\put{items}{n}{value}` | the nth item replaced — the counterpart of `\nth`, and the only way to write at a position (out of range is an error, not a no-op) |
| `\concat{a}{b}` | one sequence followed by another (`\cat` joins two values as *text*) |
| `\join{seq}{sep}` `\split{text}{sep}` | sequence ↔ string, on a **literal** separator (empty splits into characters) |
| `\chunk{seq}{n}` | the items grouped into sub-sequences of `n` — a flat `x y x y` list becomes pairs |
| `\contains{items}{item}` | membership, or substring for a string |
| `\indexof{items}{item}` | where it first occurs, counting from 1; `0` if absent |
| `\total{seq}` `\minimum{seq}` `\maximum{seq}` | sum, least and greatest (`\total`, not `\sum` — that is the math operator) |
| `\sort{seq}` | in order: numeric where the items are numbers, alphabetical where they are words |
| `\replace{text}{from}{to}` | every occurrence, matched literally |
| `\repeat{text}{n}` | the text `n` times over |
| `\startswith{text}{s}` `\endswith{text}{s}` | test either end |
| `\fixed{number}{places}` | exactly that many decimals, zeros kept (`\round` drops them) |
| `\ord{char}` `\chr{n}` | a character's Unicode code point and its inverse — the door between text and arithmetic |

Three take a body evaluated once per item, binding a variable of your choosing exactly as `\for`
does — the difference being that they collect the body's **value** rather than typesetting its
output, which is what lets a loop compute a result instead of accumulating through a `\global`
variable:

| Command | Effect |
|---------|--------|
| `\filter \v {seq} {condition}` | the items for which the condition holds |
| `\transform \v {seq} {expression}` | each item replaced by what the expression computes |
| `\sortby \v {seq} {key}` | ordered by a key computed from each item (stable) |

```texish
\set squares {\transform\n{\range{1}{4}}{\calc{\n * \n}}}      % 1, 4, 9, 16
\set big     {\filter\n{\squares}{\> {\n} {5}}}                  % 9, 16
\set byname  {\sortby\w{\words{Zebra apple Fig}}{\downcase{\w}}} % apple, Fig, Zebra
```

The body may be several statements, in which case its value is the last one that produced a value.
That matters because **`\calc` reads its argument as an expression *string***: a variable works
there (`\calc{\n * 2}`), but a primitive call does not — `\calc{\nth{\p}{1} * 2}` reads
`\nth{\p}{1}` as an identifier. Bind what you need first:

```texish
\set sxy {\total{\transform\p{\chunk{\data}{2}}%
  {\set x {\nth{\p}{1}}\set y {\nth{\p}{2}}\calc{x * y}}}}
```

## Scripture *(`\use{usfm}`)*

`\usfm{path}` reads a book in USFM (the Unified Standard Format Markers that Bible translations
are exchanged in) and typesets it, resolving the path beside the document as `\include` does. Every
visible decision is a redefinable macro, so a document sets the appearance with ordinary commands
*before* the call — `\def usfmwj t {\t}` to drop the red-letter words of Jesus, `\set usfmqbase {24}`
for a deeper poetry indent, and so on. The defaults give a print-Bible page: a large chapter figure,
superscript verse numbers, bold section headings with italic reference lines, justified prose and
ragged poetry, real footnotes, and the words of Jesus in red.

The reader handles the full USFM marker set — including USFM 3.0 word attributes and plus-nested
character markers — and a book's front-matter **introduction** (its own titles, outline, prose and
poetry, set a size quieter than the Scripture). Suppress the introduction with `\set usfmintro {0}`
before the call — a pocket portion that wants only the text needs no change to the USFM file.

| Macro | Styles |
|-------|--------|
| `\usfmmt{n}{…}` `\usfms{n}{…}` `\usfmr{n}{…}` `\usfmd{n}{…}` | book title / section heading / reference line / psalm superscription |
| `\usfmc{N}` `\usfmv{N}` | the chapter figure and the verse number |
| `\usfmp{n}` `\usfmm{n}` `\usfmq{n}` `\usfmli{n}` `\usfmb` | indented / flush paragraph, poetry line by level, list item, stanza break |
| `\usfmimt{n}{…}` `\usfmis{n}{…}` `\usfmiot{n}{…}` `\usfmio{n}{…}` `\usfmip{n}` `\usfmiq{n}` | introduction: title / heading / outline heading and entry / prose / poetry |
| `\usfmwj{…}` `\usfmref{disp}{target}` `\usfmnd{…}` | words of Jesus, a cross-reference link, the name of God |
| `\usfmfootnote{…}` with `\usfmfr` `\usfmft` `\usfmfqa` `\usfmfv` | a footnote and its reference / text / alternative / verse-number parts |

## Railroad diagrams *(`\use{railroad}`)*

| Command | Effect |
|---------|--------|
| `\railroad{ <grammar> }` | draw a railroad (syntax) diagram per rule from W3C-style EBNF |

The grammar is read verbatim. Rules are `name ::= expression`; an expression supports `\|`
(alternation), juxtaposition (concatenation), `?`/`*`/`+` (optional / zero-or-more /
one-or-more), `(…)` grouping, `"…"`/`'…'` terminals (rounded boxes), `[…]` character classes
(pointed hexagons), and bare names as nonterminals (square boxes). Labels are set in JetBrains
Mono with terminals in bold. Common shapes are drawn idiomatically: a separated list
`A (sep A)*` becomes `A` with `sep` on a return loop, and an optional choice `(A|B|C)?` folds
the skip into the choice. See the [guide](/guide/railroad/) for customising colours and sizes.

## Node-and-edge diagrams *(`\use{diagram}`)*

Declared inside a `\picture`. A node is a named, measured box of a shape; an edge is an arrow
between two named nodes that meets each node's true boundary.

| Command | Effect |
|---------|--------|
| `\node [shape] {name} {placement} {label}` | a node; shape ∈ box, round, stadium, diamond, parallelogram, ellipse, circle, hexagon, subroutine (default box) |
| `\edge [label] {from} {to}` | a straight arrow between two nodes |
| `\link [label] {from} {to}` | a straight undirected line (no arrowhead) |
| `\edgehv` / `\edgevh [label] {from} {to}` | an orthogonal arrow (across-then-down / down-then-across) |
| `\cedge [bend] {from} {to} {label}` | a curved arrow, bowed by `bend` points |
| `\loop {name} {label}` | a self-loop above a node |
| `\dgentry {name} {dir} {len}` | a short entry stub pointing into a node |

A placement is `at X Y`, `at (X,Y)`, or `below`/`above`/`left`/`right REF [gap]` (relative to
another node). The look is set with `\set` on the `dg…` variables (`dgfill`, `dglinecolor`,
`dgfont`, `dggap`, `dgarrow`, …).

The `flowchart` package (`\use{flowchart}`) adds role names — `\start` `\stop` (terminal),
`\process` (box), `\decision` (diamond), `\io` (parallelogram), `\subroutine` — and flow
edges `\flow` / `\branch` / `\rejoin`. The `automaton` package (`\use{automaton}`) adds
`\state` (circle), `\accepting` (double circle), `\initial`, `\trans`, `\arc` and
`\loopabove`. The `er` package (`\use{er}`) draws Chen-notation entity-relationship diagrams
— `\entity`, `\weakentity`, `\relationship`, `\weakrelationship`, `\attribute`,
`\keyattribute`, `\multivalued`, `\derived`, and `\connect` / `\connecttotal` with
cardinalities. All three are thin layers over `diagram`; see the [guide](/guide/diagrams/).

## Circuit schematics *(`\use{circuit}`, `\use{logic}`)*

Declared inside a `\picture`. A two-terminal part is drawn between two points, its symbol
centred and its leads stretched to the points; current flows through it from the first point to
the second, which fixes a diode's, a polarised capacitor's and a source's polarity. The
optional `[side]` — `above`, `below`, `left`, `right` — moves the label from its default (above
a horizontal part, right of a vertical one).

| Command | Effect |
|---------|--------|
| `\resistor` `\varresistor` `\capacitor` `\ecapacitor` `\inductor` `\fuse` `\lamp` `\switch` `[side] {a} {b} {label}` | passive parts |
| `\potentiometer [side] {a} {b} {w} {label}` | a resistor with a wiper arrow from `w` |
| `\battery` `\vsource` `\isource` `\acsource` `\ammeter` `\voltmeter` `\ohmmeter` `[side] {a} {b} {label}` | sources and meters |
| `\diode` `\zener` `\led` `\photodiode` `[side] {a} {b} {label}` | diodes, anode first |
| `\wire {a} {b}`, `\wires {p q …}`, `\wirehv` / `\wirevh {a} {b}` | wires: straight, through points, orthogonal |
| `\junction {p}`, `\terminal [side] {p} {label}`, `\ground {p}`, `\supply {p} {label}` | connection marks |
| `\npn` `\pnp` `\nmos` `\pmos` `[mirror] {name} {p} {label}` | transistors; pins `(name.B/C/E)` or `(name.G/D/S)` |
| `\opamp [plus] {name} {p} {label}` | an op-amp; pins `(name.minus)`, `(name.plus)`, `(name.out)`, `(name.up)`, `(name.down)` |
| `\ic {name} {p} {label} {left pins} {right pins}` | an IC box; a pin `(name.PIN)` per name listed |

`\set ckstyle {iec}` switches from the ANSI/IEEE symbols to IEC 60617. The look is set with
`\set` on the `ck…` variables (`ckcolor`, `cklinewidth`, `ckfont`, `ckresistor`, …).

The `logic` package (`\use{logic}`, which loads `circuit`) adds `\andgate`, `\nandgate`,
`\orgate`, `\norgate`, `\xorgate`, `\xnorgate` `[inputs] {name} {p}` and `\notgate`,
`\buffergate {name} {p}`, with pins `(name.in1)`, `(name.in2)`, … and `(name.out)`. See the
[guide](/guide/circuits/).

## Units

`pt` (the base unit, 1/72 in), `in`, `cm`, `mm`, `em`, `ex`.
