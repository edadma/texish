---
title: "Parameters and Variables"
weight: 3
---

Every engine parameter is an ordinary variable. Read one with `\the\name` (or bare `\name`),
set one with `\set name {value}`, and use it in arithmetic with `\calc{…}`. Assignments are
local to the current group unless made `\global`; `\setlength` / `\addtolength` are the
LaTeX-named forms for the dimension-valued ones.

Dimensions accept any [unit](#units) (`pt`, `in`, `cm`, `mm`, `em`, `ex`); a bare number is
points. Glue is a natural size with optional `plus`/`minus` stretch and shrink
(`\set parskip {0pt plus 1pt}`). The defaults below are the values a fresh document starts with.

## Page and text area

| Variable | Default | Meaning |
|----------|---------|---------|
| `hsize` | `6.5in` | width of the text block (the line width) |
| `vsize` | `9in` | height of the text block (the page body) |
| `paperwidth` | `8.5in` | physical sheet width (LaTeX/pdfTeX; classic TeX has none) |
| `paperheight` | `11in` | physical sheet height |
| `hoffset` | `1in` | left margin — the text block's x offset from the sheet corner |
| `voffset` | `1in` | top margin — the text block's y offset from the sheet corner |
| `pageno` | `1` | the current page number (folio), advanced as pages ship |
| `twoside` | `0` | nonzero: printed both sides, so the text block is mirrored on verso (even-folio) pages |
| `topskip` | `10pt` | glue from the page top to the first baseline; given stretch (`\topskip 10pt plus 60pt`, as plain TeX's `\raggedbottom` sets it) it stretches with the page and counts in the page builder's badness, so a page may end a few lines short at little cost when a penalty nearby prefers it — see `codeblankpenalty` |
| `raggedbottom` | `0` | nonzero: pad short page bottoms with fil instead of stretching their glue |

The far margins are whatever is left over: `paperwidth − hoffset − hsize` and likewise vertically.
The `\geometry` primitive sets these as a group from margin/size options.

## Running heads and feet

| Variable | Default | Meaning |
|----------|---------|---------|
| `headsep` | `0.25in` | gap from the bottom of the running header to the top of the body |
| `footskip` | `0.25in` | gap from the bottom of the body to the top of the running footer |
| `topmark` | `""` | the last `\mark` of the previous page |
| `firstmark` | `""` | the first `\mark` on the page being shipped |
| `botmark` | `""` | the last `\mark` on the page being shipped |
| `headmark` | `""` | the `\mark` in force at the page's top: the first one before the page's first legal break (a heading the page opens with), else `topmark` |
| `topsubmark` | `""` | the last `\submark` of the previous page |
| `firstsubmark` | `""` | the first `\submark` on the page being shipped |
| `botsubmark` | `""` | the last `\submark` on the page being shipped |
| `headsubmark` | `""` | the same as `headmark`, for `\submark` |

A document supplies the header/footer content by defining `headline` / `footline` macros; `\the\pageno`
inside them is always the shipping page's number. The mark variables drive running heads that track
the section a page covers.

There are two independent mark streams. `\mark` writes the first and `\submark` the second, and a
two-sided head reads one on each side of an opening — the chapter on the verso, the section on the
recto, which is what LaTeX's `\leftmark` and `\rightmark` are for.

## Paragraph shape

| Variable | Default | Meaning |
|----------|---------|---------|
| `parindent` | `20pt` | first-line indent of a paragraph — not of the first paragraph after a heading or `\noindent`, nor of text that carries straight on after a list or listing (`\endparenv`), which a blank line there makes a new, indented paragraph, as in LaTeX |
| `parskip` | `0pt plus 1pt` | vertical glue between paragraphs |
| `leftskip` | `0pt` | glue added at the left of every line |
| `rightskip` | `0pt` | glue added at the right of every line |
| `parfillskip` | `0pt plus 1fil` | glue that fills out a paragraph's last line |
| `hangindent` | `0pt` | hanging-indent width (negative indents the right) |
| `hangafter` | `1` | apply the hanging indent after this many lines |
| `pardir` | `0` | paragraph base writing direction: `0` left-to-right, `1` right-to-left (set by `\ltr`/`\rtl`) |

`\hangindent` and `\hangafter` are also assignment primitives, written as in TeX: `\hangindent 30pt
\hangafter 1`, with an optional `=` (`\hangindent=30pt`). `\hangindent` takes any dimension
(`0.5in`, `2em`, negative to hang on the right) and `\hangafter` an integer (negative hangs the
*first* lines instead). They assign the variables above, so `\set hangindent {30}` and
`\the\hangindent` work too. The values in force when the paragraph ends shape it, and both revert
to `0pt` / `1` afterwards, as in TeX.

**TeX assignment syntax.** The TeX parameters in these tables are assignment primitives too, with an
optional `=` and a `\global` prefix: `\leftskip 0pt plus 1fil`, `\parindent=0pt`, `\tolerance 10000`.
The glue parameters (`leftskip`, `rightskip`, `parfillskip`, `parskip`, `baselineskip`, `lineskip`,
`spaceskip`, `xspaceskip`, `topskip`, `abovedisplayskip`, `belowdisplayskip`) take the full glue
syntax of `\vskip` (`plus`/`minus`, `fil`, `fill`); `\leftskip 0pt plus 1fil \rightskip 0pt plus 1fil
\parfillskip 0pt` centres a short line. The dimension parameters (`parindent`, `hsize`, `vsize`,
`lineskiplimit`, `emergencystretch`, `hoffset`, `voffset`) take one dimension, and the integer ones
(`tolerance`, `pretolerance`, `hyphenpenalty`, `exhyphenpenalty`, `linepenalty`, `adjdemerits`,
`clubpenalty`, `widowpenalty`, `interlinepenalty`) a number. Each assigns the variable of the same name,
so `\set`, `\the\name` and a bare `\name` inside an expression (`\hbox to:\hsize`) still work. Unlike
`\hangindent`, `\leftskip`, `\rightskip` and `\parfillskip` are not reset at a paragraph's end: they
last until the enclosing group closes, and are read when the paragraph breaks, so end the paragraph
inside the group.

### A factor times a length

Wherever a dimension is read (`\hsize`, `\kern`, `\hskip`, `\hbox to:`, `\hrule width:`, `\raise`,
`\setlength`, ...) a number written directly before a length is that multiple of it, as in TeX:

```texish
\hsize 0.48\hsize
\hbox to:0.5\hsize{left\hfil}
\kern 2\parindent
\parindent -1.5\baselineskip
\setlength gap {.25\wd title}
```

The length may be a length parameter, a user length, a glue parameter (its natural width) or a box
dimension (`\wd`, `\ht`, `\dp`); it is read at the moment of use. The factor is a signed integer or
decimal (`.5`, `0.48`, `2`). A number before something that is not a length is an error: `0.5\nosuch` and
`0.5\pageno` (an integer, not a length) both report that a factor needs a length. A number before a
unit (`0.5in`) is unchanged.

## Inter-line and inter-word spacing

| Variable | Default | Meaning |
|----------|---------|---------|
| `baselineskip` | `1.2 ×` font size | target distance between consecutive baselines |
| `lineskip` | `1pt` | baseline glue used when lines would otherwise be closer than `lineskiplimit` |
| `lineskiplimit` | `0pt` | the closeness threshold below which `lineskip` replaces `baselineskip` |
| `spaceskip` | font space | interword glue (reset when the font changes) |
| `xspaceskip` | `1.5 ×` font space | interword glue at a wider (sentence) space |
| `frenchspacing` | `0` | nonzero: no sentence spaces — every typed space is `spaceskip` (`\frenchspacing` sets it, `\nonfrenchspacing` clears it) |
| `emdashtie` | `1` | nonzero: the typed space before a spaced em dash (`word --- word`, or U+2014) is unbreakable, so no line begins with the dash; the space after it still breaks |

**Sentence spacing follows TeX's space factor.** A typed space is `xspaceskip` after `.`, `?`, `!`,
`:` or `;` — but not after a period that follows a capital letter (`Edward A. Maxedon`, `J. R. R.
Tolkien`, `U.S.A. is`), which TeX takes for an initial (an uppercase letter's space factor is 999),
nor after a known abbreviation (`Mr.`, `Dr.`, `e.g.`). Closing parentheses, brackets and quotes are
transparent: `end.)` and `end.''` still end a sentence. Where a capital really does end a sentence,
write `\@` before the period — `written in C\@. Then` — and where a lowercase period does not, write
`\ ` after it (`et al.\ say`).

## Line breaking (Knuth–Plass)

| Variable | Default | Meaning |
|----------|---------|---------|
| `tolerance` | `200` | maximum acceptable line badness |
| `pretolerance` | `100` | first-pass tolerance, before hyphenation is tried |
| `hyphenpenalty` | `50` | penalty for breaking at a discretionary hyphen |
| `exhyphenpenalty` | `50` | penalty for breaking at an explicit hyphen |
| `linepenalty` | `10` | penalty charged per line, to prefer fewer lines |
| `adjdemerits` | `10000` | demerits for visually adjacent tight and loose lines |
| `emergencystretch` | `0pt` | extra per-line stretch in a final pass for paragraphs that will not justify |
| `uchyph` | unset (`1`) | as TeX's `\uchyph`: `0` never hyphenates a word that begins with a capital (names, "Chapter"); lower-case words still hyphenate. A hyphen is only ever offered between two letters |
| `pagename` | unset (`page`) | the word `\autopageref` ties to a folio |
| `monofont` | unset | the family `\mono` and `\ttfamily` are set in whatever the text family (`jetbrains` to match the listings) |
| `monoscale` | unset (`1`) | the size of `\mono` / `\ttfamily` against the text: a factor (`0.85`) or `matchlowercase` (equal x-heights); listings are not scaled |

## Page breaking

The page builder breaks by cost (badness + penalty); 0–9999 biases against a break here, `10000`
forbids one, `-10000` forces one.

| Variable | Default | Meaning |
|----------|---------|---------|
| `clubpenalty` | `10000` | against breaking after a paragraph's first line (orphans) |
| `widowpenalty` | `10000` | against breaking before a paragraph's last line (widows) |
| `interlinepenalty` | `0` | against breaking between any other two lines |
| `codelinepenalty`, `codeblankpenalty` | unset (`0`) | against a break between two lines of a `\code` listing, and after a blank line in one; `verbatimlinepenalty`, `verbatimblankpenalty` for `verbatim` — see "Listing style" in the commands reference |
| `codeminlines` | unset (`1`) | the fewest **non-blank** lines a page break may leave of a listing at either end; `verbatimminlines` for `verbatim` and `\verbatimfile` |
| `codekeeplines` | unset (`0`: off) | a listing of at most this many lines is never broken — on the page or inside a box that breaks — and moves whole to the next page instead, as LaTeX's listings keep a short listing; `verbatimkeeplines` for `verbatim` and `\verbatimfile` |
| `wrappenalty` | `10000` | against a break inside a wrapped figure's band |

## Display math

| Variable | Default | Meaning |
|----------|---------|---------|
| `abovedisplayskip` | `0.83em plus/minus 0.17em` | glue set above a displayed formula |
| `belowdisplayskip` | `0.83em plus/minus 0.17em` | glue set below a displayed formula |

## Footnotes

| Variable | Default | Meaning |
|----------|---------|---------|
| `footnotesep` | `1em` | space above the footnote separator rule |
| `footnotescale` | `0.8` | footnote text size, as a fraction of the surrounding font |
| `footnoteno` | `0` | the footnote counter, advanced by each `\footnote` |

## Run-in headings (document package)

Set by `\use{document}` (and so by `book`), not by the engine. Each is glue, as `\vskip` takes it.

| Variable | Default | Meaning |
|----------|---------|---------|
| `paragraphskip` | `6pt plus 2pt minus 2pt` | space above a `\paragraph` heading (a `\medskip`); `0` sets it one baseline below the line above, as the next line of the text |
| `subparagraphskip` | `3pt plus 1pt minus 1pt` | space above a `\subparagraph` heading (a `\smallskip`) |

## Floats

| Variable | Default | Meaning |
|----------|---------|---------|
| `floatsep` | `0.85em` | space between two floats stacked in a page's float area |
| `textfloatsep` | `1.4em` | space between the float area and the body text |
| `wrapsep` | `12pt` | gutter between a wrapped figure and the text flowing around it |

## Images

| Variable | Default | Meaning |
|----------|---------|---------|
| `imageScaling` | `1.0` | a global multiplier applied to placed image sizes |
| `imagessupported` | backend | read-only `1`/`0` flag: can this backend rasterize images? |

A document can branch on `imagessupported` to choose an inline bitmap where it is available and a
drawn fallback where it is not.

## Frame and rule lengths

These have no engine default; the document package and the framing primitives read them when set,
falling back to the LaTeX values shown.

| Variable | Fallback | Meaning |
|----------|----------|---------|
| `fboxsep` | `3pt` | padding between content and rule in `\fbox` / `\colorbox` |
| `fboxrule` | `0.4pt` | rule thickness for `\fbox` / `\fcolorbox` |

## Units

`pt` (the base unit, 1/72 in), `in`, `cm`, `mm`, `em` (the current font size), `ex` (its x-height).
