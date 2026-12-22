---
title: "Text and Markup"
weight: 2
---

## Input conventions

texish turns ASCII source into proper typography, as TeX does — the body font enables these
so they fire in ordinary running text:

| You type | You get |
|----------|---------|
| ``` ``…'' ``` | "curly double quotes" |
| `` `…' `` | 'curly single quotes' |
| `--` | en&#8211;dash |
| `---` | em&#8212;dash |
| `...` | an ellipsis (`\dots` also works) |
| `~` | a tie: an ordinary word space where the line may not break, as in `Figure~1` |

A tie is the current font's interword space, so on a justified line it stretches and shrinks
with every other space; it is never widened to a sentence space, so `Dr.~Smith` sets a plain
space after the full stop. Where the only way to fit a line would be to break at a tie, the
line breaks elsewhere or runs long — even when the word before the tie is itself wider than the
measure: the line runs on to the next ordinary space and is reported as overfull, as in TeX, rather
than breaking at the tie. A no-break space character (U+00A0) typed in the source is read as a tie
too, and so is a `~` in a `.bib` field, wherever the bibliography sets it.

### Sentence spaces and dashes

A space after a full stop, question mark, exclamation mark, colon or semicolon is set a little wider
than a word space, as TeX sets it. A full stop after a capital letter is taken for an initial and
keeps an ordinary space — `Edward A. Maxedon`, `J. R. R. Tolkien`, `the U.S.A. is` — and so is one
after a known abbreviation (`Mr.`, `e.g.`). A closing bracket or quote after the stop does not change
that: `(as it ended.) Then` still ends a sentence. The two exceptions are written by hand:

```texish
It is written in C\@. Then it runs.   // \@: a capital that does end the sentence
the work of Knuth et al.\ shows        // \ : a full stop that does not
```

`\frenchspacing` turns sentence spaces off — every space the ordinary one — for the rest of the
group, and `\nonfrenchspacing` turns them back on.

A spaced em dash stays with the word before it, as the *Chicago Manual of Style* asks: in
`a word --- and then`, the line may break after the dash but never before it, so no line begins
with a dash. `\set emdashtie 0` turns that off.

## Commands and whitespace

Unlike TeX, a texish command does **not** swallow the whitespace that follows it. A space
after a command name stays in the text, so you write commands inline and the spacing comes
out as typed:

```texish
lines the way \TeX does, then \dots and on.
```

Because of this there is no control-space (TeX's `\ `): you never need `\TeX{}` or a trailing
backslash just to keep a following space — `\TeX does` already renders as "TeX does". Writing
`\TeX\ ` is in fact an error, since `\ ` is read as a command named space, which does not
exist. Use the empty group `{}` only when you genuinely need to *stop* a command's argument
or name early — e.g. to butt text directly against a command with no space, as in
`\TeX{}nically`.

A command that sets nothing — a declaration such as `\itshape`, `\bfseries` or `\small`, an
assignment such as `\set` or `\stepcounter`, a `\def` — never doubles a space, though. A typed
space is not set when the last thing set is already a space, so these all space exactly like
`aa bb` and `aa bb cc`:

```texish
aa {\itshape bb}
aa \bfseries bb
aa {\small bb} cc
aa \set n {3} bb
```

A command that sets text keeps the spaces on both sides as usual (`\TeX does`). A deliberate
extra space is `\space`, which is always set: `aa\space\space bb` is a double gap.

### Line breaks and paragraphs

A single line break is a space; a **blank** line — nothing on it but spaces — ends the
paragraph, as does `\par`. A line holding only a command that sets nothing is not blank, so
this is one paragraph, "aa bb":

```texish
aa
\set foo {3}
bb
```

A comment line (`// …`) swallows its own line break, so it neither ends a paragraph nor adds a
space. One exception keeps the usual way of closing a font or direction group working: a line
holding **only** a closing brace ends the paragraph, as a blank line would, so in

```texish
\rtl
{\font amiri 16 regular
…text…
}
\ltr
```

the text is broken right-to-left before `\ltr` switches back.

A comment runs from `//` to the end of the line, with one exception: a `//` inside a brace group
that opens and closes on the same line is text. So `\mono{a // b}` and `\mono{//}` set their slashes,
where a comment would have swallowed the closing brace and run the argument on into the rest of
the document. A `//` in a group still open at the end of the line — `\centerline{//`, a remark after
an opening brace — is a comment as usual. A single `/` is always text, and `%` is an ordinary
character.

## Emphasis and weight

The shape-wrapping commands each set their argument in one shape and revert at the closing
brace:

```texish
\italic{emphasis}         italic
\bold{strong}             bold
\slanted{oblique}         slanted (the oblique cut, distinct from italic)
\smallcaps{Small Caps}    small capitals (lowercase only; the S and C stay full size)
\allsmallcaps{TLB asid}   small capitals for capitals too, as for an acronym
```

Without braces, each of these takes **one word**, and the space after it stays in the text:
`\bold triangles, then` sets "triangles" bold and the comma, the space and "then" as they were.
The word runs to the next space or brace, less any trailing `,` `.` `;` `:` `!` `?` and any closing
`)` or `]` the word did not open, so `\mono x.y` sets all of `x.y` and `\mono f(x),` keeps its
own parenthesis. Brace anything longer than a word, or a word whose last character must be inside:
`\mono{e.g.}`. The same rule holds for `\mono`, `\sans`, `\serif`, `\textsup`, `\textsub`,
`\underline` and every macro parameter.

A face that has no small capitals (Noto Serif) sets ordinary lowercase and warns once. The command reference (Fonts and font shape) says how each kind of
face is handled.

## Monospaced text

`\mono` sets its argument in Latin Modern Mono at the surrounding size — for file names,
inline code, and the like:

```texish
The file \mono{document.texish} defines \mono{\\maketitle}.
```

Because the mono face is cut to sit with the roman body, the code matches the text around
it rather than looming over it.

`\mono` sets its argument as ordinary text, so markup works in it and a bare `~` is a tie, as it
is everywhere (and as in LaTeX's `\texttt`). A path that starts in a home directory writes its
tilde as `\~`:

```texish
Copy the script to \mono{\~/bin}.
```

A short span is never broken across lines: `7 > 6` split as "7" at the end of one line and "> 6"
at the start of the next reads as two pieces of code. A `\mono` span of at most `monobreaklimit`
characters (spaces counted; default 20) has its spaces set as ties; a longer one may still break
at a space. `\set monobreaklimit {0}` turns this off. The shape wrappers (`\italic`, `\bold`, …)
have the same rule under `shapebreaklimit`, off by default; the book package's `\epigraph` sets it
so that a short title in a source stays whole.

The characters TeX escapes print as themselves, in text and in math alike: `\%`, `\&`, `\#`,
`\$`, `\_`, `\{` and `\}` (`$a \mathbin{\%} d$` is "a % d"). TeX's text accents work on the next
character or a braced one — `\^{o}` ô, `\'{e}` é, `` \`{a} `` à, `\"{u}` ü — and `\^{}` alone is a
caret.

## Code listings

`\code[language]{…}` and the `code` environment set a listing one source line per output line,
syntax-highlighted; the `verbatim` environment sets text literally, which suits a program's output.
Out of the box a listing is set at the running size with no space or decoration around it. A book
styles its listings once, near the top, with `\set` — the `code…` variables for code and the
`verbatim…` ones for output (the full table is under *Listing style* in the command reference):

```texish
\set codesize 8.5            // code at 8.5pt under a 10pt body
\set codeleading 10.5
\set codeabove 6
\set codebelow 6
\set codebackground {#f2f2f2} // a light tint, with a hairline frame
\set codeframe {#b0b0b0}
\set codeminlines 2          // never strand one line at a page break

\set verbatimsize 8.5        // program output: same size, a bar down the left instead
\set verbatimleading 10.5
\set verbatimbar {#606060}
\set verbatimpadding 6
```

A decorated listing spans the measure and may break across pages between any two lines; each piece
keeps its tint and side rules, and is left open at the break, the usual sign that a block continues
overleaf. `codeminlines 2` forbids the breaks that would leave a single line of a listing alone at
the foot or head of a page; it counts only lines with something on them, so an `import` followed by
a blank line is still one line. A short listing reads best not broken at all, as LaTeX's listings
keep one: `codekeeplines 10` moves any listing of up to ten lines whole to the next page instead —
inside a box that breaks across pages too — and `verbatimkeeplines` does the same for output.

```texish
\set codekeeplines 10
\set verbatimkeeplines 10
```

A long listing of several functions reads best broken at a blank line between two of them, rather
than with a doc comment left at the foot of one page and its function overleaf. Penalties ask for
that: `codelinepenalty` discourages a break between two lines and a negative `codeblankpenalty`
rewards one after a blank line. On a ragged-bottom page give `topskip` some stretch too, as plain
TeX's `\raggedbottom` does, so that ending a page a few lines short is cheap enough to choose:

```texish
\set raggedbottom {1}
\topskip 10pt plus 60pt
\set codelinepenalty 100
\set codeblankpenalty -100
```

A listing is part of the paragraph around it, as with LaTeX's `listings`: text written straight
after it — no blank line — is the rest of the paragraph that introduced it and starts flush; after a
blank line it is a new paragraph and is indented. (As everywhere in texish, a line holding only `}`
counts as blank.) The text after a listing is spaced and led exactly as the text before it. So:

```texish
The loop doubles each number:
\begin{code}
for x in xs do println(2 * x)
\end{code}
and stops at the end of the list.   // flush: the sentence goes on

That is all a loop is.               // indented: a new paragraph
```

A line too wide for the measure is set as written, running into the margin, and texish warns
`overfull listing line N` with the line's start, as it does for an overfull `\hbox`.

## Listings from files

A book about programming should print the code its tests run, not a pasted copy that drifts.
`\codefile` sets a file as a highlighted listing and `\verbatimfile` sets a file plain — a
program's expected output, say:

```texish
\codefile{../code/programs/ch01/hello.avin}
\verbatimfile{../code/programs/ch01/hello.out}
```

The path is relative to the file that holds the command, so a chapter pulled in with `\include`
names its code relative to itself. The language comes from the extension (`hello.avin` uses an
`avin.tmLanguage.json` beside the document or a bundled grammar of that name) or is given as
`lang:avin`.

To show part of a file, give `lines:` (`lines:3-10`, `lines:12-`) or mark a region in the source
with comment lines and name it:

```avin
// tag::loop[]
while i < 10 do
  i += 1
// end::loop[]
```

```texish
\codefile region:loop {../code/programs/ch03/count.avin}
```

The marker lines never appear in the listing — neither the selected region's nor those of other
regions inside it — and the selection's common indentation is removed, so a region cut from the
middle of a function sits at the left margin. Its colours are the ones it has in the whole file, even
where it starts inside a block comment or a class body. A whole file is never dedented, and `\verbatimfile`
never dedents at all: program output is set byte for byte, as LaTeX's `\verbatiminput` sets it, so
output whose every line begins with spaces keeps them.

## Subscripts and superscripts

`\textsub` and `\textsup` set a subscript or superscript in running text, sized from the
current font (so they scale with the body):

```texish
H\textsub{2}O          the 1\textsup{st}          x\textsup{2}
```

(The `chem` package's `\dn` / `\up` are these under chemistry-friendly names.)

## Colour

`\color` sets the pen for the rest of the current group; `\textcolor` colours just its
argument. A colour is a CSS name (`blue`, `darkred`, …), a `#RRGGBB` hex code, a `#RRGGBBAA`
hex code that carries its own alpha, or the keyword `transparent`.

```texish
\textcolor{firebrick}{a single red word}, then black again.
{\color{blue}the rest of this group is blue.}
```

To make a colour translucent, add an optional `[alpha]` (0–1) or use an eight-digit code —
the two are equivalent:

```texish
\textcolor[0.5]{firebrick}{a half-opaque word}
\textcolor{#b2222280}{the same, written as #RRGGBBAA}
```

`\pagecolor` sets the colour painted across the whole page, under all content — a solid
band, a translucent tint, or `transparent` to leave the page clear. It applies to the
document's pages, so give it in the preamble. A translucent or transparent page composites
correctly when the output is used as an overlay (for example a video lower-third):

```texish
\pagecolor[0.6]{black}   // a 60%-opaque black band the video shows through
\pagecolor{transparent}  // clear page; only the drawn content is opaque
```

The optional `[alpha]` and eight-digit codes work for the box fills too — `\colorbox` and
`\fcolorbox` (see [Boxes](/reference/commands/)) and the picture-mode `\fill` / `\stroke`.

For a band of a **fixed size regardless of the text** — a lower-third that is always, say, a
third of the frame tall — put the text in a fixed-height `\parbox` inside a translucent
`\colorbox`. The `[height]` and inner-position arguments of `\parbox` hold the content (a
heading and a paragraph here) top, centre, or bottom within a box that keeps its size:

```texish
\pagecolor{transparent}
\vfill
\noindent\colorbox[0.6]{black}{\parbox[c][180pt][c]{\linewidth}{
  \color{white}\font lmroman 40 {sans bold}A Lower-Third Heading

  \color{white}\font lmroman 22 {sans}A paragraph of normal flowing text beneath it, which
  wraps as usual while the band around it stays a fixed 180pt tall.
}}
```

## Clickable links

`\href` and `\url` produce **real clickable link annotations** in PDF output (and draw the
text blue on every backend). The URL is read verbatim, so a `//`, `~`, or `%` in the
address survives intact.

```texish
Visit the \href{https://example.org/docs}{documentation} for details, or go straight to
\url{https://example.org}.
```

`\href{url}{text}` links the display *text*; `\url{url}` typesets the address itself, in
the monospaced face, as a link to itself.
