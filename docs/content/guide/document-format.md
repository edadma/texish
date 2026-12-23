---
title: "The Document Format"
weight: 1
---

The engine itself is small — boxes, glue, macros, math. The familiar article furniture
(titles, sections, lists, figures) comes from a *format* you load at the top of a document:

```texish
\use{document}
```

This is the analogue of plain TeX's format or a LaTeX document class, kept deliberately
small. `\use` resolves the format from texish's bundled packages, so nothing else is
needed. Everything below assumes it is loaded.

The everyday conveniences — the size ladder (`\large`, `\Large`, …), the vertical skips
(`\smallskip`/`\medskip`/`\bigskip`), single-line alignment (`\centerline` and friends),
the TeX logos and the `center` / `flushleft` / `quote` environments — actually live in a
lighter package, **`base`**, that carries none of the article furniture. `document`
builds on it (`\use{base}`), so they are all available here; but a page that wants only
those — a caption, a flyer, a title card — can load `\use{base}` alone and skip titles,
sections and page numbering. (The inline shape commands `\italic`, `\bold`, `\smallcaps`,
`\mono` and friends are engine primitives — available with no package at all.)

## Title block

Declare the title, author, and date, then typeset the block with `\maketitle`:

```texish
\title{On the Electrodynamics of Moving Bodies}
\author{A. Einstein}
\date{June 1905}
\maketitle
```

Each is optional; `\maketitle` centers whichever were given. A `\subtitle{…}` is set under
the title, smaller. A title too wide for the measure breaks onto centred lines, as LaTeX's
does, rather than overhanging the margins (each line is a `\centerpar`, which is `\centerline`
when the text fits). What each recorded is available again as `\thetitle`, `\thesubtitle`,
`\theauthor` and `\thedate`, for a cover or a running head.

## Abstract

```texish
\begin{abstract}
A short summary of the document, indented on both sides under a centered heading.
\end{abstract}
```

## Sections

`\section` and `\subsection` are auto-numbered; a subsection's number resets with each new
section. The first paragraph after a heading is set flush left with no indent, as in a
LaTeX article; following paragraphs indent.

```texish
\section{Introduction}
The opening paragraph sits flush against the left margin.

A second paragraph opens with the usual first-line indent.

\subsection{Background}
Numbered 1.1, 1.2, and so on.
```

There are three numbered levels — `\section`, `\subsection`, `\subsubsection` — and below them two
unnumbered run-in headings, `\paragraph` and `\subparagraph`, which set their title bold on the same
line as the text they introduce. The space above a run-in heading is `paragraphskip` (a
`\medskip`, 6pt plus 2pt minus 2pt) and `subparagraphskip` (a `\smallskip`); `\set paragraphskip
{0}` sets the heading one ordinary baseline below the text above it. Every numbered heading has a starred form (`\section*{…}`) that
skips the counter and files no contents entry.

A heading is never left alone at the foot of a page: it ends with a `\nobreak`, so a page that
cannot hold the heading and the first lines of its text breaks before the heading instead. That
holds however many `\label`s and `\index` entries are written after the heading, as LaTeX's does —
labels, index and contents entries, bookmarks and marks are invisible points, and the page builder
looks through them when it decides where a page may end.

`\appendix` restarts the top-level counter and switches its number to a letter, so the sections after
it read Appendix A, B, … while every command around them stays the same. In the `book` package it
does the same to the chapters, and the section numbers, float captions and contents entries beneath
them follow the letter.

## Cross-references and a table of contents

`\label` binds a name to the section (or figure or table) it follows — its number, its kind, its
title and its page. `\ref` prints that number later and `\pageref` prints the page it landed on.
Forward references work because the document is typeset twice over a shared label table — the first
pass learns every number and page, the second fills them in.

```texish
\section{Results}
\label{sec:results}
...

As shown in section~\ref{sec:results} on page~\pageref{sec:results}, ...
```

The page a `\pageref` prints — and the page a contents line or index entry shows — is the folio as
the page itself prints it: `\thepage`, expanded when the page ships. By default it is the page number
in arabic; redefine it and every reference follows, as LaTeX's `\thepage` does:

```texish
\def thepage {\roman{\the\pageno}}     // front matter: references read "iv"
\def thepage {\secno-\the\pageno}      // a manual numbered by section: "6-2"
```

Three more references read the other things `\label` recorded: `\autoref` prints the number with
its kind word in front (`Section 3`, `Figure 1`), `\nameref` prints the title, and `\eqref` prints
the number in parentheses for an equation.

```texish
\autoref{sec:results} confirms the bound; see also ``\nameref{sec:results}''.
```

`\tableofcontents` (or `\contents`, which adds an unnumbered heading) lists the sections with their
page numbers and a dotted leader between, built from the headings that have been recorded.
`\listoffigures` and `\listoftables` do the same for captioned floats — each `\caption` files itself
into the matching list — and `\listoffigs` / `\listoftabs` add an unnumbered heading above them:

```texish
\maketitle
\contents
\listoffigs
```

### Links and the PDF outline

In PDF output every cross-reference is a link: `\ref`, `\autoref`, `\pageref`, `\nameref`,
`\eqref` and `\cite` jump to their label, a contents line's page number to its heading, and an index
page number to the place the term was marked. A printed book wants its links to look like its text,
so they carry no box and no colour; `\set linkcolor {blue}` colours them for a screen edition (and
`\set urlcolor {…}` does the same for `\href` and `\url`, which the article format draws blue and the
book format in the text colour). `\hypertarget{name}{text}` and `\hyperlink{name}{text}` make links of
your own.

The PDF viewer's sidebar lists the outline: every part, chapter and section that has a contents
line, nested, plus the headings the contents leaves out — the book's unnumbered chapters (an
introduction, the bibliography, the index) and the article's `\section*` — which file a
`\pdfbookmark` instead. `\set outlinedepth {2}` adds subsections. `\title` and `\author` also set
the PDF's Title and Author.

### Labels from another document

A book published in parts (fascicles) refers to chapters a given part does not print. Declare those
labels up front with `\newlabel{name}{number}{kind}{title}{page}` and the references print as if the
chapter were there; a label the document itself declares always wins, and a reference to a declared
label is plain text rather than a link. Rather than writing the lines by hand, render the whole book
once with `--write-labels`, which writes every label as a `\newlabel` line, and `\include` that
file in each part:

```texish
\newlabel{ch:functions}{3}{Chapter}{Functions and Their Design}{57}

see \autoref{ch:functions}, \nameref{ch:functions}   // see Chapter 3, Functions and Their Design
```

```sh
texish --write-labels labels.texish main.texish
```

## Lists

Lists nest, and the markers hang to the left of the text so wrapped lines align under the
content rather than the marker.

```texish
\begin{enumerate}
\item First point.
\item Second point.
\end{enumerate}

\begin{itemize}
\item A bullet.
\item Another bullet, with a nested list:
  \begin{itemize}
  \item a deeper bullet.
  \end{itemize}
\end{itemize}
```

Both kinds of label change with depth, as in LaTeX: an `enumerate` counts `1.`, then `(a)`, then
`i.`, then `A.`, and an `itemize` marks `•`, then `–`, then `∗`, then `·`. Each is a macro of its own
— `\labelenumi` through `\labelenumiv`, `\labelitemi` through `\labelitemiv` — so redefining one
changes that level throughout the document:

```texish
\def labelitemi {→}
```

A list is laid out as LaTeX lays one out. The paragraph it interrupts ends before it, and it is held
off the text above and below by `listtopsep` (8pt plus 2pt minus 4pt), its items by `listitemsep`
(4pt plus 2pt minus 1pt); a list nested in an item uses the smaller `sublisttopsep` and
`sublistitemsep`. Each level moves the margin in by `listindent` (22pt), and an item's run-over lines
hang under its text, with the bullet or number out in the indent; a `description` term starts at the
enclosing margin and its definition's run-over lines are indented. The spacing is set by variables:

```texish
\set listitemsep {0}           // items set solid
```

What follows a list depends on the source, exactly as in LaTeX. Text that carries straight on
after `\end{itemize}` continues the interrupted paragraph, so it starts flush; text after a
**blank line** is a new paragraph, so it is indented:

```texish
\begin{itemize}
\item a point
\end{itemize}
and this continues the sentence, flush.

\begin{itemize}
\item a point
\end{itemize}

This is a new paragraph, indented.
```

The list environments end with the `\endparenv` primitive, which is what tells the two apart; an
environment of your own that should behave the same way ends with it too. So do `center`,
`flushleft`, `flushright`, `quote` and `quotation`, as in LaTeX, where they are lists too.

Each `enumerate` level has a counter of its own, so a nested list never disturbs the numbering of the
list around it.

## Quotations

`quote` indents a block on both sides; `quotation` indents it further. Both revert at the
matching `\end`. Like a list, either one ends a paragraph it interrupts, and what follows it works
the same way too: text straight after `\end{quote}` carries the paragraph on, flush, and text after
a blank line is a new, indented paragraph. `center`, `flushleft` and `flushright` behave alike.

```texish
\begin{quote}
The art of writing is the art of discovering what you believe.
\end{quote}
```

## Footnotes

`\footnote` raises a numbered marker in the text and sets its body at the foot of whatever
page the marker lands on.

```texish
The result was first noted by Gauss\footnote{In a letter of 1809.} and later refined.
```

## Margin notes

`\marginpar` sets a short note in the margin beside the line it is written on. The note takes no room
in the text: the line is set, and the page broken, exactly as if it were not there, so adding one
never reflows the paragraph that carries it.

```texish
The engine breaks paragraphs by cost.\marginpar{As TeX does, and for the same reason.}
```

One-sided the note goes in the right margin; two-sided it goes in the *outer* one — the right of a
recto, the left of a verso — so notes sit at the open edges of an opening rather than down its
gutter. `\marginparwidth` is the measure and `\marginparsep` the gap from the text; `\marginparstyle`
is how the note is set, a small face with a ragged right margin by default.

## Citations and a bibliography

`thebibliography` sets a numbered reference list and `\cite` names its entries in the running text.
The two are joined by the ordinary cross-reference machinery: `\bibitem{key}` labels its entry under
the number it was given, so a `\cite` of it resolves across passes exactly as `\ref` does — a
citation of an entry further down the document shows `??` until the pass that has seen it, never a
stale number.

```texish
As shown before\cite{knuth}, and in both accounts\cite{knuth lamport}, ...

\begin{thebibliography}
\bibitem{knuth} Knuth, Donald E. \italic{The \TeX{}book}. Addison-Wesley, 1984.
\bibitem{lamport} Lamport, Leslie. \italic{\LaTeX}. Addison-Wesley, 1994.
\end{thebibliography}
```

`\cite` takes one key or several separated by spaces, and prints them as one bracketed group —
`[1]`, `[1, 2]` — rather than as several brackets in a row. The list's heading is `\bibname`,
"References" in an article and "Bibliography" in a book.

### A bibliography from a database

For more than a handful of references, `\use{bibliography}` keeps the entries out of the text, in a
BibTeX `.bib` file — the format every reference manager exports — and builds the list from what the
document cites. The engine only reads the file (`\readbibtex`); citing, sorting, labelling and the look
of an entry are the package's, written in the document language.

```texish
\use{book}
\use{bibliography}
\bibliographydata{refs.bib}
\bibliographystyle{authoryear}

Programs are written for people to read, as \citet{sicp} argued
\citep[p.~xvii]{sicp2}; see also \cite{kr, taocp1 hoare69}.

\backmatter
\printbibliography[backrefs]
\printbibliography[all annotations][Further reading]
```

```bibtex
@book{sicp,
  author    = {Harold Abelson and Gerald Jay Sussman},
  title     = {Structure and Interpretation of Computer Programs},
  publisher = {MIT Press}, address = {Cambridge, MA}, year = 1985,
  annotation = {The book that taught a generation to think of programs as ideas.}
}
@article{hoare69,
  author  = {Hoare, C. A. R.},
  title   = {An Axiomatic Basis for Computer Programming},
  journal = {Communications of the {ACM}}, volume = 12, number = 10,
  pages   = {576--580}, year = 1969, doi = {10.1145/363235.363259}
}
```

**The database.** Entries are `@type{key, field = value, …}`, values in braces or quotes, numbers
bare, `@string` abbreviations and `#` concatenation as in BibTeX; the month names `jan`…`dec` are
predefined. The types are filed under kinds — `book`, `article`, `inproceedings` (also
`conference`), `incollection`, `inbook`, `thesis` (`phdthesis`, `mastersthesis`), `web` (`online`,
`www`), `manual`, `report` (`techreport`), `misc` and the rest as written. The fields used are
`author`, `editor`, `title`, `year`, `month`, `publisher`, `address`, `journal`, `booktitle`,
`volume`, `number`, `pages`, `edition`, `series`, `school`, `institution`, `organization`,
`howpublished`, `url`, `doi`, `note` and `annotation` (or `annote`). TeX markup in a value is decoded
to text — accents (`{\"o}`, `\c{c}`), `\ss` and the other special letters, `--` and `---`, `~`,
quotes, protective braces — and any other command is dropped with its argument kept. `url` and `doi`
are kept exactly as written, and so is an address in `\url{…}` inside another field; elsewhere a `~`
is a space that does not break, and `\textasciitilde` prints one. Names follow BibTeX's rules: "Donald E. Knuth", "Knuth, Donald E.",
"van Rossum, Guido", "Steele, Jr., Guy L.", a braced `{World Wide Web Consortium}` for an
organization, and `and others` for "et al.". A key defined twice keeps its first entry, with a
warning.

**Citing.** `\cite{key}` or `\cite{k1 k2}` (spaces or commas), with an optional note after the last
key: `\cite[p.~12]{key}`. In the **author-year** style `\cite` and `\citep` give "(Abelson and
Sussman 1985, 1996; Hoare 1969, p. 12)" and `\citet` "Abelson and Sussman (1985)"; in the
**numeric** style `\cite` and `\citep` give "[1, 4, p. 12]" (numbers in order) and `\citet`
"Abelson and Sussman [1]". Three or more authors cite as "Felleisen et al.", tied
(`Felleisen~et~al.`) so the line never breaks inside it, and an author-year citation's year is tied
to the name the same way. `\nocite{keys}` puts
entries in the list without citing them. A key that is not in the database is never an error: it
prints in bold with a question mark, `nosuch?`, and a warning naming it goes to standard error.

**Styles.** `\bibliographystyle{authoryear}` (the default) sorts the list by author, then year, then
title, and tells apart two works that would cite alike as "1985a" and "1985b".
`\bibliographystyle{numeric}` numbers the entries in the same order, and
`\bibliographystyle[citation]{numeric}` in the order they are first cited. The style governs both the
citations and the list.

**The list.** `\printbibliography` prints the entries cited — on this pass, and on the previous one, so
a list set before its citations is complete — under `\bibheading`. Its first optional argument is a
list of words: `all` (every entry in the database), `backrefs` ("Cited on pages 4, 17." after each
entry) and `annotations` (each entry's `annotation` on a paragraph of its own under it — an annotated
"Further reading" — set apart from the entry: `bibannotationindent` (12) points further in than the
entry's run-over lines, after `\bibannotationskip`, in `\bibannotationstyle`, a size smaller); its second is a title in place of `\bibname`. An entry reads "Abelson, Harold,
and Gerald Jay Sussman. 1985. *Structure and Interpretation of Computer Programs.* Cambridge, MA:
MIT Press." — in the numeric style "[1]" hangs in the margin and the year moves to the end, after the
publisher. A book's title is italic, an article's quoted with the journal italic; a URL, or the DOI as
a link, is set in `\mono` and may break after a slash. Each part is its own macro
(`\bibformatauthors`, `\bibformattitle`, `\bibformatarticle`, `\bibformatbook`,
`\bibformatbackref`, `\bibformatannotation`, …) so one can be redefined without copying the rest.

Citations resolve across passes like every reference: each printed entry is labelled `bib:key`, so a
citation ahead of the list shows `??` (numeric) or the plain year (author-year) until the next pass.

## An index

`\index{term}` marks a point as a place the term is discussed, and draws nothing where it is written.
`\printindex` sets everything collected in two balanced columns that flow from page to page: one
line per distinct term, alphabetically under a bold letter heading per initial, each with the pages
it was marked on, in the order those pages were printed, and repeats of a page dropped.

```texish
Paragraphs are broken by cost.\index{line breaking}

...

\printindex
```

Like a table of contents, an index appears once the document has been set through — the pass that
collects the marks is not the pass that can know what pages they fell on.

An entry is written in makeindex's syntax:

| Entry | What it files |
|---|---|
| `\index{\ttfamily ADD}` | the term with its markup — it prints in mono and files under plain `ADD` |
| `\index{add@\ttfamily ADD}` | an explicit sort key before the `@`, the printed form after it |
| `\index{registers!general}` | a subentry, indented under its term; another `!` makes a sub-subentry |
| `\index{opcode\|bold}` | this page set through `\bold` — the principal reference |
| `\index{traps\|(}` … `\index{traps\|)}` | one range over every page from the first mark to the second |
| `\index{jump\|see{branch}}` | a cross-reference, *see branch*, in place of a page |
| `\index{jump\|seealso{call}}` | *see also call*, after the pages |

**An entry is expanded before it is filed**, as LaTeX's `\index` writes its argument. A macro parameter
is replaced by what was passed, a macro expands, and a variable or a computed value (`\nth`, `\seq`,
`\calc`, `\upcase`, a loop variable, an `\if` choosing its text) becomes what it computes; every other
command, such as `\ttfamily`, `\bold{…}` or `\itshape`, stays in the entry as markup, with whatever it
holds expanded in turn. So a term built inside a macro files under its value:

```texish
\def form asm {\index{\nth{\seq{\asm}}{1}}}
\form{ADD rd, rs}
\index{ADD}
```

indexes `ADD` once, on both pages, not twice.

- **A term is found by its sort key alone**: the plain text of the expanded term, with commands and
  braces dropped. `\index{ADD}`, `\index{\ttfamily ADD}` and a computed `ADD` are one entry. Keys
  that differ even in case (`ADD`, `add`) are separate, as in makeindex.
- **What the entry prints as** is the earliest spelling that differs from the bare key — one with
  markup, or an explicit `key@display` — and the key itself when every spelling is plain. A plain
  `\index{ADD}` first, then `\index{\ttfamily ADD}`, prints in mono; two different markups print as
  the first.
- **What an expansion produces is read as makeindex syntax afterwards**, exactly as the text
  LaTeX writes to the `.idx` file is read by makeindex. A `!`, `@` or `|` in a variable's value
  therefore splits a level, separates key from display, or starts the page format. Quote it with `"`
  (`a"!b`) in the value, or write the entry with the text in braces (`\index{{a!b}}`).
- **An entry with no text is an error** — written empty, or a term whose macro expands to nothing,
  or `!sub` with nothing before the `!` — reported as "an index term is empty".
- `\for`, `\set` and other commands that act rather than yield a value are not run during
  expansion: they stay written in the entry. A loop variable is a value, so
  `\for\i{\seq{a b}}{\index{\i}}` indexes `a` and `b`.

Any command can follow `|`: `|name` sets the page through `\name`, `|(name` sets a whole range
through it, and `|name{text}` — a command with an argument — is a cross-reference, set as
`\name{text}` after the pages. A `"` makes the character after it literal (`"!`, `"@`, `"|`), and so
does writing it inside braces.

Pages are merged into ranges where they are consecutive: `4-1, 4-2, 4-3` lists as `4-1–4-3`.
Consecutive means the same prefix and the next number (or the next roman numeral), so a run stops at
a section boundary — `4-9, 5-1` stays two pages — while an explicit `|(` … `|)` range may cross one.
A page marked both plainly and through a command keeps the command. A term that only has
subentries lists no pages of its own.

The look is in the package and can be redefined: `\indexcolumns` (2), `\indexindent` (the indent
per subentry level) and `\indexhang` (the indent of an entry's run-on lines) are settings;
`\indexformat`, `\indexgroup`, `\see` and `\seealso` are macros. Underneath, `\indexlist` does the
gathering — see the commands reference.

## A glossary

The `glossary` package keeps a textbook's terms in one place, ties each to where the text uses it, and
collects the ones a document actually uses at the back, with their definitions.

```texish
\use{book}
\use{glossary}
\include{terms.texish}

...

An avin program is read by a \gls{compiler}, which turns it into \gls{nativecode}.
\Glspl{compiler} for many languages need every type written out.

...

\backmatter
\printglossary
```

where `terms.texish` declares each entry once — options first, as name:value, then the key and the
definition:

```texish
\glossaryentry {compiler} {A program that reads source code and writes the machine code that does
  what it says.}
\glossaryentry term:{native code} {nativecode} {Instructions in the processor's own machine language.}
\glossaryentry term:null plural:nulls {null} {A value meaning “no object”; avin has no \mono{null}.}
\glossaryentry term:{type inference} sort:{inference, type} {typeinference} {…}
```

The term defaults to the key, the plural to the term with an *s*, the sort text to the term. A
definition may hold markup; it is kept as source and set where the glossary is printed.

`\gls{key}` prints the term, `\glspl{key}` its plural, and `\Gls` / `\Glspl` capitalise the first
letter for the start of a sentence. The **first** use in the document is set in italic, as a textbook
introduces a term, and carries the label `gls:key`; every later use is plain. Redefine
`\glsfirstformat` and `\glsformat` (each takes the word) for another look.

`\printglossary` sets, sorted, **only the terms marked in this document** — a term declared but never
used is left out, so a chapter or fascicle rendered on its own has a glossary of just its own terms.
Each entry is a hanging paragraph: the term in bold, its definition, then "First used on page N."
("page~N" is tied, so the number is never left alone on the last line).
`\printglossary pages:all` lists every page the term is marked on instead ("Pages 1–2, 7."), and
`pages:none` no page. The heading is `\glossaryheading`, a `\section*` (a `\chapter*` in `book`) titled
`\glossarytitle`, "Glossary".

With `\global\set glossaryindex {1}` every marked use also files an index entry for the term, under its
sort text, so the index and the glossary list the same pages.

Like the index, the glossary appears once the document has been set through. An undeclared key prints
**??key** in the text and writes a warning rather than stopping. Each term's sort text must be distinct:
the glossary rides the index machinery, which finds a term by its sort text.

## Theorems, exercises and proofs

The `theorem` package gives amsthm's numbered environments:

```texish
\use{theorem}
\newtheorem{theorem}{Theorem}[chapter]      // Theorem 3.1, 3.2, … reset each chapter
\newtheorem{lemma}[theorem]{Lemma}          // shares the theorem sequence: Lemma 3.3
\theoremstyle{definition}
\newtheorem{exercise}{Exercise}[section]    // Exercise 3.2.1, reset each section

\begin{exercise}[Reverse]\label{ex:rev}
Write a function that reverses a list.
\end{exercise}

See \autoref{ex:rev}, \nameref{ex:rev}.     // See Exercise 3.2.1, Reverse.
```

A `\label` inside a theorem names the theorem: `\ref` gives its number, `\autoref` its head word
and number, `\nameref` its note. After `\end` a `\label` names the enclosing section again.

`\theoremstyle` applies to the `\newtheorem`s after it: `plain` (the default) sets a bold head over
an italic body, `definition` a bold head over an upright body, `remark` an italic head over an
upright body. Numbering within a sectioning level prefixes that level's full number, so in a book
`[section]` numbers chapter.section.n.

`\begin{proof}…\end{proof}` sets an italic "Proof." head (`\proofname`, or the head given in
brackets: `\begin{proof}[Proof of \autoref{thm:main}]`), an upright body, and the end-of-proof box
`\qed` flush right at the end of the last line. A proof that already set `\qed` — at the end of a
display, say — gets no second box.

The space above and below every theorem and proof is the pair of lengths `theorempreskip` and
`theorempostskip`, each `3pt plus 1pt minus 1pt`; change them with `\setlength`.

For a package that builds on a theorem environment (solutions collected at the back of a book, for
instance), each `\begin` sets four global variables: `\thmenv` (the environment's name),
`\thmhead` (its head word), `\thmnumber` (its formatted number, `3.2.1`) and `\thmnote` (its note,
empty when none). They keep those values after `\end` until the next theorem begins.

## Spacing and page breaks

```texish
\smallskip   \medskip   \bigskip       % named vertical gaps
\vskip 12pt plus 2pt minus 1pt         % explicit vertical glue
\vfill                                  % stretchable fill to the page bottom
\eject                                  % force a page break (\vfill\eject to flush)
```

Page breaks are chosen by cost, as in TeX: the break of least badness-plus-penalty wins, so a
positive `\penalty` steers a break away from a spot that would strand material at the foot of a
page. On an ordinary page (rigid interline glue) this comes to the same thing as filling each page
as far as it will go.

A space between paragraphs is a place a page may end when it follows material — a line or a box —
as in TeX. Unlike TeX, the invisible points between them do not count as material: a `\label`, an
`\index` entry, a contents entry, a bookmark or a `\mark` written after a `\nobreak` leaves the space
after it as unbreakable as the space before it, so writing one never opens a break.

To keep something with the block above it when it is written after that block has ended, put a
no-break above the block's space below, as LaTeX's `\addpenalty` does — the spacing is unchanged and
no page can end between the two:

```texish
\addpenalty{10000}
```

The penalty goes above the whole run of space at the foot of the vertical list (a listing's space
below and its environment's after it are two), and above any labels or marks among it. Inside a
paragraph it does nothing. The `solutions` package keeps an exercise's "(Solution on page N.)" note
with it this way.

Inside a paragraph `\penalty` steers line breaks the same way, and `\penalty -10000` forces one. As
in TeX, the line ends at the penalty and the glue before it stays in the line: a line ended by a
forced break alone is justified like any other, while `\hfil\penalty -10000` lets the `\hfil` take
all the stretch, so the line is left ragged at its natural spacing. Glue after the break is
discarded, so the next line starts flush.

## Multiple columns

`\columns{n}{…}` sets its body as *n* columns, as LaTeX's `multicols` does — typeset once at the
column measure, then cut into columns and stood side by side. An optional `gap:` sets the gutter
(one em by default).

```texish
\columns{2}{
A long passage that the engine pours into two columns of equal height, the way a newspaper or a
two-column paper reads: down the first column, then back up to the top of the second.
}

\columns gap:24pt {3}{ ... three columns with a wider gutter ... }
```

A block longer than the page flows: its columns fill the rest of the current page, the page breaks,
and the next page's columns take up where they left off. The last page is balanced — its columns
brought level, any extra line in the earlier ones — and so is a block that fits on one page. A
column breaks only where a page could, so a `\nobreak` keeps a heading with the line below it at a
column foot as at a page foot. A footnote written in a column is set at the foot of the page its
column lands on, across the full measure, and the columns on that page are shortened to make room
for it. Written in the middle of a paragraph, the block ends that paragraph
first. Inside a box, where there is no page to flow onto, the whole body is balanced into one block.

## Boxes, minipages, and lengths

`\mbox` keeps a phrase on one line; `\makebox` gives a box an explicit width, with its content
flush left, centred, flush right, or stretched (`l` / `c` / `r` / `s`); and `\parbox` sets a whole
paragraph into a box of a chosen width, so two columns of text can sit side by side. The width may
be a dimension or a fraction of `\linewidth`.

```texish
\mbox{Newton--Raphson}                       % never breaks across a line
\makebox[0.5\linewidth][r]{flush right}
\parbox{0.3\linewidth}{A paragraph set in a narrow box.}
```

`minipage` is the environment form of `\parbox`, which reads better for more than a few words. The
optional `[t]` / `[c]` / `[b]` aligns the box on the surrounding baseline by its first line, centre,
or last line:

```texish
\begin{minipage}[t]{0.45\linewidth}
The left column of a two-column row.
\end{minipage}\hskip 24pt \begin{minipage}[t]{0.45\linewidth}
The right column, top-aligned with the left.
\end{minipage}
```

A *length* is a dimension variable. `\newlength` declares one, `\setlength` assigns it, and
`\addtolength` adjusts it; the result is read back as `\name` and drives real spacing:

```texish
\newlength{gutter}
\setlength{gutter}{20pt}
\addtolength{gutter}{1em}
\hskip\gutter
```

`\if {test} … \else … \fi` chooses a branch on a boolean test. The test is an ordinary expression, so
`\=` compares two strings and the comparison operators (`\>`, `\<`) compare numbers.

```texish
\if {\> {\the\pageno} {1}} not the first page \else the first page \fi
```

## Framed and tinted boxes

`\use{box}` adds the `framed` environment: a box with a tint, a rule (all round, or a bar down the
left), padding, rounded corners and a title, around any body — paragraphs, lists, display math,
`\code` listings. Its look is a handful of `box…` variables (listed in the
[command reference](/reference/commands/#framed-boxes-usebox)); the first optional argument is run
inside the box before anything else, so settings written there last for that box alone, and the
second is the title.

```texish
\use{box}

\begin{framed}
A plain box: a thin black rule all round, 6pt of padding.
\end{framed}

\begin{framed}[\set boxbg {#f4f4f4} \set boxradius {5pt} \set boxtitlebg {#dcdcdc}][The design recipe]
\begin{enumerate}
\item Describe the data.
\item Write the signature and purpose.
\item Work examples, then write the function, then test it.
\end{enumerate}
\end{framed}
```

**Breaking.** A box longer than the room left on the page is cut — at a place a page could break,
with the engine's `\vsplit` — so that it fills the page, and it continues at the top of the next. The
cut is left *open*: the tint and the side rules run to the edge of the page's text, there is no rule
across the cut and the corners there are square, so a reader sees one box carried over rather than
two. The title appears only on the first piece. No piece is shorter than `boxminpiece` (three
lines), so a short box that does not fit below the text moves to the next page whole instead of
breaking.

**Notes, tips and warnings** are a left bar and a tint. Keep a style as a macro of settings and hand
it to the box:

```texish
\def notestyle {\set boxframe {left} \set boxrule {3pt} \set boxrulecolor {#3b73b9} \set boxbg {#eef4fb}}
\def tipstyle {\set boxframe {left} \set boxrule {3pt} \set boxrulecolor {#3c8d40} \set boxbg {#eef7ee}}
\def warnstyle {\set boxframe {left} \set boxrule {3pt} \set boxrulecolor {#c0392b} \set boxbg {#fbeeec}
  \set boxtitlecolor {#c0392b}}

\begin{framed}[\notestyle][Note]
Integers in avin never overflow.
\end{framed}
```

**Numbered kinds.** `\newboxkind{name}{Heading}{list}[within]{settings}` makes an environment that
numbers its boxes (within the chapter, here), titles each "Heading N: title", accepts a `\label`
for `\autoref`, and files itself into a contents list, which `\contentslist` prints like a list of
figures. A biography, with a small portrait floated right inside the box by the `float` package's
`\wrapfigure` (the box always closes below the picture, however short the text):

```texish
\use{float}
\use{box}
\newboxkind{biography}{Biography}{bio}[chapter]{\set boxbg {#f6f1e7} \set boxradius {4pt}
  \set boxtitlebg {#e9dfc9} \set boxrulecolor {#8a6d3b}}

\begin{biography}[Euclid (c.~300 BC)]
\label{bio:euclid}
\wrapfigure{r}{0.9in}{\includegraphics[width=0.9in]{euclid.jpg}}
Euclid of Alexandria collected the geometry of his time into the {\itshape Elements} …
\end{biography}

… the algorithm Euclid gives (\autoref{bio:euclid}) …

\chapter*{List of Biographies}
\contentslist{bio}{lofformat}
```

`\autoref{bio:euclid}` prints "Biography 3.1". A rule box is another kind —
`\newboxkind{rule}{Rule}{rules}[chapter]{…}` — and a kind needs no list if none is wanted; give it a
name nothing prints. The kind's title form is `\boxkindtitle{heading}{number}{title}`, and its style
`\boxtitleformat{title}` (bold); `\def` either to restyle every box.

## Running heads and feet

The format ships a page number in the footer. Override `\footline`, or define a
`\headline`, to change the running head or foot; `\the\pageno` is the current page.

```texish
\def headline {\hfil\italic{Draft}\hfil}
```

## Two-sided documents

A document printed on both sides of the sheet is read as openings, not as a stack of pages,
and the two halves of an opening are mirror images: the binding margin is on the right of a
verso and the left of a recto. `\geometry twoside:on` says so, and the engine reflects the
text block — body, running head and running foot together — on every even folio. Name the
horizontal margins `inner` and `outer` and they read the way the reader sees them:

```texish
\geometry paper:a5 inner:22mm outer:14mm top:18mm bottom:20mm
```

That gives every page 22mm against the spine and 14mm at the outer edge, whichever side it
falls on. Naming either margin turns two-sided printing on by itself, since neither means
anything otherwise; `twoside:off` alongside them switches it off again.

Two macros go with it. `\ifrecto{…}{…}` takes its first branch on a recto (an odd folio) and
its second on a verso, so a head or foot can put a folio at the outer corner of each page:

```texish
\def footline {\ifrecto{\hss\the\pageno}{\the\pageno\hss}}
```

`\cleardoublepage` ends the page and, if the next one would be a verso, ships a blank leaf so
what follows opens on a recto — the page a new chapter belongs on. The leaf it inserts carries
neither head nor folio, so it comes out genuinely blank. The `book` format opens every chapter
and part with it when the book is two-sided — which a book is unless it says
`\geometry twoside:off` — and takes the next page when it is not.

Both read `pageno`, the folio a page prints rather than a count of sheets, which is the parity
the margins are mirrored on too — so a front matter renumbered to restart at 1 keeps the
margins, the blank leaves and the printed folios all agreeing.

A running head can also name a different thing on each side of the opening, which is what the
second mark stream is for: `\mark` records the division and `\submark` the subdivision, read
back as `firstmark` and `firstsubmark`, or as `headmark` and `headsubmark` for the one in
force at the top of the page. The `book` format marks chapters with the one and sections with
the other, so a two-sided book names the chapter on the verso and, on the recto, the section
the page's top belongs to: the one a heading opens the page with, else the one running on from
the page before. A section starting further down heads the next recto, not this one.

## Books

`\use{book}` in place of `\use{document}` gives LaTeX's `book` class: chapters above the
sections, parts above the chapters, and the three matter divisions. `\frontmatter` numbers
pages in lowercase roman and leaves chapters unnumbered, `\mainmatter` restarts arabic folios
at 1 and numbers chapters, and `\backmatter` unnumbers them again while the folio runs on.
A chapter the front or back matter leaves unnumbered — a preface, the solutions — is still
listed in the contents, without a number, as in LaTeX; a `\chapter*` is never listed, wherever
it is (add one with `\tocentry{0}{}{Title}`, as for an unnumbered introduction in the main
matter). The bibliography, the glossary and the index each list themselves the same way.
`\thepage` is the folio exactly as printed, so every page reference — `\pageref`, the index,
the contents, a solution's page — reads roman for a page in the front matter, as its foot does.

A `\part{Title}` is a page of its own ("Part II" over the title), and it is a reference target like a chapter:
a `\label` written right after it makes `\ref` print the roman numeral (`II`), `\autoref` "Part II", `\nameref`
the title and `\pageref` the part page, forward or backward. `\contents` lists each part on its own line in bold, with
extra space above it, ahead of its chapters. `\part*{Title}` sets the title alone, with no number, no label and no contents entry.

**A book is two-sided by default**, as LaTeX's is: every part, chapter and matter division
opens on a recto, the folio sits in the outer corner, and the text block mirrors on versos.
A book that will be read on a screen or printed on one side says so:

```texish
\use{book}
\geometry twoside:off
```

The package turns two-sided printing on with `\geometry twoside:on`, and a `\geometry` that
names neither `twoside` nor an `inner` or `outer` margin leaves the setting alone — so a
book's own `\geometry paper:a5 margin:18mm` changes the page and keeps it two-sided.

A published book opens with up to four pages before its contents, and the package has a
command for each:

```texish
\title{The Book of Examples}
\author{A. N. Author}

\frontmatter
\halftitle
\maketitle
\copyrightpage{
Copyright © 2026 A. N. Author. All rights reserved.

ISBN 978-0-00-000000-0

First edition.
}
\dedication{For my parents}
\contents
```

- `\halftitle` sets the title alone, smaller than on the title page, on a recto of its own;
  its verso is left blank.
- `\maketitle` sets title, author and date on the next recto.
- `\copyrightpage{…}` is the title page's verso. Its paragraphs — the copyright line, the
  licence, the ISBN, the edition — are set small, flush left, and pushed to the foot.
- `\dedication{…}` is a recto of its own after the copyright page, its verso left blank so
  the contents also open on a recto (one-sided, simply the next page). The text is set
  centred, in italic at text size, a third of the way down; it may run to several lines or
  paragraphs, each line centred. `\def dedicationfont t {\smallcaps{\t}}` restyles it and
  `\set dedicationdrop {0.25}` moves it (the space above it, as a fraction of the text
  height; 0.33 by default).

None of the four carries a running head or a folio, though each counts as a page. Without a
copyright page the title's verso stays blank, because whatever follows — the contents, a
chapter, `\mainmatter` — opens on the next recto. A recto opening inserts at most one blank
leaf, so no arrangement of these pages leaves two blank pages in a row (print-on-demand
services reject a run of blanks mid-book). `\contents`, `\listoffigs` and `\listoftabs` open
like an unnumbered chapter in a book, as do the bibliography and the index.

A `\subtitle{…}` goes under the title on the title page, smaller; the half-title leaves it
out unless the book says `\set halftitlesubtitle {1}`.

### Covers

`\frontcover` makes one page that covers the whole trim, written before `\frontmatter`. It
has no margins, no running head and no folio, and it is outside the page numbering, so the
half-title after it is still page i. Its optional first argument paints the page in any
colour `\fill` accepts, and its body is a `\picture` the size of the page: shapes draw the
artwork, and `\at` places anything typeset — a title in any `\font` and `\textcolor`, an
`\includegraphics` image — at a point of its own. The origin is the trim's bottom-left
corner, y runs up, and `coverwidth` and `coverheight` are the trim's size in points:

```texish
\title{A Course in Computer Programming}
\subtitle{From Euclid to Actors, in Avin}
\author{Edward A. Maxedon}

\frontcover[#14213d]{
  \stroke{#e9c46a}\linewidth{2}
  \circle{\calc{coverwidth / 2} \calc{coverheight * 0.4} 90}
  \at {\calc{coverwidth / 2} \calc{coverheight * 0.78}}
      {\font lmroman 30 bold \textcolor{white}{\thetitle}}
  \at {\calc{coverwidth / 2} \calc{coverheight * 0.72}}
      {\font lmroman 16 italic \textcolor{white}{\thesubtitle}}
  \at {\calc{coverwidth / 2} \calc{coverheight * 0.1}}
      {\font lmroman 14 regular \textcolor{white}{\theauthor}}
}
\frontmatter
\halftitle
\maketitle
```

`\backcover` is the same page for the end of the book. Both are built on the engine's
`\shipout{…}`, which ships a box as a page of its own at the page's corner without advancing
the folio.

A printer wants a cover with a **bleed**: artwork running past the trim, to be cut off. Set
the cover in a file of its own whose paper is the trim plus the bleed on every side, and give
the bleed as the second argument — for a 7.5×9.25in book with a 0.125in bleed,
`\geometry paper:7.75x9.5` and `\frontcover[#14213d][0.125in]{…}`. The trim is then inset by
the bleed: the origin, `coverwidth` and `coverheight` are still the trim's, `coverbleed` is
the bleed, and the background and anything drawn below 0 or past the trim's size run out into
it. The same drawing in the book itself, with no bleed, lands on the trim unchanged.

### Epigraphs

`\epigraph{text}{source}`, written straight after a `\chapter`, sets an opening quotation:
the text in italic on a narrower measure at the right of the page, and the source under it,
flush right after an em dash.

```texish
\chapter{Euclid's Algorithm}
\epigraph{An algorithm must be seen to be believed.}{Donald E. Knuth}
```

`\set epigraphwidth {0.5}` changes the measure (a fraction of the text width, 0.55 by
default) and `\set epigraphskip {24}` the space after it (18pt). The text and the source are
set by two one-argument macros, `\def epigraphfont t {\italic{\t}}` and `\def
epigraphsourcefont s {\s}`; redefine either to restyle it.

The epigraph belongs to its heading: the paragraph after it opens flush left, as the first
paragraph after any heading does, whether or not a blank line comes between them, and no page
break falls between the heading, the epigraph and that paragraph.

### Exercises with solutions at the back

A textbook's exercises are theorem-style environments, and `\use{solutions}` lets each
one's solution be written right beside it in the chapter while it is printed at the back:

```texish
\use{book}
\use{theorem}
\use{solutions}
\newtheorem{exercise}{Exercise}[section]

\begin{exercise}
Write a function that reverses a list.
\end{exercise}
\begin{solution}
Fold from the left, consing each element onto the result:
\code[avin]{def reverse(xs) = xs.foldLeft(Nil)((acc, x) => x :: acc)}
It takes $O(n)$ time.
\end{solution}

…

\backmatter
\chapter{Solutions}
\printsolutions
```

The `solution` body is not set where it is written. It is read raw, exactly as typed, and
kept under the exercise's number — the theorem package's `\thmnumber`, so the same number
the exercise's head shows (`8.2.3` with `[section]` in a book); `\printsolutions`
sets every kept solution in order, each chapter's under a heading ("Chapter 8 · Lists") and
each solution run in after **Exercise 8.2.3** (page 141), the page its exercise is on.
Because the body is read again as input when it is printed, a solution can hold anything a
chapter can — paragraphs, lists, math, and code listings, whose `\code{…}` and
`\begin{code}` bodies are raw reads of their own. It is read as if from the file it was
written in, so a solution in an `\include`d chapter can name a listing relative to that
chapter — `\codefile{../code/ch08/reverse.avin}`, `\verbatimfile{reverse.out}` — just as the
chapter's own text does, wherever `\printsolutions` is. An exercise without a solution has
none printed.

A note at the exercise pointing to its solution's page is off by default — when every
exercise has a solution, the reader knows where to look and a note under each is clutter.
`\global\set solutionmarkers {1}` turns it on; the note "(Solution on page 312.)" is set
where the `solution` is written. Write the solution inside the exercise, at the end of its
text, for the note to run on from the exercise's last line; written after the exercise, the
note is a line of its own below it, and no page break falls between the exercise's last line
and the note — a page that cannot hold both breaks earlier.

The look is in three macros to redefine: `\solutionformat{number}{label}` begins a solution
(`\pageref{\label}` is its exercise's page), `\solutionsgroupformat{name}{number}{title}`
heads a chapter's solutions, and `\solutionmarker{label}` is the note at the exercise. The
number a solution is filed under is `\solutionexercisenumber` (by default `\thmnumber`).
Each solution is labelled
`solex<n>` at the exercise and `solans<n>` where it is printed, so the references resolve
over passes like any `\pageref`.

The package is built on two general commands: `\newrawenvironment name {code}`, whose
`\begin{name}` reads its body raw into `rawbody` (and the directory of the file it was
written in into `rawdir`) and runs `code`, and `\scantokens dir:D {text}`, which reads a text
again as input — with `dir:`, as if from a file in directory `D`.

See [figures and images](/guide/figures-and-images/) for `\figure`, `\caption`, and
centering, and [text and markup](/guide/text-and-markup/) for emphasis, code, colour, and
links.
