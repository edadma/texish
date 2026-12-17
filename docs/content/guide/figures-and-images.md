---
title: "Figures and Images"
weight: 6
---

## Placing an image

`\includegraphics` places a raster image — PNG or JPEG — at its natural size, or sized by
an optional `key=value` list:

```texish
\includegraphics{frog.jpg}
\includegraphics[width=200pt]{frog.jpg}
\includegraphics[width=0.4\linewidth]{diagram.png}
\includegraphics[scale=0.5]{photo.jpg}
\includegraphics[width=120pt,height=80pt]{logo.png}
```

- `width` and `height` are lengths — a dimension like `200pt`, `5cm`, `0.5in`, or a factor
  times `\linewidth` / `\textwidth` (the current line width).
- Giving only one of `width` or `height` scales the other to preserve the aspect ratio.
- `scale` multiplies the natural size; with no options the image keeps its pixel size.

A relative path is resolved against the directory of the document being rendered, so
`frog.jpg` finds the image beside the source file.

## Centering

`\centerline` centers a single line — the simplest way to center an image:

```texish
\centerline{\includegraphics[width=0.4\linewidth]{frog.jpg}}
```

`\centering` switches the rest of the current group to centered lines (so a wrapped
paragraph or a multi-line block centers); use it inside a group or a figure body so it
reverts at the close. `\leftline` and `\rightline` are the flush-left and flush-right
counterparts of `\centerline`.

## Figures and tables with captions

`\figure` and `\table` detach their body to a page edge and number it on its own counter; a
`\caption` written inside reads "Figure 1: …" or "Table 1: …".

```texish
\figure[h]{
  \centerline{\includegraphics[width=0.35\linewidth]{frog.jpg}}
  \vskip 6pt
  \centerline{\caption{A frog, scaled to a third of the text width.}}
}
```

An optional placement specifier — `[h]` here, `[t]` top, `[b]` bottom — follows the
command. `[h]` keeps the float in place if it fits; the default is top. A float kept here is held off the text
above and below it by `intextsep`.

The same figure written the LaTeX way, with `\centering` and the caption straight after the
picture:

```texish
\figure[h]{
  \centering
  \includegraphics[width=0.35\linewidth]{frog.jpg}
  \caption{A frog, scaled to a third of the text width.}
}
```

A float's body has no paragraph indent, and `\includegraphics` is horizontal material, as in
LaTeX: between paragraphs it opens one, which `\centering` centres. A `\caption` is a block
of its own, `abovecaptionskip` (10pt) below what comes before it, so it always sits beneath the
picture, never beside it. It is laid out as LaTeX lays one out: centred when it fits on one line,
with or without `\centering`, and a justified paragraph from the margin when it is longer — not a
stack of centred, ragged lines. "Figure 1.2" is tied, so the number never starts a line alone.
`\makecaption{text}` is the macro that does this, for a document that wants another layout.

**Numbering.** With the `book` format, floats number within the chapter: "Figure 2.3". A float
in an unnumbered chapter — `\chapter*{Introduction}`, or any chapter of the front or back matter
— has no chapter number to prefix, so it numbers plainly, "Table 1", "Table 2", restarting in
each such chapter just as the numbered chapters restart. A float before the first chapter numbers
plainly too.

## Tabular material

`\tabular` sets a table from a column spec (`l`/`c`/`r` for alignment, `|` for a vertical
rule); rows are separated by `\\` and a horizontal rule by `\hline`:

```texish
\tabular{|l|c|r|}{
  \hline
  Item & Qty & Price \\
  \hline
  Widget & 3 & 1.50 \\
  Gadget & 1 & 9.99 \\
  \hline
}
```

Each cell is a group, as in TeX: a `\bfseries` in one cell sets only that cell. A `|` rule runs the
full height and depth of its row, however tall the row's tallest cell.

As in LaTeX, a `\tabular` is a single box set in a line: between paragraphs it opens one (put
`\centering` before it in a float to centre it), and in running text it sits centred on the math
axis (`\tabular pos:t {…}{…}` hangs it from its first row, `pos:b` stands it on its last). Each
column is padded by `tabcolsep` (6pt) on both sides, a `|` rule standing between the paddings of
two columns, and every row is at least a strut tall with no glue between rows, so the rows are
evenly spaced and vertical rules meet from row to row. `\set tabcolsep {4pt}` tightens a wide
table.

A textbook table usually looks best in the **booktabs** style — no vertical rules, a heavy rule
above and below, a light one under the header, each with a little space around it:

```texish
\table[htb]{
  \centering
  \tabular{l r l}{
    \toprule
    \bold{Language} & \bold{Year} & \bold{Runs as} \\
    \midrule
    C & 1972 & machine code \\
    Scheme & 1975 & interpreted or compiled \\
    \bottomrule
  }
  \caption{Three languages.}
}
```
