---
title: "Vector Graphics"
weight: 7
---

`\picture` opens a drawing that flows in the text like any other box, so a diagram sits
beside prose and prints through the same backend as the page. Inside it, coordinates are
**y-up** (the PostScript/TikZ convention); a bare number is a point, and unit suffixes (`in`,
`mm`, `pt`, `em`) are honoured. Shapes draw immediately in the current graphics state, which
`\group` saves and restores.

```texish
\centerline{\picture {
  \fill{lightsteelblue} \stroke{steelblue} \linewidth{1.5pt}
  \rect{0.2in 0.2in 1in 1in}
  \circle{2in 0.9in 0.5in}
  \nofill \stroke{firebrick} \linetype{dashed}
  \line{0.2in 0.1in 2.6in 0.1in}
  \at anchor:south {1.4in 1.6in}{$y = x^2$}
}}
```

## The picture is the size of its drawing

Leave out `width:` and `height:` — that is the recommended form. The picture's box is then
exactly the bounding box of its ink, and the drawing is moved so that its left and bottom
edges sit on the box's. Draw in whatever coordinates are convenient; `\centerline{\picture
{…}}` centres what is drawn, and nothing has to be measured by hand. The ink is everything that
marks the page:

- shapes and paths, with half the line width of a stroke, its caps and miter or round joins,
  and Bézier curves measured at their true extremes (not their control points);
- arrowheads;
- text placed with `\at` or `\glyph` (and so every node label and edge label a package
  draws), by the glyphs' own extent: the side bearings beside the first and last letters are
  not counted;
- all of it after `\rotate`, `\scale` and `\translate`, and cut down by any `\clip`.

Named coordinates and anything drawn with neither a stroke nor a fill are not ink. A picture
that draws nothing is an empty box. `padding:<dim>` adds that much space on every side of the
ink (`\picture padding:4pt {…}`), and `width:auto` / `height:auto` say "from the ink"
explicitly.

**Giving a size.** `width:` and `height:` fix the box, and then the coordinates are yours: the
box's bottom-left corner is `(0, 0)`, and the box is the size you said whatever is drawn. Ink
that reaches more than half a point outside it is reported, once per picture, with the
picture's source lines, the sides it spills past and by how much — the sign of a figure that
will sit off-centre. **Give one and not the other** and each axis follows its own rule: the
given one keeps your coordinates and its size (and is checked for spills), the other is sized
to the ink, so `\picture width:\hsize {…}` is a full-measure picture exactly as tall as its
drawing.

The pen a picture starts with is 1pt wide, with butt caps and miter joins, on every output.

## The vocabulary

- **State** (saved by `\group`): `\stroke{color}` / `\nostroke`, `\fill{color}` /
  `\nofill`, `\opacity{v}` (or `\fillopacity{v}` / `\strokeopacity{v}`, a `0`–`1`
  multiplier on the paint's alpha, so translucent shapes show through one another),
  `\linewidth{d}`, `\linecap{butt|round|square}`,
  `\linejoin{miter|round|bevel}`, `\dash{on off …}`, and
  `\linetype{solid|dashed|dotted|dashdot}`.
- **Transforms**: `\translate{dx dy}`, `\scale{sx sy}`, `\rotate{degrees}`.
- **Shapes**: `\line`, `\rect`, `\circle`, `\ellipse`, `\polygon`, `\polyline`, `\arc`,
  `\arcn`.
- **Freeform paths**: `\path{ \moveto{x y} \lineto{x y} \curveto{c1x c1y c2x c2y x y}
  \close }`.
- **Grouping and clipping**: `\group{ … }`, `\clip{ <shapes and path segments> }`, and
  `\fillrule{nonzero|evenodd}` for which regions of an overlapping path are filled or clipped.
- **Placement**: `\at anchor:… {x y}{content}` drops fully typeset text or math at a
  coordinate (it stays upright over the y-flip), and `\glyph anchor:… {x y}{codepoint}`
  places a single marker glyph. Anchors are `center`, `north`/`south`/`east`/`west`, the
  four corners, and `baseline`.

## Computed coordinates

Coordinates may be computed, not just literal — a bare variable `\x` is its value and
arithmetic like `\*{\x}{14}` works — so a plot, a chart, or a chemical diagram is just a
path built in a `\for` loop. See the picture section of `scripts/texish-demo.script` in the
repository for a worked demo: shapes, a Bézier wave, a *y = x²* line graph, a bar chart, and a
benzene ring.
