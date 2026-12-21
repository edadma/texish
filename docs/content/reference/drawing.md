---
title: "Drawing Primitives"
weight: 4
---

`\picture {…}` opens a vector-graphics drawing and adds it to the current list as a box exactly
the size of its ink — the bounding box of every stroke (with half its line width, caps, joins),
fill, arrowhead and placed text, after transforms and clipping; named coordinates and unpainted
paths do not count. The drawing is shifted so its ink's left and bottom edges sit on the box's,
so `\centerline{\picture {…}}` centres what is drawn. **This is the recommended form.** Inside it
the primitives below draw shapes, paths, and text in y-up coordinates, in points unless a unit is
given. State (colour, line style, transform) is scoped — `\group` and the drawing's own braces
save and restore it. The pen starts 1pt wide with butt caps and miter joins. See the [graphics
guide](/guide/graphics/) for a tutorial.

| Option | Effect |
|--------|--------|
| `width:<dim>` `height:<dim>` | fix the box's size; on that axis the coordinates are the document's, origin at the box's bottom-left corner. Ink more than 0.5pt outside a fixed size is reported once per picture, naming the sides and the distance. Each axis is independent: give one, and the other is sized to the ink |
| `width:auto` `height:auto` | size that axis to the ink — the same as leaving the option out |
| `padding:<dim>` | space added on each side of the ink, on the axes sized to it (default 0) |

Options are written bare, as `name:value` before the arguments (`\at anchor:center {x y}{…}`), never
in square brackets; a bracketed option after a drawing command is an error.

## Coordinates and points

| Command | Effect |
|---------|--------|
| `\point{coord}` | evaluate a coordinate to a first-class point value |
| `\coordinate{name}{coord}` | name a point for later reference as `(name)`; the name is apart from commands and variables, so a point named `in` leaves `\in` alone; local to its group like `\set`, and `\global\coordinate` outlives it |
| `\xof{coord}` `\yof{coord}` | the x / y component of a coordinate, as a number |
| `\padd{a}{b}` `\psub{a}{b}` | vector sum `a + b` / vector from `b` to `a` |
| `\pmid{a}{b}` `\pdist{a}{b}` | midpoint of / distance between two points |
| `\pscale{p}{factor}` | scale a point by a scalar |
| `\pperp{p}` `\pnormalize{p}` | quarter-turn counter-clockwise / unit vector |

## Strokes, fills, and opacity

| Command | Effect |
|---------|--------|
| `\stroke{color}` `\fill{color}` | set the stroke / fill colour |
| `\nostroke` `\nofill` | disable the stroke / fill |
| (neither given) | until `\stroke` or `\nostroke` is given, a shape with no fill is stroked in the pen colour where the picture sits (black by default), as TikZ's `\draw` is — never drawn as nothing |
| `\opacity{v}` | set fill and stroke opacity together (0–1) |
| `\fillopacity{v}` `\strokeopacity{v}` | set fill / stroke opacity individually |

## Line style

| Command | Effect |
|---------|--------|
| `\linewidth{d}` | set the line width |
| `\linecap{butt\|round\|square}` | set the line-end cap |
| `\linejoin{miter\|round\|bevel}` | set the corner join |
| `\dash{pattern}` | set an explicit dash pattern |
| `\linetype{solid\|dashed\|dotted\|dashdot}` | set a named line style |

## Shapes

| Command | Effect |
|---------|--------|
| `\line{x1 y1 x2 y2}` | a straight line between two points |
| `\rect{x y width height}` | a rectangle |
| `\circle{x y radius}` | a circle |
| `\ellipse{x y rx ry}` | an axis-aligned ellipse |
| `\polygon{x1 y1 x2 y2 …}` | a closed polygon |
| `\polyline{x1 y1 x2 y2 …}` | an open polyline |
| `\arc{x y radius start end}` | an arc, counter-clockwise (degrees) |
| `\arcn{x y radius start end}` | an arc, clockwise |

## Paths

`\path` builds an arbitrary outline from move/line/curve segments; the segment commands are valid
only inside its body.

| Command | Effect |
|---------|--------|
| `\path arrow:… {body}` | build a path from the segment commands in `body` |
| `\moveto{x y}` | start a new subpath at a point |
| `\lineto{x y}` | straight segment to a point |
| `\curveto{x1 y1 x2 y2 x3 y3}` | cubic Bézier through two controls to an end point |
| `\close` | close the current subpath |

## Transforms, grouping, and clipping

| Command | Effect |
|---------|--------|
| `\translate{x y}` `\scale{x y}` `\rotate{deg}` | transform the coordinate system |
| `\group{body}` | save the graphics state, draw the body, restore it |
| `\clip{body}` | intersect the clip region with the outline the body builds |
| `\fillrule{nonzero\|evenodd}` | the rule fills and clips use to decide what is inside a path (default `nonzero`); restored at the end of a `\group` |

The body of `\clip` takes shapes (`\rect`, `\circle`, `\ellipse`, `\polygon`, `\polyline`, `\line`,
`\arc`, `\arcn`), `\path`, the segment commands, and transforms. Shapes there add their outline to
the clip and paint nothing; several shapes in one body make one clip path, so the clip is their
union (under the fill rule). Commands that paint something other than an outline — `\at`,
`\glyph`, `\fontglyph`, `\arrow`, `\arrowhead`, and `\path arrow:` — are an error inside `\clip`,
because a clip has no ink to give them and silently dropping them would hide a misplaced label.

## Fill rules

Under `nonzero` (the default) a point is inside a path if the path winds around it at all, so an
inner contour drawn in the same direction as the outer one is filled solid, and only an opposite
one is a hole. Under `evenodd` a point is inside if a ray from it crosses the path an odd number
of times, so every second nested contour is a hole whichever way it is drawn, and the middle of a
self-intersecting star is empty. The rule governs `\clip` as well as fills, on every output (PDF,
images, SVG).

```
\picture {
  \nostroke \fill{black}
  \path{\moveto{0 0} \lineto{100 0} \lineto{100 100} \lineto{0 100} \close
        \moveto{25 25} \lineto{25 75} \lineto{75 75} \lineto{75 25} \close}
  \fillrule{evenodd}
  \path{\moveto{120 0} \lineto{220 0} \lineto{220 100} \lineto{120 100} \close
        \moveto{145 25} \lineto{195 25} \lineto{195 75} \lineto{145 75} \close}
}
```

The left square's hole is drawn in the opposite direction, so it is a hole under either rule. The
right square's hole is drawn in the same direction, so it is a hole only because of `evenodd`.

## Text and glyphs

| Command | Effect |
|---------|--------|
| `\at anchor:center {x y}{content}` | place typeset content at a coordinate |
| `\glyph anchor:baseline {x y}{codepoint}` | place one glyph of the current font by codepoint |
| `\fontglyph anchor:baseline {x y}{face}{size}{cp}` | place a glyph from a named typeface at a size |
| `\glyphwidth{face}{size}{cp}` | the inked width of a glyph, in points, as a number for `\set` / `\calc` |
| `\glyphheight{face}{size}{cp}` | how far a glyph's ink rises above its baseline, in points |
| `\glyphdepth{face}{size}{cp}` | how far a glyph's ink descends below its baseline, in points |

## Arrows

| Command | Effect |
|---------|--------|
| `\arrow head:stealth size:7 heads:end {x1 y1 x2 y2}` | a shaft with an arrowhead, shortened at the head end |
| `\arrowhead head:stealth size:7 {x1 y1 x2 y2}` | just an arrowhead at the second point, pointing away from the first |
