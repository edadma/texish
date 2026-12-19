# Picture combinators: a proposal for the rewrite's picture model

Proposed 2026-12-19, for the texish rewrite (not the Scala engine, which stays the reference).
The ideas come from the picture language of *Structure and Interpretation of Computer Programs*
(§2.2.4, after Peter Henderson's "Functional Geometry", 1982).

Today `\picture` is PostScript-shaped: a graphics state, `\translate`/`\scale`/`\rotate`, and shapes
painted immediately. Its strength is that a picture's box is exactly the bounding box of its ink.
The proposal builds on that.

## 1. Frames: a general affine map

A frame is an origin and two edge vectors; it maps the unit square onto a parallelogram. Today there
is no way to shear or skew.

- `\transform{a b c d e f}` — concatenate a raw affine matrix.
- `\frame{ox oy  e1x e1y  e2x e2y}{body}` — draw `body` with the unit square mapped onto the frame.

Both are cheap in a Cairo backend (`cairo_transform`). Ink measurement must follow the full matrix.

## 2. Fit to a frame

A painter fills whatever frame it is given. texish already knows a drawing's ink box, so "scale and
move this drawing so its ink box fills that frame" needs no new measurement:

- `\fit{w h}{body}` (keep aspect: `\fit aspect:keep {w h}{body}`), and `\frame fit:true …`.

Today the scale factors are computed by hand.

## 3. Combinators that return pictures (the closure property)

Combining two pictures gives a picture, so figures compose and can be reused at any size:

- `\beside ratio:0.5 {p1}{p2}`, `\below ratio:0.5 {p1}{p2}`
- `\fliphoriz{p}`, `\flipvert{p}`, `\rotate90{p}`

With 1 and 2 in the engine, these can be a small macro library rather than primitives. Diagrams,
chemistry and chess boards are the first users.

## 4. Named, recursive painters

A painter defined once with parameters and used recursively: SICP's `right-split`, `corner-split`,
`square-limit`. This is mostly a probe of what the macro language already does (recursion depth,
passing a picture as an argument). Gaps found become language items.

## Order

1 and 2 are the engine gains and should be in the rewrite's drawing interface from the start.
3 follows as a package. 4 is a probe.
