---
title: "Timing Diagrams"
weight: 9
---

The `timing` package draws digital timing diagrams — the bus-cycle figures of a processor manual or
a hardware data sheet — in the manner of WaveDrom and LaTeX's tikz-timing. It is the companion of
the [`plot`](/guide/plotting/) package, whose `\stepplot` draws a single one-bit line: here a whole
stack of named signals shares one time axis. Load it with:

```texish
\use{timing}
```

A diagram is drawn by `\timing`, whose body declares the signals from top to bottom, each with its
waveform written as a short string of letters:

```texish
\timingparam{AS}{30}
\timing{
  \states{T1 T2 T3 T4}
  \guides{1 3}
  \clock{CLK}{4}
  \bus[A]{A1–A23}{x==.x}{{ADDR} ADDR}
  \signal{/AS}{hl.h}
  \bus[D]{D0–D15}{z.=z}{{DATA IN}}
  \timearrow{A 1}{AS 1.5}{\tname{AS}}
}
```

Like `plot`, the package is written entirely in the document language over the
[vector-graphics layer](/guide/graphics/); the result is an ordinary box that flows in the text, so
a diagram can sit in a figure float or between paragraphs.

## Signals

| Command | Effect |
|---|---|
| `\signal[key]{label}{wave}` | a signal: its label at the left, its waveform on the time axis |
| `\bus[key]{label}{wave}{values}` | a signal whose `=` letters hold the values, in order |
| `\clock[key]{label}{cycles}` | a clock running that many whole periods, rising first |

Signals stack downward in the order they are written. A label that begins with a slash is
**active low**: `\signal{/AS}{…}` is drawn as AS with a bar over it. The label is also how the
signal is referred to (without the slash), so a label that is more than plain text takes a key in
brackets: `\signal[RW]{R/\overline{W}}{…}`. Two signals may not share a name.

A bus's values are a list in the usual way — words separated by spaces, braces around a value that
holds spaces: `{ADDRESS {DATA IN} \$FF}` is three values. A value letter with no value left draws
an empty hexagon; a value too wide for its hexagon is clipped to it.

## Wave letters

Each letter takes one **step**, `timingstep` clock periods long — a whole period by default; set it
to `0.5` for half-period resolution, as the eight half-period states of an asynchronous bus cycle
need.

| Letter | Meaning |
|---|---|
| `h` `1` | high |
| `l` `0` | low |
| `p` | one clock cycle, rising first (high for half the step, then low) |
| `n` | one clock cycle, falling first |
| `z` | high impedance — a line at mid level |
| `x` | don't care / invalid — a band hatched between the levels (or shaded, see below) |
| `=` | a bus value: a hexagon holding the next value |
| `2`–`9` | a bus value as `=`, its hexagon tinted |
| `.` | the previous state goes on for another step (after `p` or `n`, another cycle) |
| `\|` | as `.`, with a break mark across the row — time cut out of the drawing |

Spaces in a wave are ignored, so a long one can be grouped for reading (`h.l. ...h`); any other
letter is an error that names the letter and the signal. Successive steps of one level are one
line with no edge between them; successive bus values meet in an X-shaped crossover; a level
running into a bus value slants to the hexagon's point.

Every edge is a slope `timingslope` points wide **centred on its time**, so an edge at time *t*
crosses mid level exactly at *t* — which is where guides and timing arrows put it.

The clock shorthand always runs in whole periods, whatever the step, so `\clock{CLK}{5}` is five
cycles in a half-period diagram too.

## Guides, states and timing arrows

| Command | Effect |
|---|---|
| `\guides{t t …}` | dashed vertical lines through every row at those times, drawn under the waveforms |
| `\states[start][width]{S0 S1 …}` | names along the top, the first centred on the span from `start` (default 0) to `start + width` (default 1), each after it one `width` on |
| `\timearrow[row][shift]{KEY t}{KEY t}{label}` | a double-headed arrow between an edge at time *t* on one signal and an edge on another (or the same) |

Times are in clock periods from the start of the diagram, and may be fractions (`2.5`). A timing
arrow runs through the gap below the lower of its two signals, or below the signal named by `row`,
raised by `shift` points; a dotted line carries each edge down to it. The label sits on the arrow,
or to its right when the arrow is too short to hold it; an arrow too short for its heads is drawn
as two arrows pointing in from outside. An arrow may come before the signals it names.

```texish
\set timingstep {0.5}
\timing{
  \states[0][0.5]{S0 S1 S2 S3 S4 S5 S6 S7}
  \clock{CLK}{4}
  \signal{/AS}{h.l....h}
  \bus[D]{D0–D15}{z.....=.}{DATA}
  \timearrow[D]{D 3}{AS 3.5}{\tname{DS}}
}
```

## Parameters: every figure defined once

A data sheet keeps its AC characteristics in one table, and its diagrams must agree with it. So a
timing figure is defined once, by name, and set wherever it is needed — in a timing arrow, in a
table, in the running text:

| Command | Effect |
|---|---|
| `\timingparam{name}{value}` | define a parameter |
| `\tname{name}` | its symbol: *t* with the name as a subscript |
| `\tval{name}` | its value, followed by `timingunit` (`ns` by default) |
| `\tparam{name}` | both: *t*<sub>name</sub> = value unit |

Keep the definitions in a file of their own and `\include` it, and changing a value there changes
every diagram and table that shows it. Using a parameter that was never defined is an error that
names it.

```texish
\timingparam{AS}{30}
\timingparam{DH}{10}
… \timearrow{A 0.5}{AS 1}{\tparam{AS}} …
The data is held for \tval{DH} after \overline{DS} rises.
```

## Configuration

Set these with `\set` after `\use{timing}`; sizes are in points.

| Variable | Default | Meaning |
|---|---|---|
| `timingperiod` | 32 | the width of one clock period |
| `timingstep` | 1 | clock periods per wave letter |
| `timingrowh` | 12 | the height of a waveform, low level to high level |
| `timingrowgap` | 14 | the space below each row, where its timing arrows run |
| `timingslope` | 3 | the horizontal run of an edge (the rise and fall time) |
| `timinglabelw` | 0 | the label column's width; 0 = the widest label (fix it to line several diagrams up) |
| `timingpad` | 6 | padding around the label column and at the right |
| `timingstateh` | 12 | the band along the top that `\states` uses |
| `timinglinewidth` | 0.8 | the waveform line width |
| `timingcolor` | black | the waveform colour |
| `timingguidecolor` / `timingarrowcolor` | gray / black | guides and timing arrows |
| `timingbusfill` | white | the fill of a plain `=` value |
| `timingxstyle` | hatch | `hatch` or `shade` for an `x` region |
| `timinghatchcolor` / `timinghatchgap` | gray / 3 | the hatch lines and their spacing |
| `timingshade` | gainsboro | the fill of an `x` region when shaded |
| `timinglabelsize` / `timingvaluesize` / `timingarrowsize` / `timingstatesize` | 8 / 7 / 7 / 7 | type sizes |
| `timingunit` | ns | the unit `\tval` writes |

The tints of the letters `2`–`9` are the map `timingFill` (`\global\mapset timingFill {2} {wheat}`).

**The faces follow the document.** Each kind of text is set under a declaration that is a macro
you can redefine: `timinglabelfont` and `timingvaluefont` (signal names and bus values, `\ttfamily`
by default — the document's typewriter, which `\ttdefault` chooses), `timingarrowfont` and
`timingstatefont` (empty — the body face). So `\def timinglabelfont {\sffamily}` sets the signal
names in the document's sans.

## How it works

`\timing` runs its body three times. The first run only measures — into a box that is thrown
away — counting the rows, finding the widest label and the latest time, and recording the guides
and states. The picture is then opened at the size that measured; the guides and states are drawn
first, so they lie under everything; the second run draws the signals and the third the timing
arrows, which is why an arrow may name a signal declared after it. A wave is read into runs —
stretches of one state with a start and end time — and each run is drawn knowing its neighbours,
which is what decides whether its end is an edge, a slant to a hexagon's point, or square.
