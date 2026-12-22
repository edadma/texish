---
title: "Barcodes"
weight: 13.5
---

Two two-dimensional symbologies, each in its own package: **QR Code** and **Data Matrix** — and the
[barcode on the back of a book](#the-isbn-barcode-of-a-book), in the package `isbn`. All of them draw
the symbol as vector rectangles over the
[graphics](/guide/graphics/) layer, so it stays crisp at every size and in every backend — there is
no raster image anywhere in them.

```texish
\use{qrcode}
\use{datamatrix}

\qrcode{https://example.com}
\datamatrix{PARCEL-4471}
```

**The data of these two is read verbatim.** A URL's `//` is not a comment, and `%`, `~` and `#` reach the encoder
as themselves. That is also the one restriction: a verbatim argument has to be written at the call,
so the payload cannot arrive through another macro.

## Which one

A QR code is what a phone camera expects and what a member of the public will recognise, and it
carries a chosen level of error correction — up to about a third of the symbol can be damaged and
it still reads. A Data Matrix packs the same payload into rather less area and needs a smaller quiet
zone, which is why it is the symbology of shipping labels and of parts marked directly. Choose the
QR code for something a person will scan, the Data Matrix for something a machine will.

## Options

Both take one optional `[key:value …]` bracket, and every option has a document variable behind it
that sets the default for every later call — so a document that wants all its symbols in one size
sets it once.

```texish
\qrcode[ecc:h cell:4pt dark:navy]{HELLO}

\set qrcell {4pt}
\qrcode{one}  \qrcode{another}
```

| Option | QR variable | Data Matrix variable | Effect |
|---|---|---|---|
| `cell` | `qrcell` | `dmcell` | the side of one module, in any length `\calc` understands (default `3pt`) |
| `quiet` | `qrquiet` | `dmquiet` | the light border, in modules — 4 for QR, 1 for Data Matrix, which is what each standard requires |
| `dark` | `qrdark` | `dmdark` | the module colour; the pen colour in force by default, so a symbol follows the document into a dark scheme |
| `light` | `qrlight` | `dmlight` | the background; `light:none` leaves the page showing through |
| `ecc` | `qrecc` | — | `l`, `m`, `q` or `h` (default `q`). Data Matrix has none: ECC200 fixes the protection by symbol size |

The error-correction level is **raised automatically** to the strongest one the chosen symbol size
still holds, so a short payload asking for `ecc:l` generally gets `ecc:h` at no cost in size.

## How much fits

Both grow through the sizes their standards define, and pick the smallest that holds the payload.
Digits are cheapest in either — a QR code packs three digits into ten bits, a Data Matrix two digits
into one codeword — and upper-case letters and a few punctuation marks are cheaper than lower case
in a QR code, because they have a mode of their own.

A payload too long to encode is **reported on the diagnostic channel and nothing is drawn**, rather
than a truncated symbol being produced. The Data Matrix package builds the square symbols from
10×10 up to 48×48, which is 174 codewords; the rectangular symbols are not built.

## Getting the value without drawing it

`\qrmatrix` and `\dmxmatrix` encode without drawing, leaving the symbol in `qrmatrixvalue` and
`dmxmatrixvalue` as a sequence of rows, each a string of `.` and `#`. That is what the packages' own
tests read, and it is there for a document that wants to draw the modules some other way.

## The ISBN barcode of a book

`\isbn` sets the symbol a bookshop scans: an EAN-13 barcode with the ISBN over it and the thirteen
digits under it.

```texish
\use{isbn}

\isbn{978-1-4028-9462-6}
\isbn[scale:0.8 addon:90000]{978-1-4028-9462-6}
```

Write the number as it is to be printed, with its hyphens. The last digit is a check digit, worked
out from the other twelve. A number whose check digit is wrong **stops the document** and says what
the digit should be, rather than drawing a barcode for some other book. Leave the last digit off and
it is worked out and printed for you.

| Option | Variable | Effect |
|---|---|---|
| `scale` | `isbnscale` | the magnification. At 1, the default, the symbol is 37.3mm wide with its quiet zones and its bars are 22.85mm long; the standard allows 0.8 to 2 |
| `height` | `isbnheight` | the length of the bars, for a symbol shorter than the standard's |
| `addon` | `isbnaddon` | five digits for the small symbol at the right, which carries the price in the book trade: `90000` for no price, `51995` for US$19.95 |
| `dark` `light` | `isbndark` `isbnlight` | the colours, black on white whatever the pen colour. Scanners read in red light, so red, orange or brown bars do not scan, nor do pale ones on a dark ground |

The symbol is a box that includes the light margins a scanner needs, so on a
[cover](/guide/document-format/#covers) it can sit straight on the artwork:

```texish
\backcover[#14213d]{
  \at anchor:southeast {\calc{coverwidth - 36} 36}{\isbn[addon:90000]{978-1-4028-9462-6}}
}
```

`\ean{5901234123457}` draws the same symbol for any EAN-13 number, with nothing over it. A number
that begins with 0 has to be written at the call or come from a `\def`: `\set` stores a number, and a
number has no leading zero.

## They are written in texish

No encoder is built into the engine. The mode selection, the Reed–Solomon check codewords over
GF(256), the placement walks and — for the QR code — the eight-way mask search scored by four
penalty rules are all `\calc`, `\for` and `\put` over sequences, in
[the document language](/guide/programming/). The two-dimensional ones load a third package, `barcode`, which holds what
they share: the payload as bytes, and the field arithmetic.

That is worth knowing for one practical reason. **Encoding is real computation, and a large QR code
is not instant** — a version-4 symbol takes a few seconds in the command-line binary, where a small
one takes about one. A document with a page of symbols will notice; a document with one will not. A
Data Matrix is far quicker, since it has no mask search.
