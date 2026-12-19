package io.github.edadma.texish

/** A mark, as in TeX: an invisible labelled point in the vertical list. When a page ships, the page builder records
  * which marks landed on it — the topmark/firstmark/botmark variables — so shipout-time material like a running
  * header can show, say, the range of reference points the page covers — and headmark, the mark in force at the
  * page's top (the one a heading opening the page sets, else topmark), which is what a running head names. A mark issued inside a paragraph migrates
  * out to the vertical list after its line. Unlike glue and penalties, a mark is not discardable: one sitting at the
  * top of a new page survives the break and becomes that page's first mark. It does not, however, decide whether the
  * glue after it is a legal breakpoint: the breakers look through it to the material before it (see [[Breakpoint]]),
  * so a mark between a `\nobreak`'s space and the next can never reopen a break there.
  *
  * There are two independent streams, so a two-sided running head can name a division on one side of the opening
  * and a subdivision on the other — LaTeX's `\leftmark`/`\rightmark` pair, and the reason it has one. `sub` picks
  * the second: `\mark` writes the first stream (topmark/firstmark/botmark), `\submark` the second
  * (topsubmark/firstsubmark/botsubmark). The streams are tracked separately and neither disturbs the other; a
  * chapter that wants the section name cleared under it issues an empty `\submark` of its own.
  */
class MarkBox(val text: String, val sub: Boolean = false) extends MigratingBox:
  val isSpace: Boolean = false

  override def toString: String = s"MarkBox($text${if sub then ", sub" else ""})"
