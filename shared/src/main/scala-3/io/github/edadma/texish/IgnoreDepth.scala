package io.github.edadma.texish

/** TeX's `\prevdepth = -1000pt` (the `ignore_depth` sentinel) as an item: contributed to a vertical list, it
  * suppresses the interline glue before the next box, which then sits directly under whatever precedes it. It is
  * never stored — the vertical list records it as state when it arrives — so it cannot change the depth of the box
  * that encloses the list. It travels as an item rather than as a call so that one made inside `\noalign` reaches the
  * list the table's rows go to. `\nointerlineskip` contributes one.
  */
class IgnoreDepth extends ControlBox:
  val isSpace: Boolean = false
