package io.github.edadma.texish

/** TeX's space factor (TeXbook ch. 12), which decides whether a typed space after a character is an ordinary interword
  * space or a wider sentence space (`xspaceskip`).
  *
  * Each character has a space-factor code. An uppercase letter's is 999; `.`, `?` and `!` are 3000, `:` 2000, `;`
  * 1500, `,` 1250; closing quotes, parentheses and brackets are 0, which leaves the factor as it was, so `end.)` is
  * still the end of a sentence; everything else is 1000. Setting a character makes its code the current factor —
  * except that a code above 1000 straight after a factor below 1000 gives exactly 1000. That last clause is the whole
  * point of 999: a period after a capital (`Edward A. Maxedon`, `J. R. R. Tolkien`, `U.S.A. is`) leaves an ordinary
  * space, because a capital before a period is almost always an initial or an acronym, not the end of a sentence.
  *
  * A space is a sentence space where the factor is 1500 or more (texish's long-standing set: `.!?:;`).
  * [[SpaceFactorReset]] — `\@` — sets the factor to 1000, so `written in C\@. Then` ends its sentence after a capital.
  * `\frenchspacing` (the `frenchspacing` parameter nonzero) turns sentence spaces off altogether.
  */
object SpaceFactor:
  val Uppercase = 999
  val Normal    = 1000

  /** The factor at which a space becomes a sentence space. */
  val Sentence = 1500

  def code(c: Char): Int =
    c match
      case '.' | '?' | '!'                                  => 3000
      case ':'                                              => 2000
      case ';'                                              => 1500
      case ','                                              => 1250
      case ')' | ']' | '\'' | '"' | '’' | '”'     => 0
      case _ if c.isUpper                                   => Uppercase
      case _                                                => Normal

  /** The factor in force at the end of `boxes`, as TeX keeps it, computed by looking back from the end. Characters are
    * read from the [[CharBox]]es; a zero-size control item other than `\@` (a mark, a label, a penalty) is passed over,
    * as TeX's are; `\@` and any other box (a rule, an hbox, glue) leave the factor at 1000, as a box does in TeX. Only
    * the last two characters whose code is nonzero can matter, so the walk stops after those. `\@` written straight
    * after a character is recorded as a position instead — box `resetIndex`, before its character `resetOffset` — so
    * that it does not split the run and lose its kerning (`C\@.` stays one run "C."). */
  def atEnd(boxes: Builder, resetIndex: Int = -1, resetOffset: Int = 0): Int =
    // the codes of the last character with a nonzero code, and of the one before it (-1: none, so 1000 before)
    var last = -1
    var prev = -1
    var i    = boxes.length - 1
    var done = false

    while !done && i >= 0 do
      boxes.boxAt(i) match
        case c: CharBox =>
          var j = c.text.length - 1
          while !done && j >= 0 do
            if i == resetIndex && j < resetOffset then done = true
            else
              val k = code(c.text(j))
              if k != 0 then
                if last == -1 then
                  last = k
                  if k <= Normal then done = true
                else
                  prev = k
                  done = true
            j -= 1
        case _: SpaceFactorReset => done = true
        case _: ControlBox       =>
        case _                   => done = true
      i -= 1

    if last == -1 then Normal
    else if last <= Normal then last
    else if prev != -1 && prev < Normal then Normal
    else last

/** `\@`: sets the space factor to 1000 at its position, so a period after it ends a sentence even after a capital
  * (`C\@.`). It occupies no space and draws nothing. */
class SpaceFactorReset extends ControlBox:
  val isSpace: Boolean = false

  override def toString: String = "SpaceFactorReset"
