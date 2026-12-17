package io.github.edadma.texish

//import pprint.pprintln

trait HorizontalMode extends Builder:
  // The interword space most recently set on this list (a typed space's glue), or null. It identifies the glue a
  // spaced em dash ties to the word before it (see tieBeforeEmDash).
  private var interword: Box | Null = null

  // Where `\@` was written straight after a character: the index of that character's run and the length of its text
  // then. The space factor is 1000 from there on (see SpaceFactor.atEnd), without splitting the run.
  private var resetIndex  = -1
  private var resetOffset = 0

  /** `\@`: the space factor is 1000 at this point. After a character it is recorded as a position in that run, so
    * `C\@.` stays one run and keeps its kerning; anywhere else it is a [[SpaceFactorReset]] item. */
  def spaceFactorReset(): Unit =
    if nonEmpty then
      last match
        case c: CharBox =>
          resetIndex = length - 1
          resetOffset = c.text.length
        case _ => super.add(new SpaceFactorReset)

  override infix def add(box: Box): Unit =
    if nonEmpty then
      box match
        case b: CharBox if b.text.startsWith(`EM DASH`) => tieBeforeEmDash()
        case _                                       =>

      (last, box) match
        case (l: CharBox, b: CharBox)
            if b.text == " " && l.text.nonEmpty &&
              !(l.text.last == '.' && Abbreviation(l.text.dropRight(1))) &&
              t.getNumber("frenchspacing") == 0 && SpaceFactor.atEnd(this, resetIndex, resetOffset) >= SpaceFactor.Sentence =>
          super.add(t.getGlue("xspaceskip"))
          interword = last
        case (_, b: CharBox) if b.text == " " =>
          super.add(t.getGlue("spaceskip"))
          interword = last
        case (l: CharBox, b: CharBox) if l.font == b.font && l.color == b.color =>
          update(length - 1, l.newCharBox(l.text ++ b.text))
        case (d: DiscretionaryBox, b: CharBox) if length >= 2 =>
          // A discretionary inside a word (`A\-V`): left unbroken it sets nothing of its own, so the letters on
          // either side kern as if it were not there. The kern goes into its no-break material, which is
          // exactly what shows when the break is not taken; a taken break sets `pre` and `post` instead.
          boxes(length - 2) match
            case l: CharBox => update(length - 1, d.kernedBetween(l, b))
            case _          =>
          super.add(box)
        case _ => super.add(box)

//        case (_, _: (HBox | Glue))            => super.add(box)
//        case (_: (SpaceBox | Glue), _)        => super.add(box)
//        case (_, b: CharBox) if b.text == "," => super.add(box)
//        case (l: CharBox, b: CharBox)
//            if b.text.nonEmpty && !l.text.endsWith(",") && !l.text
//              .endsWith(")") && !b.text.startsWith("(") && (!l.text
//              .exists(_.isLetterOrDigit) || !b.text.exists(_.isLetterOrDigit)) =>
//          update(length - 1, l.newCharBox(l.text ++ b.text))
//        case (b: CharBox, _)
//            if b.text.nonEmpty &&
//              !(b.text.last == '.' && Abbreviation(b.text.dropRight(1))) &&
//              ".!?:;".contains(b.text.last) =>
//          super.add(t.getGlue("xspaceskip"))
//          super.add(box)
//        case _ =>
//          super.add(t.getGlue("spaceskip"))
//          super.add(box)
    else super.add(box)

  override infix def addSeq(bs: scala.collection.Seq[Box]): Unit = bs.foreach(add)

  /** A spaced em dash stays with the word before it (Chicago 6.85): with the `emdashtie` parameter nonzero (the
    * default), the typed space straight before an em dash — `word --- word`, or a literal U+2014 — becomes
    * unbreakable, as a tie is, so no line begins with the dash. The space after the dash is untouched, so the line may
    * still break there. */
  private def tieBeforeEmDash(): Unit =
    if (last eq interword) && t.getNumber("emdashtie") != 0 then
      last match
        case g: Glue if !g.nobreak => update(length - 1, g.noBreak)
        case _                     =>
