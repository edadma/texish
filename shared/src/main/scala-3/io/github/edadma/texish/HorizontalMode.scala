package io.github.edadma.texish

//import pprint.pprintln

trait HorizontalMode extends Builder:
  override infix def add(box: Box): Unit =
    if nonEmpty then
      (last, box) match
        case (l: CharBox, b: CharBox)
            if b.text == " " && l.text.nonEmpty &&
              !(l.text.last == '.' && Abbreviation(l.text.dropRight(1))) &&
              ".!?:;".contains(l.text.last) =>
          super.add(t.getGlue("xspaceskip"))
        case (_, b: CharBox) if b.text == " " => super.add(t.getGlue("spaceskip"))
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
