package io.github.edadma.texish.parser

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** The USFM → texish translation. `Usfm.translate` is a pure function, so these pin the exact rewriting of every
  * marker class the `usfm` package styles — independent of any typesetter, on every backend.
  */
class UsfmTranslateTests extends AnyFreeSpec with Matchers:

  private def tr(s: String): String = Usfm.translate(s)

  "a paragraph marker starts a body macro and its text flows after it" in {
    tr("\\p \\v 1 In the beginning.") shouldBe "\\usfmp{1}\\usfmv{1}In the beginning."
  }

  "a chapter number is split from the text that follows" in {
    tr("\\c 1\n\\p \\v 1 Text") shouldBe "\\usfmc{1}\\usfmp{1}\\usfmv{1}Text"
  }

  "a verse number is split from the text and the remainder flows on" in {
    tr("\\v 2 He was with God.") shouldBe "\\usfmv{2}He was with God."
  }

  "a poetry marker carries its level, a second line its own" in {
    tr("\\q1 \\v 1 Blessed\n\\q2 who walks") shouldBe "\\usfmq{1}\\usfmv{1}Blessed \\usfmq{2}who walks"
  }

  "a stanza break becomes \\usfmb with no argument" in {
    tr("\\q1 line\n\\b\n\\q1 next") shouldBe "\\usfmq{1}line \\usfmb\\usfmq{1}next"
  }

  "a marker alone on its line leaves no leading space in the paragraph" in {
    tr("\\p\n\\v 1 In the beginning.") shouldBe "\\usfmp{1}\\usfmv{1}In the beginning."
  }

  "a section heading captures its content up to the next block marker" in {
    tr("\\s1 The Beginning\n\\p \\v 1 Text") shouldBe
      "\\usfms{1}{The Beginning }\\usfmp{1}\\usfmv{1}Text"
  }

  "a heading marker without a level defaults it to 1" in {
    tr("\\d A Psalm of David\n\\q1 O LORD") shouldBe
      "\\usfmd{1}{A Psalm of David }\\usfmq{1}O LORD"
  }

  "a descriptive title keeps an embedded verse number inside its argument" in {
    tr("\\d \\v 1 A Psalm of David.\n\\q1 O LORD") shouldBe
      "\\usfmd{1}{\\usfmv{1}A Psalm of David. }\\usfmq{1}O LORD"
  }

  "a words-of-Jesus span is wrapped and closed" in {
    tr("\\p \\wj Follow Me.\\wj* Now") shouldBe "\\usfmp{1}\\usfmwj{Follow Me.} Now"
  }

  "a verse number inside a words-of-Jesus span is set outside it, so it stays black" in {
    tr("\\p \\wj \\v 39 Come and see.\\wj*") shouldBe
      "\\usfmp{1}\\usfmwj{}\\usfmv{39}\\usfmwj{Come and see.}"
  }

  "a word marker drops its USFM 3.0 attributes and keeps the word" in {
    tr("\\p \\w Au|strong=\"G1722\"\\w* commencement") shouldBe
      "\\usfmp{1}\\usfmw{Au} commencement"
  }

  "a plus-nested character marker translates like its unnested form, attributes stripped" in {
    tr("\\p \\wj \\+w Celui|strong=\"G3588\"\\+w* qui\\wj*") shouldBe
      "\\usfmp{1}\\usfmwj{\\usfmw{Celui} qui}"
  }

  "a table of rows and cells becomes one \\usfmtable with a column spec" in {
    tr("\\tr\n\\tc1 a\n\\tc2 b\n\\tr\n\\tc1 c\n\\tc2 d") shouldBe
      "\\usfmtable{ll}{\\usfmtc{a} & \\usfmtc{b} \\\\ \\usfmtc{c} & \\usfmtc{d}}"
  }

  "a header cell becomes \\usfmth" in {
    tr("\\tr\n\\th1 Name\n\\th2 Ref") shouldBe "\\usfmtable{ll}{\\usfmth{Name} & \\usfmth{Ref}}"
  }

  "skipIntro drops the book introduction up to the first chapter" in {
    Usfm.translate("\\imt1 Title\n\\ip Intro.\n\\c 1\n\\p \\v 1 Text", skipIntro = true) shouldBe
      "\\usfmc{1}\\usfmp{1}\\usfmv{1}Text"
  }

  "without skipIntro the introduction is set like the rest" in {
    Usfm.translate("\\imt1 Title\n\\ip Intro.\n\\c 1\n\\p \\v 1 Text") shouldBe
      "\\usfmimt{1}{Title }\\usfmip{1}Intro. \\usfmc{1}\\usfmp{1}\\usfmv{1}Text"
  }

  "a cross-reference splits display text from its canonical target" in {
    tr("\\r (\\ref Genesis 1:1|GEN 1:1\\ref*)") shouldBe
      "\\usfmr{1}{(\\usfmref{Genesis 1:1}{GEN 1:1})}"
  }

  "a reference with no pipe uses the display text as the target too" in {
    tr("\\r \\ref John 1:1\\ref*") shouldBe "\\usfmr{1}{\\usfmref{John 1:1}{John 1:1}}"
  }

  "a footnote passes its caller through and nests its segment macros" in {
    tr("\\p \\v 5 overcome\\f + \\fr 1:5 \\ft Or \\fqa comprehended\\f* it.") shouldBe
      "\\usfmp{1}\\usfmv{5}overcome\\usfmfootnote{+}{\\usfmfr{1:5 }\\usfmft{Or }\\usfmfqa{comprehended}} it."
  }

  "a cross-reference passes its literal letter caller through" in {
    tr("\\p text\\x a \\xo 1.1 \\xt Acts 4:25\\x*") shouldBe
      "\\usfmp{1}text\\usfmxref{a}{\\usfmxo{1.1 }\\usfmxt{Acts 4:25}}"
  }

  "a cross-reference inside a character span is a note, and the span goes on after it" in {
    tr("\\p \\wj Go\\x + \\xo 1.1 \\xt Acts 1:8\\x* now\\wj* he") shouldBe
      "\\usfmp{1}\\usfmwj{Go\\usfmxref{+}{\\usfmxo{1.1 }\\usfmxt{Acts 1:8}} now} he"
    tr("\\p \\wj Go\\x + Acts 1:8\\x* now\\wj*") shouldBe
      "\\usfmp{1}\\usfmwj{Go\\usfmxref{+}{Acts 1:8} now}"
  }

  "a footnote and a cross-reference stand side by side in a span" in {
    tr("\\p \\wj Go\\f + \\ft Or\\f*\\x a \\xt Acts 1:8\\x*.\\wj*") shouldBe
      "\\usfmp{1}\\usfmwj{Go\\usfmfootnote{+}{\\usfmft{Or}}\\usfmxref{a}{\\usfmxt{Acts 1:8}}.}"
  }

  "a cross-reference is a note in a nested span, and in a span in a heading or a table cell" in {
    val note = "\\usfmxref{a}{\\usfmxt{Acts 1:8}}"
    tr("\\p \\wj \\+nd Lord\\x a \\xt Acts 1:8\\x*\\+nd* go\\wj*") shouldBe
      s"\\usfmp{1}\\usfmwj{\\usfmnd{Lord$note} go}"
    tr("\\s \\nd Lord\\x a \\xt Acts 1:8\\x*\\nd*") shouldBe s"\\usfms{1}{\\usfmnd{Lord$note}}"
    tr("\\tr \\tc1 \\nd Lord\\x a \\xt Acts 1:8\\x*\\nd*") shouldBe s"\\usfmtable{l}{\\usfmtc{\\usfmnd{Lord$note}}}"
  }

  "a footnote segment carries an embedded cross-reference" in {
    tr("\\p text\\f + \\ft see \\ref Acts 4:25|ACT 4:25\\ref*\\f*") shouldBe
      "\\usfmp{1}text\\usfmfootnote{+}{\\usfmft{see \\usfmref{Acts 4:25}{ACT 4:25}}}"
  }

  "a verse number inside a footnote stays within its text segment" in {
    tr("\\p a\\f + \\ft x \\fv 4\\fv*y\\f*") shouldBe
      "\\usfmp{1}a\\usfmfootnote{+}{\\usfmft{x \\usfmfv{4}y}}"
  }

  "metadata markers and their lines are dropped" in {
    tr("\\id JHN Autogenerated\n\\usfm 3.1\n\\p body") shouldBe "\\usfmp{1}body"
  }

  "characters special to texish are escaped in running text" in {
    tr("\\p a{b}~c $x") shouldBe "\\usfmp{1}a\\{b\\}\\~c \\$x"
  }

  "a doubled slash in text is broken so it is not read as a comment" in {
    tr("\\p and/or a//b") shouldBe "\\usfmp{1}and/or a/{}/b"
  }

  "an unrecognised character marker keeps its text but drops the styling" in {
    tr("\\p a \\xyz kept\\xyz* b") shouldBe "\\usfmp{1}a kept b"
  }

  // The newline after the closing \fig* is kept as a space, as after any closing marker; between the figure
  // block and the paragraph that follows it is inert.
  "a fig figure with a USFM 3.0 caption and attributes becomes \\usfmfig" in {
    tr("\\c 1\n\\fig The Word|src=\"jn01.png\" size=\"col\"\\fig*\n\\p \\v 1 Text") shouldBe
      "\\usfmc{1}\\usfmfig{jn01.png}{col}{The Word} \\usfmp{1}\\usfmv{1}Text"
  }

  "a fig with an empty caption emits an empty caption argument" in {
    tr("\\fig |src=\"jn02.png\" size=\"span\"\\fig*") shouldBe "\\usfmfig{jn02.png}{span}{}"
  }

  "a fig alt attribute supplies the caption when the caption slot is empty" in {
    tr("\\fig |src=\"a.png\" alt=\"a scene\"\\fig*") shouldBe "\\usfmfig{a.png}{col}{a scene}"
  }

  "a pre-3.0 positional fig pulls file, size and caption from the pipe fields" in {
    tr("\\fig desc|b.jpg|span|loc|copy|A caption|1.1\\fig*") shouldBe "\\usfmfig{b.jpg}{span}{A caption}"
  }

  "a figure in a span, heading, note or table cell is set after what holds it" in {
    val fig = "\\fig Cap|src=\"a.png\" size=\"span\"\\fig*"
    val set = "\\usfmfig{a.png}{span}{Cap}"
    tr("\\wj Go" + fig + " now\\wj* he") shouldBe "\\usfmwj{Go now}" + set + " he"
    tr("\\wj \\+nd Lord" + fig + "\\+nd* go\\wj*") shouldBe "\\usfmwj{\\usfmnd{Lord} go}" + set
    tr("\\s Head" + fig + " more") shouldBe "\\usfms{1}{Head more}" + set
    tr("\\f + \\ft Or" + fig + " so\\f*") shouldBe "\\usfmfootnote{+}{\\usfmft{Or so}}" + set
    tr("\\x a " + fig + "\\xt Acts 1:8\\x*") shouldBe "\\usfmxref{a}{\\usfmxt{Acts 1:8}}" + set
    tr("\\tr \\tc1 A" + fig + " B\\tc2 C") shouldBe "\\usfmtable{ll}{\\usfmtc{A B} & \\usfmtc{C}}" + set
  }

  "a figure in a pre-3.0 form inside a span keeps the rest of the span" in {
    tr("\\wj Go\\fig d|b.jpg|span|loc|copy|Cap|1.1\\fig* now\\wj*") shouldBe "\\usfmwj{Go now}\\usfmfig{b.jpg}{span}{Cap}"
  }

  "figures in one span keep their order, and one with no image file leaves the span whole" in {
    tr("\\wj a\\fig x|src=\"1.png\"\\fig*b\\fig y|src=\"2.png\"\\fig*c\\wj*") shouldBe
      "\\usfmwj{abc}\\usfmfig{1.png}{col}{x}\\usfmfig{2.png}{col}{y}"
    tr("\\wj a\\fig none\\fig*b\\wj*") shouldBe "\\usfmwj{ab}"
  }

  "a fig with no image source emits nothing" in {
    tr("\\fig no source\\fig*") shouldBe ""
  }
