package io.github.edadma.texish

/** A place in the author's source: a line, in a named file when the source has a name. */
case class SourceLoc(file: String | Null, line: Int)

object SourceLoc:

  /** How a warning says where it is, TeX style: ` at line 31`, ` at lines 31--48`, with ` of file` when the source
    * has a name. A span whose ends lie in different files names both. Empty when neither end is known.
    */
  def describe(from: SourceLoc | Null, to: SourceLoc | Null): String =
    val a = if from ne null then from else to
    val b = if to ne null then to else from

    if a eq null then ""
    else if a.file != b.nn.file then s" from line ${a.line}${ofFile(a.file)} to line ${b.nn.line}${ofFile(b.nn.file)}"
    else if a.line == b.nn.line then s" at line ${a.line}${ofFile(a.file)}"
    else s" at lines ${math.min(a.line, b.nn.line)}--${math.max(a.line, b.nn.line)}${ofFile(a.file)}"

  private def ofFile(file: String | Null): String = if file eq null then "" else s" of $file"

/** What a box is, in words an author can find in their source — for warnings, which must not print a class name or an
  * object identity.
  */
object BoxDescription:

  def describe(b: Box): String =
    b match
      case _: PictureBox => "a picture"
      case _: ImageBox   => "an image"
      case c: CharBox    => s"the text \"${abbreviate(c.text)}\""
      case _: RuleBox    => "a rule"
      case _: VRule      => "a vertical rule"
      case _: HBox       => "an hbox"
      case _: VerticalBox => "a vbox"
      case _: Glue       => "glue"
      case _ =>
        val words = camelWords(b.getClass.getSimpleName)
        if words.isEmpty then "a box" else s"a $words"

  private def abbreviate(s: String): String = if s.length > 20 then s.take(20) + "…" else s

  private def camelWords(name: String): String =
    name.replaceAll("([a-z0-9])([A-Z])", "$1 $2").toLowerCase

