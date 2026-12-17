package io.github.edadma.texish

import io.github.edadma.texish.parser.{Processor, Token, Value}

import scala.collection.mutable.{ArrayBuffer, ListBuffer}

object HAlignMode:

  /** One column's template, split at its `#`: the u-part set before each entry and the v-part set after it. They
    * are token lists, not boxes, because they are set with the entry inside the cell's group — so a group the
    * template opens before `#` and closes after it (`{\ttfamily#}`) encloses the entry, as in TeX.
    */
  case class Template(u: Vector[Token], v: Vector[Token])

/** An `\halign` in progress, set as TeX sets one. Each cell — its column's u-part, the entry, the v-part — is set
  * inside a group of its own, so a declaration or assignment in a cell ends with it (a `\global` one survives).
  * At the start of each cell, after blanks and macros, a leading `\omit` drops that cell's template; at the start
  * of each row a `\noalign` interposes vertical material instead. When the table is done every cell is packaged
  * to its row's height and depth, so a running `\vrule` in any cell spans the whole row.
  *
  * `floor` is the token-source depth below the alignment's body: looking ahead never reads past the body.
  * `strutHeight`/`strutDepth` are the least height and depth of every row — the strut LaTeX sets in each row of a
  * `\tabular`, so rows stacked with no interline glue still stand a baselineskip apart. Zero for a plain `\halign`.
  */
class HAlignMode(
    val t: Typesetter,
    proc: Processor,
    templates: IndexedSeq[HAlignMode.Template],
    floor: Int,
    strutHeight: Double = 0,
    strutDepth: Double = 0,
) extends Mode:

  /** The inter-column glue (TeX's \tabskip), placed before the first column, between columns, and after the last.
    * Read from the `tabskip` variable; absent or zero means columns simply abut, as before.
    */
  private def tabskip: Glue =
    t.get("tabskip") match
      case Some(Value.Glue(n, st, sh, sto, sho)) => Glue(n, st, sh, sto, sho)
      case Some(Value.Native(g: Glue))           => g
      case Some(Value.Dimen(p))                  => Glue(p)
      case Some(Value.Num(n))                    => Glue(n)
      case _                                     => Glue(0)

  // BETWEEN: between rows (no cell open); ROW: a cell is open; NOALIGN: inside a \noalign body.
  private var state: "BETWEEN" | "ROW" | "NOALIGN" = "BETWEEN"

  // `templated` is false for an \omit cell. `started` flips once the cell receives its first real (non-space)
  // content, so a space at the very start of a cell is dropped, as in TeX.
  case class Cell(templated: Boolean, material: HBoxBuilder, var started: Boolean = false)
  // A line is either a row of cells or, with `noalign` non-null, the material of one \noalign.
  case class Line(noalign: ListBuffer[Box], row: ArrayBuffer[Cell])

  val content     = new ArrayBuffer[Line]
  var column: Int = 0

  if templates.isEmpty then throw TexishException("need at least one column")

  override def op(operation: String): Unit =
    operation match
      case "noalign-begin" =>
        if state != "BETWEEN" then throw TexishException("\\noalign must come at the start of a row")
        content += Line(new ListBuffer, new ArrayBuffer)
        state = "NOALIGN"
      case "noalign-end" =>
        state = "BETWEEN"
        startRow()
      case "omit" =>
        throw TexishException("\\omit must come first in a cell")
      case "newColumn" =>
        state match
          case "ROW" =>
            endCell()
            startCell()
          case "NOALIGN" => throw TexishException("can't add a new column in 'noalign'")
          case "BETWEEN" => throw TexishException("misplaced & between rows")
      case "newLine" =>
        state match
          case "ROW" =>
            endCell()
            if column < templates.length then throw TexishException("too few columns")
            state = "BETWEEN"
            startRow()
          case "NOALIGN" => throw TexishException("misplaced \\cr in 'noalign'")
          case "BETWEEN" => throw TexishException("misplaced \\cr between rows")
      case "placeholder" =>
        state match
          case "NOALIGN" => throw TexishException("no # in 'noalign'")
          case _         => throw TexishException("no # in content cell")
      case _ => throw TexishException(s"illegal operation '$operation'")

  /** Skip the blanks ahead, expanding macros as they are met, and answer the first token that is neither — left
    * in place. That is how TeX finds an `\omit` or a `\noalign` a macro stands for. */
  private def lookahead(): Token =
    var tok = proc.peekTokenAbove(floor)
    while
      tok match
        case Token.Space(_, _) | Token.Newline(_) =>
          proc.nextToken()
          true
        case _ => proc.expandNextMacroAbove(floor)
    do tok = proc.peekTokenAbove(floor)
    tok

  /** Begin the next row, unless the body has ended or a `\noalign` comes first. */
  def startRow(): Unit =
    lookahead() match
      case Token.EOF(_)                  =>
      case Token.ControlSeq("noalign", _) =>
      case _ =>
        content += Line(null, new ArrayBuffer)
        column = 0
        startCell()

  /** Open the next cell's group and set its u-part — or, for a leading `\omit`, nothing. */
  private def startCell(): Unit =
    if column == templates.length then throw TexishException("too many columns")

    val omitted =
      lookahead() match
        case Token.ControlSeq("omit", _) =>
          proc.nextToken()
          true
        case _ => false

    t.enter()
    cellDepth = t.scopeDepth
    content.last.row += Cell(!omitted, new HBoxBuilder(t))
    column += 1
    state = "ROW"
    if !omitted then proc.processTokenList(templates(column - 1).u)

  // the group depth inside the open cell's own group: a cell must end where its groups balance
  private var cellDepth = 0

  /** Set the open cell's v-part and close its group. */
  private def endCell(): Unit =
    if content.last.row.last.templated then proc.processTokenList(templates(column - 1).v)
    if t.scopeDepth != cellDepth then
      throw TexishException("a cell of an \\halign ends inside a group its template or entry opened")
    t.exit()

  def init(): Unit = ()

  def add(box: Box): Unit =
    state match
      case "BETWEEN" =>
        box match
          case c: CharBox if c.text.forall(_.isWhitespace) => // a space between rows sets nothing
          case _ => throw TexishException("material between the rows of an \\halign belongs in \\noalign")
      case "ROW" =>
        val cell = content.last.row.last
        box match
          case c: CharBox if !cell.started =>
            // drop leading whitespace at the start of the cell (a pure-space box vanishes entirely)
            val trimmed = c.text.dropWhile(_.isWhitespace)
            if trimmed.nonEmpty then
              cell.material add (if trimmed.length == c.text.length then c else c.newCharBox(trimmed))
              cell.started = true
          case _ =>
            cell.material add box
            cell.started = true
      case "NOALIGN" =>
        content.last.noalign += box

  override def done(): Unit =
    // A table whose last row has no closing \cr: close that row's open cell now.
    if state == "ROW" then
      endCell()
      if column < templates.length then throw TexishException("too few columns in the last row (missing \\cr?)")
      state = "BETWEEN"

    if content.isEmpty then
      super.done()
      return

    val hboxes   = ArrayBuffer.fill[ArrayBuffer[HBox]](content.length)(new ArrayBuffer[HBox])
    val colWidth = new Array[Double](templates.length)

    for column <- templates.indices do
      val width = content.map(line => if line.noalign ne null then 0 else line.row(column).material.size).max
      colWidth(column) = width

      for line <- content.indices do
        if content(line).noalign eq null then
          val builder = content(line).row(column).material

          builder.toSize = width
          hboxes(line) += builder.result.asInstanceOf[HBox]

    // Package every cell to its row's height and depth, as TeX packages the unset boxes of a row: a running \vrule
    // in a short cell then spans the whole row, not just its own cell's content.
    for line <- content.indices if content(line).noalign eq null do
      val cells  = hboxes(line)
      val height = cells.map(_.ascent).max max strutHeight
      val depth  = cells.map(_.descent).max max strutDepth
      for i <- cells.indices do cells(i) = cells(i).packagedTo(height, depth)

    val skip = tabskip
    val gap  = skip.naturalSize != 0 || skip.stretch != 0 || skip.shrink != 0

    // the assembled table width — every column plus the tabskip glue around and between them — so a running \hrule
    // in a \noalign spans exactly the table
    val tableWidth = colWidth.sum + (if gap then (templates.length + 1) * skip.naturalSize else 0)

    for line <- content.indices do
      if content(line).noalign eq null then
        val hbox = new HBoxBuilder(t)

        if gap then
          // \tabskip glue surrounds and separates the columns; a fresh Glue per slot since glue-setting mutates
          // the builder's box list in place
          def skipBox = Glue(skip.naturalSize, skip.stretch, skip.shrink, skip.stretchOrder, skip.shrinkOrder)
          hbox add skipBox
          for cell <- hboxes(line) do
            hbox add cell
            hbox add skipBox
        else hbox addSeq hboxes(line)

        t.modeStack(1) add hbox.result
      else
        content(line).noalign.foreach {
          case r: RuleBox if r.running => t.modeStack(1) add r.withWidth(tableWidth) // \hrule spans the table
          case b                       => t.modeStack(1) add b
        }

    super.done()

  def result: Box = null
