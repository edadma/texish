package io.github.edadma.texish

/** How a column's cells sit within the column's width: flush left, centred, or flush right. A matrix centres
  * every column; `\cases` sets them flush left; an aligned-equation block alternates right then left so the
  * relation symbols line up down the seam. */
enum ColumnAlign:
  case Left, Center, Right

/** The alignment pattern an array environment lays its columns out in. `Center` centres every column (the
  * matrix family, `gathered`); `Left` sets them flush left (`\cases`); `Aligned` alternates right, left, right,
  * … with no gap at the right→left seam and a wide gap between successive pairs, so a block of equations lines
  * up on its relation symbols (`aligned`, `split`). */
enum MathArrayAlign:
  case Center, Left, Aligned

/** A math array: a grid of cells laid out in aligned columns and baseline-spaced rows, centred vertically on
  * the math axis so a pair of fences set around it (`\pmatrix`, `\bmatrix`, `\cases`) brackets it
  * symmetrically. Each column is as wide as its widest cell; each row is as tall and deep as its tallest and
  * deepest cell. Each column's cells sit per its [[ColumnAlign]], and the gap before each column is given
  * individually by `colSeps` (so an aligned block can butt its relation column hard against the term to its
  * left while keeping a wide gap between equation pairs).
  *
  * Ragged rows (a row with fewer cells than the widest) are padded with empty cells on the right, so a
  * `\cases` row that gives only an expression still aligns its (absent) condition column.
  *
  * LaTeX's `array` adds four things the matrix family does not use: `pad` on both sides of every column
  * (`\arraycolsep`, the outer edges included), `vrules(b)` vertical rules at column boundary `b` (0 = the left
  * edge, `nCols` = the right) standing between the paddings and running the whole height, `hrules(i)` horizontal
  * rules above row `i` (`nRows` = below the last) spanning the whole width, and a minimum row ascent and descent
  * (the array strut) so rows are evenly spaced and rules touch them as in LaTeX. Rules are `ruleWidth` thick,
  * `ruleSep` apart when doubled, in `ruleColor`.
  */
class MatrixBox(
    rows: Vector[Vector[Box]],
    axisHeight: Double,
    rowSep: Double,
    colAligns: Vector[ColumnAlign],
    colSeps: Vector[Double],
    pad: Double = 0,
    vrules: Vector[Int] = Vector.empty,
    hrules: Vector[Int] = Vector.empty,
    minAscent: Double = 0,
    minDescent: Double = 0,
    ruleWidth: Double = 0.4,
    ruleSep: Double = 2.0,
    ruleColor: Color | Null = null,
) extends ContentBox:

  private val nCols: Int = if rows.isEmpty then 0 else rows.map(_.size).max
  private val nRows: Int = rows.size

  private def vrulesAt(b: Int): Int = if b < vrules.length then vrules(b) else 0
  private def hrulesAt(i: Int): Int = if i < hrules.length then hrules(i) else 0

  /** The width (or height) a run of `n` rules takes: each rule, and the separation between successive ones. */
  private def ruleRun(n: Int): Double = if n <= 0 then 0.0 else n * ruleWidth + (n - 1) * ruleSep

  private def cell(i: Int, j: Int): Box =
    val row = rows(i)
    if j < row.size then row(j) else MatrixBox.empty

  /** The alignment of column `j`, defaulting to centred for any column the caller did not specify. */
  private def alignOf(j: Int): ColumnAlign = if j < colAligns.length then colAligns(j) else ColumnAlign.Center

  /** The gap to the left of column `j` (`j >= 1`); the first column has no leading gap. */
  private def sepBefore(j: Int): Double = if j >= 1 && j - 1 < colSeps.length then colSeps(j - 1) else 0.0

  private val colWidth: Vector[Double] =
    Vector.tabulate(nCols)(j => (0 until nRows).map(i => cell(i, j).width).maxOption.getOrElse(0.0))
  private val rowAscent: Vector[Double] =
    Vector.tabulate(nRows)(i => (0 until nCols).map(j => cell(i, j).ascent).maxOption.getOrElse(0.0).max(minAscent))
  private val rowDescent: Vector[Double] =
    Vector.tabulate(nRows)(i => (0 until nCols).map(j => cell(i, j).descent).maxOption.getOrElse(0.0).max(minDescent))

  private val totalHeight: Double =
    (0 until nRows).map(i => rowAscent(i) + rowDescent(i)).sum + math.max(0, nRows - 1) * rowSep +
      (0 to nRows).map(i => ruleRun(hrulesAt(i))).sum
  private val half = totalHeight / 2

  val width: Double =
    colWidth.sum + 2 * pad * nCols + (1 until nCols).map(sepBefore).sum + (0 to nCols).map(b => ruleRun(vrulesAt(b))).sum
  val xAdvance: Double = width
  val ascent: Double   = half + axisHeight
  val descent: Double  = half - axisHeight

  def draw(t: Typesetter, x: Double, y: Double): Unit =
    box(t, x, y)
    val top    = y - ascent // the top edge of the whole array
    var rowTop = top

    def rules(n: Int)(draw: Double => Unit): Double =
      var at = 0.0
      for k <- 0 until n do
        if k > 0 then at += ruleSep
        draw(at)
        at += ruleWidth
      at

    if ruleColor != null && (vrules.exists(_ > 0) || hrules.exists(_ > 0)) then t.setColor(ruleColor)

    // the vertical rules run the full height, between the column paddings
    var colStart = x
    for b <- 0 to nCols do
      colStart += rules(vrulesAt(b))(dx => t.fillRect(colStart + dx, top, ruleWidth, totalHeight))
      if b < nCols then
        colStart += 2 * pad + colWidth(b)
        if b < nCols - 1 then colStart += sepBefore(b + 1)

    for i <- 0 to nRows do
      if i > 0 && i < nRows then rowTop += rowSep
      rowTop += rules(hrulesAt(i))(dy => t.fillRect(x, rowTop + dy, width, ruleWidth))

      if i < nRows then
        val baseline = rowTop + rowAscent(i)
        var colStart = x

        for j <- 0 until nCols do
          colStart += ruleRun(vrulesAt(j)) + pad
          val c = cell(i, j)
          val cx = alignOf(j) match
            case ColumnAlign.Left   => colStart
            case ColumnAlign.Right  => colStart + (colWidth(j) - c.width)
            case ColumnAlign.Center => colStart + (colWidth(j) - c.width) / 2
          c.draw(t, cx, baseline)
          colStart += colWidth(j) + pad
          if j < nCols - 1 then colStart += sepBefore(j + 1)

        rowTop += rowAscent(i) + rowDescent(i)

  override def toString: String = s"MatrixBox(rows=$nRows, cols=$nCols, width=$width, height=$height)"

object MatrixBox:
  /** An empty cell — zero size — used to pad a ragged row out to the column count. */
  private val empty: Box = HBox(Vector.empty)
