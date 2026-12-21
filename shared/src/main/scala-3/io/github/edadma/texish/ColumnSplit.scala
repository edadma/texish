package io.github.edadma.texish

/** Cutting a finished vertical galley into side-by-side columns, as `\columns` does.
  *
  * A column may end only where a page could: at a penalty below [[Penalty.Inhibit]], or at discardable vertical
  * space whose predecessor is not itself discardable — so a `\nobreak` after a heading keeps the heading with the
  * line below it at a column foot exactly as at a page foot. The break item and the discardables after it vanish
  * at the head of the next column, and a column's trailing discardables are dropped with it.
  *
  * A column is measured by how far it reaches below its first baseline, which is the depth of the `\vtop` it is
  * set in. Every column is measured that way, a first column and a remainder alike, so stripping a remainder's
  * leading space can never make the same lines measure differently in one column than in another. A column that ends
  * inside a decorated listing counts the padding the cut puts at its foot.
  */
object ColumnSplit:

  private val Epsilon = 1e-6

  private def legal(v: Vector[Box], i: Int): Boolean =
    v(i) match
      case p: Penalty   => p.penalty < Penalty.Inhibit
      case g: Glue      => !g.nobreak && Breakpoint.followsMaterial(v, i)
      case _: VSpaceBox => Breakpoint.followsMaterial(v, i)
      case _            => false

  private def trimEnd(v: Vector[Box]): Vector[Box] =
    v.take(v.lastIndexWhere(!_.isSpace) + 1)

  /** Every place `v` may end a column — each legal break, and the end of the list — paired with the depth below
    * the first baseline of the column that ends there, trailing discardables excluded.
    */
  private def cuts(v: Vector[Box]): Vector[(Int, Double)] =
    val heights = v.scanLeft(0.0)(_ + _.height)
    val ascent  = if v.isEmpty then 0.0 else v.head.ascent

    // lastBox(i) is one past the last non-discardable item before index i
    val lastBox = new Array[Int](v.length + 1)
    for i <- v.indices do lastBox(i + 1) = if v(i).isSpace then lastBox(i) else i + 1

    ((1 until v.length).filter(legal(v, _)) :+ v.length).map(i => (i, heights(lastBox(i)) - ascent + ListingStrip.cutPadding(v, i))).toVector

  /** Fill up to `n` columns from the top of `v`, each to the latest break whose column reaches no deeper than
    * `depth` below its first baseline, and return them with what is left over. Filling stops early at a column
    * into which nothing fits. When nothing fits even in the first column the result is None — unless `force`,
    * which takes the first column to the earliest break anyway (an overfull column is better than material that
    * can never be placed, which is what a piece taller than a whole page would otherwise be).
    */
  def fill(v: Vector[Box], n: Int, depth: Double, force: Boolean): Option[(Vector[Vector[Box]], Vector[Box])] =
    var rest = v
    val cols = Vector.newBuilder[Vector[Box]]
    var c    = 0
    var stop = false

    while !stop && c < n && rest.nonEmpty do
      val cs     = cuts(rest)
      val chosen = cs.filter(_._2 <= depth + Epsilon).lastOption.orElse(if c == 0 && force then cs.headOption else None)

      chosen match
        case None if c == 0 => return None
        case None           => stop = true
        case Some((i, _))   =>
          cols += ListingStrip.closeCut(trimEnd(rest.take(i)))
          rest = ListingStrip.openCut(rest.drop(i).dropWhile(_.isSpace))
          c += 1

    Some((cols.result(), rest))

  /** Divide all of `v` into `n` level columns no deeper than `limit`, or None if it cannot all fit. The columns are
    * filled to the least depth at which `n` of them take everything, so any surplus from an uneven division lands
    * in the earlier columns and the last is the shortest — the newspaper convention.
    */
  def balance(v: Vector[Box], n: Int, limit: Double): Option[Vector[Vector[Box]]] =
    def takesAll(depth: Double): Boolean =
      fill(v, n, depth, force = false).exists(_._2.isEmpty)

    if v.isEmpty then Some(Vector.empty)
    else
      val whole = cuts(v).last._2
      var hi    = math.min(limit, whole)

      if !takesAll(hi) then None
      else
        var lo = -Epsilon

        for _ <- 0 until 40 if hi - lo > Epsilon do
          val mid = (lo + hi) / 2
          if takesAll(mid) then hi = mid else lo = mid

        fill(v, n, hi, force = false).map(_._1)
