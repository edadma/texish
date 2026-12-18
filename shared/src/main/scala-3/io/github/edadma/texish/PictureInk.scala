package io.github.edadma.texish

import scala.collection.mutable.ArrayBuffer

/** An axis-aligned rectangle in a picture's own y-up coordinates. */
case class InkBounds(minX: Double, minY: Double, maxX: Double, maxY: Double):
  def width: Double  = maxX - minX
  def height: Double = maxY - minY

/** The ink of a picture: the bounding box of everything its display list marks the page with, in the picture's
  * own y-up coordinates. It is computed from the [[PictureOp]]s a [[PictureBox]] replays, so it measures exactly
  * what the renderer is given rather than any guess at it:
  *
  *   - a **filled** path contributes its outline's box — a line's endpoints, a Bézier's exact extrema (the roots
  *     of its derivative, not the control-point hull), an arc through the same Béziers every backend draws it as;
  *   - a **stroked** path contributes that box widened by the pen: half the line width along each segment's
  *     normal, the cap at each open end (butt adds nothing past the end, square half the width, round a disc),
  *     and the join at each corner (a miter's tip unless it exceeds the miter limit, a round join's disc);
  *   - a **placed box** (`\at` text, a `\glyph`, nested content) contributes its ink: the text's glyph extents
  *     vertically and its first and last glyphs' side bearings trimmed horizontally (see [[Box.inkLeft]]);
  *   - the coordinate **transform** is applied to all of it, and an active **clip** limits it.
  *
  * Nothing else counts. A path painted with neither fill nor stroke, a named coordinate, a `\clip` outline and
  * any state change mark nothing. Dashes are ignored — a dashed stroke is bounded by the solid one.
  */
object PictureInk:

  /** The miter limit every backend strokes with (Cairo's and PDF's default; the SVG writer states it). */
  val MiterLimit: Double = 10.0

  // A point, kept as a pair of doubles.
  private type P = (Double, Double)

  // An affine map x' = a x + c y + e, y' = b x + d y + f.
  private case class M(a: Double, b: Double, c: Double, d: Double, e: Double, f: Double):
    def apply(x: Double, y: Double): P = (a * x + c * y + e, b * x + d * y + f)
    def *(o: M): M =
      M(
        a * o.a + c * o.b,
        b * o.a + d * o.b,
        a * o.c + c * o.d,
        b * o.c + d * o.d,
        a * o.e + c * o.f + e,
        b * o.e + d * o.f + f,
      )

    /** How far a pen of radius 1 reaches under this map: exact for a similarity (rotation, reflection and
      * uniform scale), the largest stretch otherwise, which bounds the elliptical pen from outside. */
    def penScale: Double =
      val p = a * a + b * b
      val q = c * c + d * d
      val r = a * c + b * d
      if math.abs(p - q) <= 1e-9 * (p + q + 1) && math.abs(r) <= 1e-9 * (p + q + 1) then math.sqrt(p)
      else
        val tr = p + q
        val det = p * q - r * r
        math.sqrt((tr + math.sqrt(math.max(0.0, tr * tr - 4 * det))) / 2)

  private val Identity = M(1, 0, 0, 1, 0, 0)

  // A clip region nothing survives: its minimum exceeds its maximum, so every intersection with it is empty.
  private val NoRegion = InkBounds(1, 1, 0, 0)

  // A segment of a path already mapped to picture space: a line is a cubic whose control points are its ends.
  private case class Seg(p0: P, c1: P, c2: P, p1: P, line: Boolean)

  private class Subpath(val start: P):
    val segs   = ArrayBuffer[Seg]()
    var closed = false

  // The graphics state the measurement follows, saved and restored with GSave/GRestore.
  private case class G(m: M, width: Double, cap: LineCap, join: LineJoin, clip: Option[InkBounds])

  private class Acc:
    var minX = Double.PositiveInfinity
    var minY = Double.PositiveInfinity
    var maxX = Double.NegativeInfinity
    var maxY = Double.NegativeInfinity

    def add(x: Double, y: Double): Unit =
      if x < minX then minX = x
      if x > maxX then maxX = x
      if y < minY then minY = y
      if y > maxY then maxY = y

    def add(p: P): Unit = add(p._1, p._2)

    def result: Option[InkBounds] = if minX > maxX then None else Some(InkBounds(minX, minY, maxX, maxY))

  private def union(a: Option[InkBounds], b: InkBounds): InkBounds =
    a match
      case None    => b
      case Some(x) => InkBounds(x.minX min b.minX, x.minY min b.minY, x.maxX max b.maxX, x.maxY max b.maxY)

  private def intersect(a: InkBounds, clip: Option[InkBounds]): Option[InkBounds] =
    clip match
      case None => Some(a)
      case Some(c) =>
        val r = InkBounds(a.minX max c.minX, a.minY max c.minY, a.maxX min c.maxX, a.maxY min c.maxY)
        if r.minX > r.maxX || r.minY > r.maxY then None else Some(r)

  /** The ink of a display list, or None when it marks nothing. */
  def bounds(ops: Seq[PictureOp]): Option[InkBounds] =
    var g                  = G(Identity, 1.0, LineCap.Butt, LineJoin.Miter, None)
    val stack              = ArrayBuffer[G]()
    val path               = ArrayBuffer[Subpath]()
    var cur: Option[P]     = None // the current point, in picture space
    var total: Option[InkBounds] = None

    def contribute(b: Option[InkBounds]): Unit =
      b.flatMap(intersect(_, g.clip)).foreach(x => total = Some(union(total, x)))

    // The subpath a new segment extends: after a close (or a bare segment) a fresh one starts at the current point.
    def open(): Subpath =
      if path.isEmpty || path.last.closed then path += new Subpath(cur.get)
      path.last

    def segTo(s: Seg): Unit =
      open().segs += s
      cur = Some(s.p1)

    def lineTo(x: Double, y: Double): Unit =
      val p = g.m(x, y)
      cur match
        case None    => path += new Subpath(p); cur = Some(p) // a line with no current point moves, as in Cairo
        case Some(c) => segTo(Seg(c, c, p, p, line = true))

    def arc(cx: Double, cy: Double, r: Double, a0: Double, a1In: Double, negative: Boolean): Unit =
      var a1 = a1In
      if negative then while a1 > a0 do a1 -= 2 * math.Pi
      else while a1 < a0 do a1 += 2 * math.Pi
      val start = (cx + r * math.cos(a0), cy + r * math.sin(a0))
      if cur.isEmpty then
        val p = g.m(start._1, start._2)
        path += new Subpath(p); cur = Some(p)
      else lineTo(start._1, start._2)
      val sweep = a1 - a0
      val n     = math.max(1, math.ceil(math.abs(sweep) / (math.Pi / 2) - 1e-9).toInt)
      val step  = sweep / n
      val h     = 4.0 / 3.0 * math.tan(step / 4) * r
      for i <- 0 until n do
        val t0 = a0 + i * step
        val t1 = t0 + step
        val (x0, y0) = (cx + r * math.cos(t0), cy + r * math.sin(t0))
        val (x3, y3) = (cx + r * math.cos(t1), cy + r * math.sin(t1))
        val c1 = g.m(x0 - h * math.sin(t0), y0 + h * math.cos(t0))
        val c2 = g.m(x3 + h * math.sin(t1), y3 - h * math.cos(t1))
        segTo(Seg(cur.get, c1, c2, g.m(x3, y3), line = false))

    def clearPath(): Unit =
      path.clear(); cur = None

    for op <- ops do
      op match
        case PictureOp.NewPath        => clearPath()
        case PictureOp.MoveTo(x, y)   => val p = g.m(x, y); path += new Subpath(p); cur = Some(p)
        case PictureOp.LineTo(x, y)   => lineTo(x, y)
        case PictureOp.CurveTo(a, b, c, d, x, y) =>
          if cur.isEmpty then { val p = g.m(a, b); path += new Subpath(p); cur = Some(p) }
          segTo(Seg(cur.get, g.m(a, b), g.m(c, d), g.m(x, y), line = false))
        case PictureOp.Arc(cx, cy, r, a0, a1, neg) => arc(cx, cy, r, a0, a1, neg)
        case PictureOp.Close =>
          if path.nonEmpty && !path.last.closed then
            val sp = path.last
            cur.foreach(c => if c != sp.start then sp.segs += Seg(c, c, sp.start, sp.start, line = true))
            sp.closed = true
            cur = Some(sp.start)
        case PictureOp.Paint(fill, stroke) =>
          if fill.isDefined then contribute(outline(path.toSeq))
          if stroke.isDefined then contribute(strokeBounds(path.toSeq, g.width / 2 * g.m.penScale, g.cap, g.join))
          clearPath()
        case PictureOp.Clip =>
          // An empty clip region (no outline, or none left after intersecting) clips everything away.
          val region = outline(path.toSeq).flatMap(intersect(_, g.clip)).getOrElse(NoRegion)
          g = g.copy(clip = Some(region))
          clearPath()
        case PictureOp.GSave            => stack += g
        case PictureOp.GRestore         => if stack.nonEmpty then g = stack.remove(stack.length - 1)
        case PictureOp.SetLineWidth(w)  => g = g.copy(width = w)
        case PictureOp.SetLineCap(c)    => g = g.copy(cap = c)
        case PictureOp.SetLineJoin(j)   => g = g.copy(join = j)
        case _: PictureOp.SetDash       =>
        case _: PictureOp.SetFillRule   =>
        case PictureOp.Translate(dx, dy) => g = g.copy(m = g.m * M(1, 0, 0, 1, dx, dy))
        case PictureOp.Scale(sx, sy)     => g = g.copy(m = g.m * M(sx, 0, 0, sy, 0, 0))
        case PictureOp.Rotate(rad) =>
          val (cs, sn) = (math.cos(rad), math.sin(rad))
          g = g.copy(m = g.m * M(cs, sn, -sn, cs, 0, 0))
        case PictureOp.Place(box, anchor, px, py) =>
          val l  = box.inkLeft
          val r  = box.inkRight
          val up = box.ascent
          val dn = box.descent
          if r > l || up + dn > 0 then
            val (bx, by) = PictureBox.anchorOffset(anchor, box)
            // The box draws upright: in the picture's y-up frame its baseline is at py - by, its top `up` above.
            val m   = g.m * M(1, 0, 0, 1, px, py) * M(1, 0, 0, -1, 0, 0)
            val acc = new Acc
            for (x, y) <- Seq((bx + l, by - up), (bx + r, by - up), (bx + l, by + dn), (bx + r, by + dn)) do acc.add(m(x, y))
            contribute(acc.result)
    total

  // ─── geometry ─────────────────────────────────────────────────────────────────

  // The parameters in (0, 1) where one coordinate of a cubic is stationary: the roots of its derivative.
  private def stationary(p0: Double, p1: Double, p2: Double, p3: Double): Seq[Double] =
    val a = -p0 + 3 * p1 - 3 * p2 + p3
    val b = 2 * (p0 - 2 * p1 + p2)
    val c = p1 - p0
    val roots =
      if math.abs(a) < 1e-12 then (if math.abs(b) < 1e-12 then Nil else List(-c / b))
      else
        val disc = b * b - 4 * a * c
        if disc < 0 then Nil
        else
          val s = math.sqrt(disc)
          List((-b + s) / (2 * a), (-b - s) / (2 * a))
    roots.filter(t => t > 0 && t < 1)

  private def at(s: Seg, t: Double): P =
    val u = 1 - t
    val (w0, w1, w2, w3) = (u * u * u, 3 * u * u * t, 3 * u * t * t, t * t * t)
    (
      w0 * s.p0._1 + w1 * s.c1._1 + w2 * s.c2._1 + w3 * s.p1._1,
      w0 * s.p0._2 + w1 * s.c1._2 + w2 * s.c2._2 + w3 * s.p1._2,
    )

  private def sub(a: P, b: P): P = (a._1 - b._1, a._2 - b._2)

  private def len(v: P): Double = math.hypot(v._1, v._2)

  private def unit(v: P): P =
    val l = len(v); (v._1 / l, v._2 / l)

  private def degenerate(v: P): Boolean = len(v) <= 1e-9

  // The travel direction leaving a segment's start and arriving at its end; a control point on its endpoint falls
  // through to the next one, as the renderers do.
  private def startTangent(s: Seg): Option[P] =
    Seq(sub(s.c1, s.p0), sub(s.c2, s.p0), sub(s.p1, s.p0)).find(!degenerate(_)).map(unit)

  private def endTangent(s: Seg): Option[P] =
    Seq(sub(s.p1, s.c2), sub(s.p1, s.c1), sub(s.p1, s.p0)).find(!degenerate(_)).map(unit)

  /** The box of a path's outline — what a fill covers. */
  private def outline(path: Seq[Subpath]): Option[InkBounds] =
    val acc = new Acc
    for sp <- path; s <- sp.segs do
      acc.add(s.p0); acc.add(s.p1)
      if !s.line then
        for t <- stationary(s.p0._1, s.c1._1, s.c2._1, s.p1._1) do acc.add(at(s, t))
        for t <- stationary(s.p0._2, s.c1._2, s.c2._2, s.p1._2) do acc.add(at(s, t))
    acc.result

  /** The box a stroke of pen radius `w` (picture units) covers. Along each segment the stroke reaches `w` either
    * side of the path along its normal, so its edges are offset curves whose extremes lie at the path's own
    * extremes (where the normal is axis-aligned) and at the segments' ends; caps and joins add their own points. */
  private def strokeBounds(path: Seq[Subpath], w: Double, cap: LineCap, join: LineJoin): Option[InkBounds] =
    val acc = new Acc
    if w <= 0 then return None

    def disc(p: P): Unit =
      acc.add(p._1 - w, p._2); acc.add(p._1 + w, p._2); acc.add(p._1, p._2 - w); acc.add(p._1, p._2 + w)

    def across(p: P, t: P): Unit =
      acc.add(p._1 - w * t._2, p._2 + w * t._1); acc.add(p._1 + w * t._2, p._2 - w * t._1)

    for sp <- path do
      val segs = sp.segs.filter(s => startTangent(s).isDefined).toVector
      if segs.isEmpty then
        // A subpath of no length draws only a round cap's dot (and, for a square cap, Cairo's axis-aligned square).
        if cap == LineCap.Round then disc(sp.start)
        else if cap == LineCap.Square then
          acc.add(sp.start._1 - w, sp.start._2 - w); acc.add(sp.start._1 + w, sp.start._2 + w)
      else
        for s <- segs do
          across(s.p0, startTangent(s).get)
          across(s.p1, endTangent(s).get)
          if !s.line then
            for t <- stationary(s.p0._1, s.c1._1, s.c2._1, s.p1._1) do
              val p = at(s, t); acc.add(p._1 - w, p._2); acc.add(p._1 + w, p._2)
            for t <- stationary(s.p0._2, s.c1._2, s.c2._2, s.p1._2) do
              val p = at(s, t); acc.add(p._1, p._2 - w); acc.add(p._1, p._2 + w)

        def joinAt(p: P, tin: P, tout: P): Unit =
          join match
            case LineJoin.Round => disc(p)
            case LineJoin.Bevel =>
            case LineJoin.Miter =>
              val cross = tin._1 * tout._2 - tin._2 * tout._1
              val dot   = tin._1 * tout._1 + tin._2 * tout._2
              if math.abs(cross) > 1e-9 && dot > -1 + 1e-12 then
                val ratio = math.sqrt(2 / (1 + dot)) // miter length over line width
                if ratio <= MiterLimit then
                  val side = if cross > 0 then -1.0 else 1.0 // the outside of the turn
                  val nin  = (-tin._2, tin._1)
                  val nout = (-tout._2, tout._1)
                  val k    = side * w / (1 + nin._1 * nout._1 + nin._2 * nout._2)
                  acc.add(p._1 + k * (nin._1 + nout._1), p._2 + k * (nin._2 + nout._2))

        for i <- 0 until segs.length - 1 do joinAt(segs(i).p1, endTangent(segs(i)).get, startTangent(segs(i + 1)).get)

        if sp.closed then joinAt(segs.last.p1, endTangent(segs.last).get, startTangent(segs.head).get)
        else
          val (s0, t0) = (segs.head.p0, startTangent(segs.head).get)
          val (s1, t1) = (segs.last.p1, endTangent(segs.last).get)
          cap match
            case LineCap.Butt =>
            case LineCap.Round => disc(s0); disc(s1)
            case LineCap.Square =>
              across((s0._1 - w * t0._1, s0._2 - w * t0._2), t0)
              across((s1._1 + w * t1._1, s1._2 + w * t1._2), t1)
    acc.result
