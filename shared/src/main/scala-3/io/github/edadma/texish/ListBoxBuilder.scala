package io.github.edadma.texish

import scala.language.postfixOps

//import pprint.pprintln

abstract class ListBoxBuilder extends Builder:
  protected val measure: Box => Double
  protected val skip: Double => Box
  protected var toSize: Double | Null
  // `to` fixes the final size absolutely; `spread` adds to the natural size (the box stretches/shrinks by this
  // much). At most one is set; `to` wins if both somehow are.
  protected var spread: Double | Null = null
  protected val wrap: Seq[Box] => Box

  def size: Double = boxes map measure sum

  /** Where in the source this box began: warnings about it say so. A paragraph moves it back to the start of the
    * paragraph for the lines it builds. */
  var origin: SourceLoc | Null = t.sourceLocation

  /** Words that place the box in what built it, appended to its warnings ("" for an explicit box). */
  var context: String = ""

  /** Set when the caller has already reported why the box cannot fit (a line holding one item wider than the
    * measure), so the box's own overfull warning would only say the same thing again. */
  var overflowReported: Boolean = false

  // The box as TeX names it, and the words for too much and too little along its main axis.
  protected def boxName: String     = if isInstanceOf[HorizontalMode] then "\\hbox" else "\\vbox"
  protected def excessWord: String  = if isInstanceOf[HorizontalMode] then "wide" else "tall"
  protected def deficitWord: String = if isInstanceOf[HorizontalMode] then "narrow" else "short"

  def result: Box =
    toSize match
      case s: Double => wrap(buildTo(s))
      case null =>
        spread match
          case sp: Double => wrap(buildTo((boxes map measure sum) + sp))
          case null       => wrap(build)

  protected def build: Seq[Box] =
    boxes map {
      case lg: LeaderGlue => lg.setTo(lg.naturalSize)
      case g: Glue        => skip(g.naturalSize)
      case b              => b
    } toSeq

  /** Set the glue so the box reaches the target size — TeX's glue-setting rules.
    *
    * All of the excess (or deficit) goes to the glue at the highest infinity order that can absorb it; glue at other
    * orders is set to its natural size. Stretching is unbounded (an underfull box is merely ugly), but finite shrink
    * is a hard limit: glue never shrinks past it, and the box is reported overfull by the amount that didn't fit.
    */
  protected def buildTo(size: Double): Seq[Box] =
    val naturalSize = boxes map measure sum
    val delta       = size - naturalSize

    val glue = boxes.zipWithIndex.collect { case (g: Glue, idx) => (g, idx) }

    // replace every Glue with a fixed skip of the given size — a leader becomes a box that fills that width
    def setGlue(f: Glue => Double): Unit =
      glue.foreach((g, idx) =>
        boxes(idx) = g match
          case lg: LeaderGlue => lg.setTo(f(g))
          case _              => skip(f(g)),
      )

    var reported = false

    val name = boxName

    def warn(msg: String): Unit =
      if !overflowReported then t.warnAt(s"$msg$context", origin)
      reported = true

    def tooBig(by: Double): String   = f"overfull $name (${by}%.2fpt too $excessWord)"
    def tooSmall(by: Double): String = f"underfull $name (${by}%.2fpt too $deficitWord, no glue can stretch)"

    if glue.isEmpty then
      // No glue to stretch or shrink. Underfull: pad to the target so the box reaches its declared size with the
      // content left-aligned, as an underfull \hbox/\vbox to: does in TeX (and as table columns rely on to line
      // up cells whose template has no \hfil). Overfull: nothing can shrink, so report the overflow.
      if delta > 1e-6 then boxes += skip(delta)
      else if delta < -1e-6 then warn(tooBig(-delta))
    else if math.abs(delta) <= 1e-6 then setGlue(_.naturalSize)
    else if delta > 0 then
      glue.collect { case (g, _) if g.stretch > 0 => g.stretchOrder }.maxOption match
        case None =>
          warn(tooSmall(delta))
          setGlue(_.naturalSize)
        case Some(order) =>
          val total = glue.collect { case (g, _) if g.stretchOrder == order => g.stretch }.sum
          val r     = delta / total
          setGlue(g => if g.stretchOrder == order then g.naturalSize + r * g.stretch else g.naturalSize)
    else
      glue.collect { case (g, _) if g.shrink > 0 => g.shrinkOrder }.maxOption match
        case None =>
          warn(tooBig(-delta))
          setGlue(_.naturalSize)
        case Some(order) =>
          val total = glue.collect { case (g, _) if g.shrinkOrder == order => g.shrink }.sum
          if order == 0 && -delta > total then
            // finite shrink is a hard limit: set glue at maximum shrink and report the overflow
            warn(tooBig(-delta - total))
            setGlue(g => g.naturalSize - (if g.shrinkOrder == 0 then g.shrink else 0))
          else
            val r = -delta / total
            setGlue(g => if g.shrinkOrder == order then g.naturalSize - r * g.shrink else g.naturalSize)

    // safety net: if the glue was set correctly the box is exactly on target unless already reported
    val finalSize = boxes map measure sum

    if !reported && math.abs(finalSize - size) > 1e-3 then
      t.warnAt(f"$name came out ${finalSize}%.2fpt but was asked to be ${size}%.2fpt$context", origin)

    boxes.toList

  override def toString: String = s"${getClass.getName}(${boxes.mkString(", ")})"
