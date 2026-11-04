package io.github.edadma.texish.opentype

/** An OpenType ClassDef table, read as a glyph → class function that defaults to class 0. Format 1 lists the
  * classes of a contiguous glyph range; format 2 assigns a class to each of several glyph ranges. */
object ClassDef:
  def parse(d: Array[Byte], off: Int): Int => Int =
    val c = ByteCursor(d, off)
    c.u16 match
      case 1 =>
        val start = c.u16
        val n     = c.u16
        val m     = scala.collection.mutable.HashMap.empty[Int, Int]
        for i <- 0 until n do
          val v = c.u16
          if v != 0 then m(start + i) = v
        (g: Int) => m.getOrElse(g, 0)
      case 2 =>
        val n = c.u16
        val m = scala.collection.mutable.HashMap.empty[Int, Int]
        for _ <- 0 until n do
          val s   = c.u16
          val e   = c.u16
          val cls = c.u16
          var g   = s
          while g <= e do { if cls != 0 then m(g) = cls; g += 1 }
        (g: Int) => m.getOrElse(g, 0)
      case _ => (_ => 0)

/** The advance adjustments one pair subtable gives a pair of glyphs: `first` is added to the first glyph's
  * advance (the ordinary kern), `second` to the second glyph's. */
final case class PairValue(first: Int, second: Int)

/** One pair-adjustment subtable. `lookup` answers None when the subtable does not apply to the pair, so the
  * next subtable of the same lookup is tried; Some (possibly zero) when it does, which ends the lookup. */
private sealed trait PairSubtable:
  def lookup(left: Int, right: Int): Option[PairValue]

// GPOS PairPos format 1, and the legacy `kern` table's format 0: an explicit list of glyph pairs. A first glyph
// the subtable covers whose partner it does not list leaves the pair to the next subtable.
private final class GlyphPairSubtable(pairs: scala.collection.Map[Long, PairValue]) extends PairSubtable:
  def lookup(left: Int, right: Int): Option[PairValue] = pairs.get((left.toLong << 16) | right.toLong)

// GPOS PairPos format 2: a matrix of values indexed by the classes of the two glyphs. A covered first glyph
// always takes its matrix entry, which for an unclassed second glyph (class 0) is usually zero — that is how a
// font stops an earlier, more general subtable from also kerning a pair.
private final class ClassPairSubtable(
    coverage: Map[Int, Int],
    class1: Int => Int,
    class2: Int => Int,
    class1Count: Int,
    class2Count: Int,
    values: Array[PairValue],
) extends PairSubtable:
  def lookup(left: Int, right: Int): Option[PairValue] =
    if !coverage.contains(left) then None
    else
      val c1 = class1(left)
      val c2 = class2(right)
      if c1 >= class1Count || c2 >= class2Count then None
      else Some(values(c1 * class2Count + c2))

/** A font's pair kerning: the lookups its OpenType `kern` feature names (GPOS lookup type 2, glyph-pair and
  * class-pair subtables, reached directly or through extension lookups), or — in a face whose GPOS carries
  * no `kern` feature — the pairs of its legacy `kern` table. Values are in font units; `unitsPerEm` converts.
  *
  * Only advances are adjusted; a pair's placement offsets and device tables (screen-pixel refinements) do
  * not move a glyph's pen and are not read. Lookups run in lookup-list order and their adjustments add up,
  * as a shaper running the `kern` feature applies them. */
final class PairKerning private (lookups: Array[Array[PairSubtable]], val unitsPerEm: Int):

  /** The adjustment each subtable list gives the pair `left`, `right`: the value of the first subtable in each
    * lookup that applies, summed over the lookups. */
  def pair(left: Int, right: Int): PairValue =
    var first  = 0
    var second = 0
    var li     = 0
    while li < lookups.length do
      val subs = lookups(li)
      var si   = 0
      var done = false
      while !done && si < subs.length do
        subs(si).lookup(left, right) match
          case Some(v) =>
            first += v.first
            second += v.second
            done = true
          case None => si += 1
      li += 1
    PairValue(first, second)

  /** The kern after each glyph of a run, in font units: entry `i` is added to the advance of glyph `i`, so it
    * is the space adjustment between glyph `i` and glyph `i + 1` (the last entry also carries a second-glyph
    * adjustment a font may give the final glyph). Null when every entry would be zero, the common case of a
    * run with no kerned pair, so callers can keep their unkerned path. */
  def adjustments(glyphs: Array[Int]): Array[Int] =
    var out: Array[Int] = null
    var i               = 0
    while i + 1 < glyphs.length do
      val v = pair(glyphs(i), glyphs(i + 1))
      if v.first != 0 || v.second != 0 then
        if out == null then out = new Array[Int](glyphs.length)
        out(i) += v.first
        out(i + 1) += v.second
      i += 1
    out

object PairKerning:

  /** The pair kerning of a font from its raw `GPOS` and `kern` tables, or None when it has neither a GPOS
    * `kern` feature with pair lookups nor a legacy `kern` table with pairs. */
  def from(gpos: Option[Array[Byte]], kern: Option[Array[Byte]], unitsPerEm: Int): Option[PairKerning] =
    val fromGpos = gpos.map(gposLookups).getOrElse(Array.empty[Array[PairSubtable]])
    val lookups  = if fromGpos.nonEmpty then fromGpos else kern.map(kernLookups).getOrElse(Array.empty[Array[PairSubtable]])
    if lookups.isEmpty then None else Some(new PairKerning(lookups, unitsPerEm))

  private def tagAt(d: Array[Byte], off: Int): String =
    String(Array((d(off) & 0xff).toChar, (d(off + 1) & 0xff).toChar, (d(off + 2) & 0xff).toChar,
      (d(off + 3) & 0xff).toChar))

  // ─── GPOS ────────────────────────────────────────────────────────────────────

  // The lookup indices of the `kern` feature, chosen through the script list the way a shaper does: the Latin
  // script's default language system, else the default script's, else the first script's. A font whose script
  // list names no `kern` feature that way still kerns by every `kern` feature record it has.
  private def kernLookupIndices(d: Array[Byte]): Seq[Int] =
    val c = ByteCursor(d, 0)
    c.u16; c.u16
    val scriptListOff  = c.u16
    val featureListOff = c.u16
    if featureListOff == 0 then return Seq.empty

    val fc        = ByteCursor(d, featureListOff)
    val featCount = fc.u16
    val features = Array.tabulate(featCount) { _ =>
      val tagOff = fc.pos
      fc.skip(4)
      (tagAt(d, tagOff), featureListOff + fc.u16)
    }
    def lookupsOf(fi: Int): Seq[Int] =
      if fi < 0 || fi >= features.length || features(fi)._1 != "kern" then Seq.empty
      else
        val lc = ByteCursor(d, features(fi)._2)
        lc.u16 // featureParams
        val n = lc.u16
        Seq.fill(n)(lc.u16)

    val viaScript: Seq[Int] =
      if scriptListOff == 0 then Seq.empty
      else
        val sc      = ByteCursor(d, scriptListOff)
        val nScript = sc.u16
        val scripts = Array.tabulate(nScript) { _ =>
          val tagOff = sc.pos
          sc.skip(4)
          (tagAt(d, tagOff), scriptListOff + sc.u16)
        }
        val chosen =
          scripts.find(_._1 == "latn").orElse(scripts.find(_._1 == "DFLT")).orElse(scripts.headOption)
        chosen match
          case None => Seq.empty
          case Some((_, scriptOff)) =>
            val defLangOff = ByteCursor(d, scriptOff).u16
            if defLangOff == 0 then Seq.empty
            else
              val lc = ByteCursor(d, scriptOff + defLangOff)
              lc.u16 // lookupOrder
              lc.u16 // requiredFeatureIndex
              val n = lc.u16
              Seq.fill(n)(lc.u16).flatMap(lookupsOf)

    val chosen = if viaScript.nonEmpty then viaScript else features.indices.flatMap(lookupsOf)
    chosen.distinct.sorted

  // The size in bytes of a ValueRecord of the given format: two bytes per set bit of the low eight.
  private def valueSize(format: Int): Int = Integer.bitCount(format & 0xff) * 2

  // The XAdvance of a ValueRecord at `off`, or 0 when its format carries none.
  private def xAdvance(d: Array[Byte], off: Int, format: Int): Int =
    if (format & 0x0004) == 0 then 0
    else
      val skip = Integer.bitCount(format & 0x0003) * 2
      ByteCursor(d, off + skip).i16

  private def gposLookups(d: Array[Byte]): Array[Array[PairSubtable]] =
    if d.length < 10 then return Array.empty
    val lookupListOff = ByteCursor(d, 8).u16
    if lookupListOff == 0 then return Array.empty
    val llc       = ByteCursor(d, lookupListOff)
    val lookupCnt = llc.u16
    val offsets   = Array.fill(lookupCnt)(lookupListOff + llc.u16)

    kernLookupIndices(d).filter(i => i >= 0 && i < lookupCnt).flatMap { li =>
      val l          = ByteCursor(d, offsets(li))
      val lookupType = l.u16
      l.u16 // lookupFlag: kerning runs over runs with no marks, so mark filtering never changes a pair
      val subCnt = l.u16
      val subs   = Array.fill(subCnt)(offsets(li) + l.u16)
      val parsed = subs.flatMap { so =>
        if lookupType == 2 then parsePairPos(d, so)
        else if lookupType == 9 then
          val c = ByteCursor(d, so)
          c.u16
          val extType = c.u16
          val extOff  = so + c.u32.toInt
          if extType == 2 then parsePairPos(d, extOff) else None
        else None
      }
      if parsed.isEmpty then None else Some(parsed)
    }.toArray

  private def parsePairPos(d: Array[Byte], off: Int): Option[PairSubtable] =
    val c        = ByteCursor(d, off)
    val format   = c.u16
    val coverage = Coverage.parse(d, off + c.u16)
    val vf1      = c.u16
    val vf2      = c.u16
    val size1    = valueSize(vf1)
    val size2    = valueSize(vf2)
    format match
      case 1 =>
        val setCount = c.u16
        val setOffs  = Array.fill(setCount)(off + c.u16)
        val pairs    = scala.collection.mutable.HashMap.empty[Long, PairValue]
        for (first, idx) <- coverage if idx < setCount do
          val sc  = ByteCursor(d, setOffs(idx))
          val cnt = sc.u16
          for _ <- 0 until cnt do
            val rec    = sc.pos
            val second = sc.u16
            val v      = PairValue(xAdvance(d, rec + 2, vf1), xAdvance(d, rec + 2 + size1, vf2))
            sc.skip(size1 + size2)
            pairs((first.toLong << 16) | second.toLong) = v
        Some(GlyphPairSubtable(pairs))
      case 2 =>
        val class1 = ClassDef.parse(d, off + c.u16)
        val class2 = ClassDef.parse(d, off + c.u16)
        val n1     = c.u16
        val n2     = c.u16
        val base   = c.pos
        val values = Array.tabulate(n1 * n2) { k =>
          val rec = base + k * (size1 + size2)
          PairValue(xAdvance(d, rec, vf1), xAdvance(d, rec + size1, vf2))
        }
        Some(ClassPairSubtable(coverage, class1, class2, n1, n2, values))
      case _ => None

  // ─── legacy `kern` ───────────────────────────────────────────────────────────

  // The format-0 horizontal kerning subtables of a `kern` table, in both its Microsoft layout (16-bit version
  // 0) and Apple's (32-bit version 1.0). Each subtable is its own lookup, so the pair values add, as the table
  // defines. Cross-stream and vertical subtables, and the minimum-value kind, are not kerning of the advance.
  private def kernLookups(d: Array[Byte]): Array[Array[PairSubtable]] =
    if d.length < 4 then return Array.empty
    val out   = scala.collection.mutable.ArrayBuffer.empty[Array[PairSubtable]]
    val c     = ByteCursor(d, 0)
    val major = c.u16
    if major == 0 then
      val nTables = c.u16
      var off     = 4
      for _ <- 0 until nTables do
        if off + 6 <= d.length then
          val sc = ByteCursor(d, off)
          sc.u16 // version
          val length   = sc.u16
          val coverage = sc.u16
          val format   = coverage >> 8
          if format == 0 && (coverage & 0x1) != 0 && (coverage & 0x6) == 0 then
            out += Array(GlyphPairSubtable(format0Pairs(d, off + 6)))
          off += length
    else if major == 1 then
      c.u16 // minor
      val nTables = c.u32.toInt
      var off     = 8
      for _ <- 0 until nTables do
        if off + 8 <= d.length then
          val sc       = ByteCursor(d, off)
          val length   = sc.u32.toInt
          val coverage = sc.u16
          if (coverage & 0xff) == 0 && (coverage & 0xe000) == 0 then
            out += Array(GlyphPairSubtable(format0Pairs(d, off + 8)))
          off += length
    out.filter(_.nonEmpty).toArray

  private def format0Pairs(d: Array[Byte], off: Int): scala.collection.Map[Long, PairValue] =
    val c      = ByteCursor(d, off)
    val nPairs = c.u16
    c.skip(6)
    val pairs = scala.collection.mutable.HashMap.empty[Long, PairValue]
    for _ <- 0 until nPairs do
      if c.pos + 6 <= d.length then
        val left  = c.u16
        val right = c.u16
        val value = c.i16
        if value != 0 then pairs((left.toLong << 16) | right.toLong) = PairValue(value, 0)
    pairs
