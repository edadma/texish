package io.github.edadma.texish

import io.github.edadma.libcairo.{PdfMetadata, PdfOutline, PdfOutlineFlags, Tags, pdfSurfaceCreate}

import scala.collection.mutable

/** Renders the whole document onto a single Cairo PDF surface, one page per `showPage`, streaming to the file at
  * `output`. All drawing is inherited from [[CairoTypesetter]].
  */
class CairoPDFTypesetter(val output: String) extends CairoTypesetter:

  def init(width: Double, height: Double): Unit =
    surface = pdfSurfaceCreate(output, width, height)
    ctx = surface.create
    applyFontOptions()

  def createPageTarget: Any =
    val target = ensureInitializedForContent()
    // paint the page background under all content, as the image, SVG and Graphics2D backends do; a translucent or
    // transparent \pagecolor lets a compositor show through, while the default opaque white is the usual paper
    setColor(backgroundColor)
    ctx.paint()
    target

  def ejectPageTarget(): Unit = ctx.showPage()

  // A cairo tag attribute is a single-quoted string; a backslash or an apostrophe inside it is escaped by a backslash.
  private def quoted(s: String): String = "'" + s.replace("\\", "\\\\").replace("'", "\\'") + "'"

  // The PDF surface turns a tagged region into a real link annotation: the link's hotspot is the bounding box
  // of whatever is drawn between begin and end. A single-quoted uri attribute escapes any apostrophe in the URL.
  override def beginLink(uri: String): Unit = ctx.tagBegin(Tags.LINK, s"uri='${uri.replace("'", "%27")}'")
  override def endLink(): Unit              = ctx.tagEnd(Tags.LINK)

  // An internal link names a destination, which cairo resolves when the document is finished.
  override def beginLinkTo(dest: String): Unit = ctx.tagBegin(Tags.LINK, s"dest=${quoted(dest)}")

  // Each destination is placed once: a label written twice would otherwise name two destinations alike.
  private val anchors = mutable.HashSet[String]()

  override def anchor(name: String, x: Double, y: Double): Unit =
    if anchors.add(name) then
      ctx.tagBegin(Tags.DEST, s"name=${quoted(name)} x=$x y=${math.max(0.0, y)}")
      ctx.tagEnd(Tags.DEST)

  private val outline = mutable.ArrayBuffer[(Int, Int, String, String)]() // (seq, level, title, dest)

  override def outlineEntry(seq: Int, level: Int, title: String, dest: String): Unit =
    outline += ((seq, level, title, dest))

  private val info = mutable.LinkedHashMap[String, String]()

  override def setInfo(key: String, value: String): Unit = info(key) = value

  // The outline is built once every page has shipped, in document order: each item nests under the nearest item
  // before it at a shallower level, so chapters sit under their part and sections under their chapter. An item with
  // the same level and title as the one just before it is the same heading filed twice (an unnumbered chapter's
  // bookmark beside the contents line a document adds for it) and is listed once.
  private def writeOutline(): Unit =
    val open = mutable.Stack[(Int, Int)]() // (level, outline id)
    var last = Option.empty[(Int, String)]

    for (_, level, title, dest) <- outline.sortBy(_._1) if !last.contains((level, title)) do
      while open.nonEmpty && open.top._1 >= level do open.pop()
      val parent = if open.isEmpty then PdfOutline.ROOT else open.top._2
      val id     = surface.addOutline(parent, title, s"dest=${quoted(dest)}", PdfOutlineFlags.NONE)
      open.push((level, id))
      last = Some((level, title))

  private def writeInfo(): Unit =
    for (key, value) <- info if value.nonEmpty do
      key match
        case "title"    => surface.setMetadata(PdfMetadata.TITLE, value)
        case "author"   => surface.setMetadata(PdfMetadata.AUTHOR, value)
        case "subject"  => surface.setMetadata(PdfMetadata.SUBJECT, value)
        case "keywords" => surface.setMetadata(PdfMetadata.KEYWORDS, value)
        case "creator"  => surface.setMetadata(PdfMetadata.CREATOR, value)
        case _          =>

  def destroy(): Unit =
    writeOutline()
    writeInfo()
    destroyImages()
    ctx.destroy()
    surface.destroy()
