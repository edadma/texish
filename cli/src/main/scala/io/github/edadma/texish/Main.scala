package io.github.edadma.texish

import io.github.edadma.libcairo.Surface
import io.github.edadma.texish.parser.{Processor, TypesetterHandler, registerTypesettingPrimitives}

import scopt.OParser

import scala.io.Source
import scala.scalanative.posix.unistd.isatty

/** Command-line entry point. Reads a texish source document (from a file or standard input), runs it
  * through the parser over a Cairo backend, and writes the result as a PDF or one PNG per page.
  */

/** What `texish --version` prints. `BuildVersion` is generated from `ThisBuild / version` (build.sbt),
  * so the binary cannot report a version the build did not set — as a literal here, this still read
  * 0.26.0 in the 0.27.0 release.
  */
private val Version = BuildVersion

private case class Config(
    input: Option[String] = None,
    output: Option[String] = None,
    typ: String = "pdf",
    paper: String = "letter",
    resolution: String = "hd",
    writeLabels: Option[String] = None,
)

private def fail(msg: String): Nothing =
  Console.err.println(s"texish: $msg")
  sys.exit(1)

@main def run(args: String*): Unit =
  // Before anything constructs a typesetter: a packaged texish carries its fonts and packages beside its own
  // binary, and finding them is what lets an installed copy set Devanagari or draw a diagram with nothing
  // configured — no wrapper script, no environment variable.
  Install.configure()

  val builder = OParser.builder[Config]
  val parser =
    import builder.*
    OParser.sequence(
      programName("texish"),
      head("texish", Version),
      arg[String]("<input file>")
        .optional()
        .action((x, c) => c.copy(input = Some(x)))
        .text("texish source to typeset; reads standard input if omitted"),
      opt[String]('o', "output")
        .valueName("<file>")
        .action((x, c) => c.copy(output = Some(x)))
        .text("output path (default: the input file's path with the output extension, or out)"),
      opt[String]('t', "type")
        .valueName("<pdf | png>")
        .action((x, c) => c.copy(typ = x))
        .validate {
          case "pdf" | "png" => success
          case _             => failure("only 'pdf' or 'png' are allowed as output types")
        }
        .text("output type (default: pdf)"),
      opt[String]('p', "paper")
        .valueName("<name | WxH>")
        .action((x, c) => c.copy(paper = x))
        .validate(x => paperProblem(x).fold(success)(failure))
        .text("paper size (default: letter)"),
      opt[String]('r', "resolution")
        .valueName("<sd | hd | fhd | dpi>")
        .action((x, c) => c.copy(resolution = x))
        .validate {
          case "sd" | "hd" | "fhd"                        => success
          case n if n.toDoubleOption.exists(_ > 0)        => success
          case _ => failure("resolution must be 'sd', 'hd', 'fhd', or a positive DPI number")
        }
        .text("PNG device resolution: a named size or a DPI number (72 = one pixel per point; default: hd)"),
      opt[String]("write-labels")
        .valueName("<file>")
        .action((x, c) => c.copy(writeLabels = Some(x)))
        .text(
          "also write every label the document declares, as \\newlabel lines, to <file> — for a document holding part " +
            "of the work (a fascicle) to \\include, so its references to the rest still print",
        ),
      help("help").text("prints this usage text"),
      version("version").text("prints the current version"),
    )

  OParser.parse(parser, args, Config()) match
    case Some(config) =>
      // A mistake in the document is reported as a message, not a stack trace; anything else is the engine's own
      // failure and keeps its trace, which is what a bug report needs.
      try render(config)
      catch case e: TexishException => fail(sourceErrorMessage(config.input, e))
    case None => sys.exit(1)

/** How a source error reads on the command line: the document, then the engine's message, which already carries
  * the line and column and the offending source line with a caret under the column. */
private[texish] def sourceErrorMessage(input: Option[String], e: TexishException): String =
  s"${input.getOrElse("<stdin>")}: ${e.getMessage}"

private def render(config: Config): Unit =
  val source =
    config.input match
      case Some(path) =>
        val f = new java.io.File(path)

        if !f.exists then fail(s"file '$path' not found")
        else if !f.isFile then fail(s"'$path' is not a regular file")
        else if !f.canRead then fail(s"file '$path' is not readable")
        else
          val src = Source.fromFile(f)

          try src.mkString
          finally src.close()
      case None =>
        if isatty(0) == 1 then fail("no input file given and standard input is a terminal")
        Source.stdin.mkString

  val base = defaultOutputBase(config.input, config.output)

  // Resolve \use packages relative to the document's own directory (and the directories of modules it loads).
  val baseDir =
    config.input.flatMap(p => Option(new java.io.File(p).getAbsoluteFile.getParent)).getOrElse(".")

  config.typ match
    case "pdf" =>
      renderPdf(source, ensureExtension(base, "pdf"), config.paper, baseDir, config.input.orNull, config.writeLabels)
    case "png" =>
      renderPng(source, base, config.paper, config.resolution, baseDir, config.input.orNull, config.writeLabels)

/** Write the final pass's labels as a labels file (`--write-labels`). */
private def writeLabelsFile(t: Typesetter, file: Option[String]): Unit =
  for f <- file do
    val w = new java.io.PrintWriter(f, "UTF-8")
    try w.print(t.references.labelsFile)
    finally w.close()
    println(s"wrote $f")

/** Build a typesetter, feed it the document, and flush it. The engine ships only primitives; higher-level
  * macros (logos, sectioning, lists, …) come from a format the document includes itself. */
private def typeset(t: Typesetter, source: String, baseDir: String = ".", sourceName: String | Null = null): Unit =
  val handler = new TypesetterHandler(t)
  val proc    = new Processor(handler)

  registerTypesettingPrimitives(proc, handler)
  proc.setBaseDir(baseDir)
  proc.setSourceName(sourceName)
  proc.process(source)
  t.end()

private[texish] def renderPdf(
    source: String,
    output: String,
    paper: String,
    baseDir: String = ".",
    sourceName: String | Null = null,
    writeLabels: Option[String] = None,
): Unit =
  val t =
    try
      Passes.untilStable() { () =>
        val t      = new CairoPDFTypesetter(output)
        val (w, h) = paperDimensions(paper, t)

        // The command-line tool is the full texish: whatever families the installation's font tree has, a
        // document can name. Where there is no tree this registers nothing and costs nothing, and a document
        // naming a family it would have supplied is told so rather than being left to guess.
        t.loadBundledCatalogue()

        t.resizePaper(w, h)
        t
      }(typeset(_, source, baseDir, sourceName))
    catch
      case e: TexishException =>
        // The PDF surface opened the output file before the error; left behind, an empty or stale PDF beside
        // the source passes for a rendered one.
        new java.io.File(output).delete()
        throw e

  writeLabelsFile(t, writeLabels)
  t.destroy()
  println(s"wrote $output")

private[texish] def renderPng(
    source: String,
    base: String,
    paper: String,
    resolution: String,
    baseDir: String = ".",
    sourceName: String | Null = null,
    writeLabels: Option[String] = None,
): Unit =
  val dpi =
    resolution match
      case "sd"  => 96.0
      case "hd"  => 150.0
      case "fhd" => 300.0
      case n     => n.toDouble // a bare number is a DPI; validated positive at the CLI (72 = 1px per point)

  val t = Passes.untilStable() { () =>
    val t      = new CairoImageTypesetter(dpi)
    val (w, h) = paperDimensions(paper, t)

    t.loadBundledCatalogue() // as in renderPdf: the tool offers every family the installation has

    t.resizePaper(w, h)
    t
  }(typeset(_, source, baseDir, sourceName))

  writeLabelsFile(t, writeLabels)

  // each shipped page is its own ARGB32 surface; write one PNG per page
  val pages = t.getDocument.printedPages

  pages.zipWithIndex.foreach { case (page, i) =>
    val name    = if pages.length == 1 then ensureExtension(base, "png") else s"${stripExtension(base)}_${i + 1}.png"
    val surface = page.asInstanceOf[Surface]

    surface.writeToPNG(name)
    surface.destroy() // a shipped surface belongs to us once we have it
    println(s"wrote $name")
  }

  t.destroy()

/** Why `--paper` cannot take `name`, or None when it can: every size `\geometry paper:` accepts, the named sheets
  * and any `<width>x<height>`, is accepted here too. */
private[texish] def paperProblem(name: String): Option[String] =
  if Typesetter.paperSize(name).isDefined then None
  else
    Some(
      s"paper size must be one of ${Typesetter.paperNames.mkString(", ")}, " +
        "or <width>x<height> in inches with an optional unit (6x9, 148x210mm)",
    )

/** Paper dimensions in the engine's point space, using the typesetter's own unit constants. */
private def paperDimensions(paper: String, t: Typesetter): (Double, Double) =
  // the same named-size table the \geometry primitive uses, so the CLI flag and the in-document command agree
  t.paperSize(paper).getOrElse(sys.error(s"unknown paper size: $paper")) // unreachable: the CLI validates --paper

/** The output base path: an explicit `-o` wins; otherwise the input file's own path with its extension dropped
  * but its directory kept, so the result lands beside the source rather than in the current directory; with no
  * input file (reading stdin) it is "out".
  */
private[texish] def defaultOutputBase(input: Option[String], output: Option[String]): String =
  output.getOrElse(
    input.map { p =>
      val f    = new java.io.File(p)
      val name = stripExtension(f.getName)
      Option(f.getParentFile).map(d => new java.io.File(d, name).getPath).getOrElse(name)
    }.getOrElse("out"),
  )

/** `name` without its file extension. Only the last path segment is looked at: a dot in a directory name
  * (`~/.cache/out`) is not an extension, and treating it as one wrote the pages of `-o ~/.cache/out` to `~/_1.png`.
  * A leading dot (`.hidden`) is a name, not an extension, as before. */
private[texish] def stripExtension(name: String): String =
  val slash = name.lastIndexOf('/')
  val dot   = name.lastIndexOf('.')
  if dot > slash + 1 then name.substring(0, dot) else name

private[texish] def ensureExtension(name: String, ext: String): String =
  if name.toLowerCase.endsWith(s".$ext") then name else s"$name.$ext"
