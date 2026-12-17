package io.github.edadma.texish.parser

import io.github.edadma.char_reader.CharReader
import io.github.edadma.texish.Bibtex

import scala.collection.immutable.VectorMap

/** `\readbibtex{file.bib}` — read a BibTeX database and give it back as data: a map from each entry's key to a map
  * of its fields, in file order. It is the one piece of the `bibliography` package that lives in the engine; how an
  * entry is cited and printed is written in the package.
  *
  * Each entry's map holds `key`; `kind`, its type filed under one name per family (`book`, `article`,
  * `inproceedings`, `incollection`, `thesis`, `web`, `manual`, `report`, `misc`, …); `entrytype`, the type as
  * written; every field the entry has, decoded from TeX markup to text (see [[Bibtex]]); and `authors` and
  * `editors`, the name lists split into sequences of `{first, von, last, jr}` maps, with `authorsothers` /
  * `editorsothers` set when the list ends "and others". A thesis gets `thesistype` ("PhD thesis", "Master's
  * thesis") unless it gave a `type`, and an `annote` field is also offered as `annotation`.
  *
  * The path is relative to the file the command is written in, as `\codefile`'s is. A file that cannot be read or
  * parsed is an error naming the line; a key defined twice is a warning, the first definition kept.
  */
object ReadBibtexPrimitive extends Primitive:
  def execute(proc: Processor, pos: CharReader): Unit =
    val dir  = proc.sourceDir
    val path = Value.display(proc.evalStringArgument(pos)).trim
    if path.isEmpty then proc.handler.error("\\readbibtex expects a file path", pos)
    val file =
      val p = io.github.edadma.path.Path(path)
      if p.isAbsolute then path else (io.github.edadma.path.Path(dir) / p).toPlatformString
    val text =
      try new String(java.nio.file.Files.readAllBytes(java.nio.file.Paths.get(file)), "UTF-8")
      catch case _: Exception => proc.handler.error(s"\\readbibtex: cannot read file '$path' (looked for $file)", pos)
    val entries =
      try Bibtex.parse(text, msg => proc.handler.warning(s"$path: $msg", pos))
      catch case e: Bibtex.ParseError => proc.handler.error(s"\\readbibtex{$path}: ${e.getMessage}", pos)

    valueResult(proc, Value.Map(entries.map(e => e.key -> ReadBibtexPrimitive.entryValue(e)).to(VectorMap)))

  private def nameValue(n: Bibtex.Name): Value =
    Value.Map(
      VectorMap(
        "first" -> Value.Text(n.first),
        "von"   -> Value.Text(n.von),
        "last"  -> Value.Text(n.last),
        "jr"    -> Value.Text(n.jr),
      ),
    )

  /** One entry as the document language sees it (see the object's comment). */
  def entryValue(e: Bibtex.Entry): Value =
    val m = VectorMap.newBuilder[String, Value]
    m += "key"       -> Value.Text(e.key)
    m += "kind"      -> Value.Text(Bibtex.kindOf(e.entryType))
    m += "entrytype" -> Value.Text(e.entryType)
    for (k, v) <- e.fields do m += k -> Value.Text(v)

    for (field, list) <- Seq("author" -> "authors", "editor" -> "editors") do
      val names  = e.names(field)
      val others = names.lastOption.exists(n => n.first.isEmpty && n.von.isEmpty && n.last == "others")
      m += list -> Value.Seq((if others then names.init else names).map(nameValue))
      if others then m += s"${list}others" -> Value.Bool(true)

    if !e.fields.contains("annotation") then e.fields.get("annote").foreach(a => m += "annotation" -> Value.Text(a))
    e.entryType match
      case "phdthesis"     => m += "thesistype" -> Value.Text(e.fields.getOrElse("type", "PhD thesis"))
      case "mastersthesis" => m += "thesistype" -> Value.Text(e.fields.getOrElse("type", "Master's thesis"))
      case "thesis"        => m += "thesistype" -> Value.Text(e.fields.getOrElse("type", "Thesis"))
      case _               =>
    Value.Map(m.result())
