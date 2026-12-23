package io.github.edadma.texish.parser

import io.github.edadma.texish.{HeadlessTypesetter, Passes}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.{Files, Path}
import scala.collection.mutable.ArrayBuffer

/** The `bibliography` package (packages/bibliography.texish) over the `\readbibtex` primitive: citations in both
  * styles, labels that resolve across passes, the list of cited (or all) entries, back-references, annotations,
  * and a key missing from the database shown and warned about rather than failing.
  */
class BibliographyTests extends AnyFreeSpec with Matchers:

  private class RecordingTypesetter extends HeadlessTypesetter:
    val sheets = ArrayBuffer(new ArrayBuffer[String])
    val lines  = collection.mutable.LinkedHashMap[(Int, Double), String]()
    override def drawString(text: String, x: Double, y: Double): Unit =
      sheets.last += text
      lines((sheets.size, y)) = lines.getOrElse((sheets.size, y), "") + text
    override def ejectPageTarget(): Unit = sheets += new ArrayBuffer[String]

  private val bib =
    """@book{sicp, author = {Harold Abelson and Gerald Jay Sussman},
      |  title = {Structure and Interpretation of Computer Programs}, publisher = {MIT Press},
      |  address = {Cambridge, MA}, year = 1985,
      |  annotation = {SICPNOTE}}
      |@book{sicpb, author = {Abelson, Harold and Sussman, Gerald Jay}, title = {Zeta Notes},
      |  publisher = {MIT Press}, year = 1985}
      |@book{htdp, author = {Felleisen, Matthias and Findler, Robert Bruce and Flatt, Matthew},
      |  title = {How to Design Programs}, edition = {2}, publisher = {MIT Press}, year = 2018}
      |@book{knuth, author = {Knuth, Donald E.}, title = {Fundamental Algorithms},
      |  series = {The Art of Computer Programming}, volume = 1, publisher = {Addison-Wesley}, year = 1968}
      |@article{hoare, author = {Hoare, C. A. R.}, title = {An Axiomatic Basis for Computer Programming},
      |  journal = {Communications of the ACM}, volume = 12, number = 10, pages = {576--580}, year = 1969}
      |@misc{uncited, author = {Nobody, Anne}, title = {Never Cited}, year = 2000}
      |""".stripMargin

  private def database(entries: String): String =
    val f: Path = Files.createTempFile("texish-bib", ".bib")
    Files.write(f, entries.getBytes("UTF-8"))
    f.toFile.deleteOnExit()
    f.toString

  private lazy val bibFile: String = database(bib)

  private var lastLines = Seq.empty[String]

  /** The lines a citation of `k` and of `o` is set in at the measure `w`, without their spaces. */
  private def citeLines(w: Int, file: String): Seq[String] =
    run(s"\\set hsize {$w}As \\citet{k} say, and as \\citet{o} say, so it is.\n\n\\printbibliography", "{authoryear}", file = file)
    lastLines

  /** Run a document to a fixed point; each sheet's drawn text with the spaces removed. */
  private def run(body: String, style: String = "authoryear", format: String = "document", file: String = bibFile): Seq[String] =
    var out = Seq.empty[String]

    Console.withOut(new java.io.ByteArrayOutputStream) {
      Console.withErr(new java.io.ByteArrayOutputStream) {
        Passes.untilStable() { () => new RecordingTypesetter } { case t: RecordingTypesetter =>
          val handler = new TypesetterHandler(t)
          val proc    = new Processor(handler)
          registerTypesettingPrimitives(proc, handler)
          if format != "document" then t.document = new io.github.edadma.texish.DocumentMode(t)
          proc.process(
            s"\\use{$format}\n\\use{bibliography}\n\\bibliographydata{$file}\n\\bibliographystyle$style\n$body\n",
          )
          t.end()
          out = t.sheets.map(_.mkString.replace(" ", "")).toSeq.filter(_.nonEmpty)
          lastLines = t.lines.values.map(_.replace(" ", "")).toSeq
        }
      }
    }

    out

  /** The drawn text of every sheet, joined, with hyphens removed so a word hyphenated at a line end still matches. */
  private def text(body: String, style: String = "{authoryear}"): String =
    run(body, style).mkString("|").replace("-", "")

  "the database is read into a map of entries with decoded fields and split names" in {
    val t = text(
      "\\set e {\\mapget bibdb {hoare}}\\set a {\\nth{\\e.authors}{1}}[\\bibput{\\e.kind}][\\bibput{\\e.pages}][\\bibput{\\a.first}]",
    )
    t should include("[article][576–580][C.A.R.]")
  }

  "author-year: citet, citep, a note, several keys, same authors compressed, et al." in {
    val t = text(
      "A \\citet{sicp} B \\citep[p.~12]{knuth} C \\cite{sicp hoare} D \\citet{htdp} E \\cite{knuth, hoare}\n\n\\printbibliography",
    )
    // sicpb shares sicp's authors and year but is not cited, so it is not in the list and no "a" is needed
    t should include("AAbelsonandSussman(1985)B")
    t should include("B(Knuth1968,p.")
    t should include("12)C")
    t should include("C(AbelsonandSussman1985;Hoare1969)D")
    t should include("DFelleisenetal.(2018)E")
    t should include("E(Knuth1968;Hoare1969)")
  }

  "author-year: two works alike in authors and year are told apart as a and b, in citations and the list" in {
    val t = text("\\cite{sicp sicpb}\n\n\\printbibliography")
    t should include("(AbelsonandSussman1985a,1985b)")
    t should include("Abelson,Harold,andGeraldJaySussman.1985a.StructureandInterpretationofComputerPrograms.")
    t should include("Abelson,Harold,andGeraldJaySussman.1985b.ZetaNotes.")
  }

  "the list holds only what was cited, sorted by author then year, formatted by kind" in {
    val t = text("\\cite{knuth hoare htdp}\n\n\\printbibliography")
    t should not include "NeverCited"
    t should not include "Structure"
    val list = t.substring(t.indexOf("References"))
    list.indexOf("Felleisen") should be < list.indexOf("Hoare")
    list.indexOf("Hoare") should be < list.indexOf("Knuth")
    t should include("Felleisen,Matthias,RobertBruceFindler,andMatthewFlatt.2018.HowtoDesignPrograms.2nded.MITPress.")
    t should include("Hoare,C.A.R.1969.“AnAxiomaticBasisforComputerProgramming.”CommunicationsoftheACM12(10):576–580.")
    t should include("Knuth,DonaldE.1968.FundamentalAlgorithms.Vol.1ofTheArtofComputerProgramming.AddisonWesley.")
  }

  "numeric: sorted by author, numbers in brackets, citet names the authors, the year last in the entry" in {
    val t = text("A \\cite{knuth hoare} B \\citet[ch.~2]{sicp}\n\n\\printbibliography", "{numeric}")
    t should include("A[2,3]B")
    t should include("BAbelsonandSussman[1,ch.")
    t should include("2]")
    t should include("[1]Abelson,Harold,andGeraldJaySussman.StructureandInterpretationofComputerPrograms.Cambridge,MA:MITPress,1985.")
    t should include("[2]Hoare,C.A.R.“AnAxiomaticBasisforComputerProgramming.”CommunicationsoftheACM12,no.10(1969):576–580.")
  }

  "numeric in citation order numbers the entries as they are first cited" in {
    val t = text("A \\cite{knuth} B \\cite{hoare sicp}\n\n\\printbibliography", "[citation]{numeric}")
    t should include("A[1]B[2,3]")
    t should include("[1]Knuth")
    t should include("[3]Abelson")
  }

  "a list set before its citations is complete, and its labels resolve" in {
    val t = text("\\printbibliography\n\nA \\cite{hoare}", "{numeric}")
    t should include("[1]Hoare")
    t should include("A[1]")
  }

  "all, annotations, backrefs and a title" in {
    val t = text(
      "\\cite{sicp}\n\n\\newpage\n\\cite{sicp}\n\n\\printbibliography[all annotations backrefs][Further reading]",
    )
    t should include("Furtherreading")
    t should include("NeverCited")
    t should include("SICPNOTE")
    t should include("Citedonpages1–2.")
  }

  "a bibliography with nothing cited prints nothing, not even its heading" in {
    val t = text("Some text.\n\n\\printbibliography\n\nMore text.")
    t should include("Sometext.")
    t should include("Moretext.")
    t should not include "References"
  }

  "in a book, an empty bibliography opens no page of its own" in {
    val sheets = run("\\mainmatter\n\\chapter{One}\nSome text.\n\n\\printbibliography", "{authoryear}", "book")
    sheets.mkString should not include "Bibliography"
    sheets.mkString should not include "References"
    sheets.size shouldBe 1
  }

  "[all] lists the database even when nothing is cited" in {
    text("Text.\n\n\\printbibliography[all]") should include("References")
  }

  /** The reference list for one entry with the given fields. */
  private def listed(fields: String): String =
    run("Text.\n\n\\printbibliography[all]", "{authoryear}", file = database(s"@misc{k, title = {T}, year = 2000, $fields}")).mkString

  "a ~ in a url is a character of the address, wherever it stands" in {
    listed("url = {https://e.org/~mfb21/x/}") should include("https://e.org/~mfb21/x/.")
    listed("url = {https://e.org/a~b//~~c/d~}") should include("https://e.org/a~b//~~c/d~.")
    listed("url = {~a}") should include("~a.")
  }

  "a ~ in a doi is a character of the address" in {
    listed("doi = {10.1000/~x~y}") should include("https://doi.org/10.1000/~x~y.")
  }

  "the other characters with a meaning in texish or BibTeX are set in an address as written" in {
    listed("url = {https://e.org/a%20b_c#d&e=$f^g--h---i''j``k?x={y}}") should
      include("https://e.org/a%20b_c#d&e=$f^g--h---i''j``k?x={y}.")
  }

  "a ~ in prose is still a tie beside an address that has one" in {
    val t = listed("note = {How Plan~9 began}, url = {https://e.org/~p}")
    t should include("https://e.org/~p.")
    t.replace("\u00a0", "") should include("HowPlan9began.")
  }

  "a ~ in an address inside a note is a character of the address" in {
    val t = listed("howpublished = {\\url{https://e.org/~h/a--b}}, note = {See~\\url{https://e.org/~n}}")
    t should include("https://e.org/~h/a--b.")
    t should include("Seehttps://e.org/~n.")
    listed("note = {\\url{https://e.org/a---b--}, pp.~3--4}") should include("https://e.org/a---b--,pp.3–4.")
  }

  "a name and its et al. are never parted, and no ~ is printed" in {
    val db = database("@misc{k, author = {Ann Aye and Bo Bee and Cy Cee}, title = {T}, year = 2000}\n" +
      "@misc{o, author = {Di Dee and others}, title = {U}, year = 2001}")
    val t = run("A \\citet{k} B \\citep{o}\n\n\\printbibliography", "{authoryear}", file = db).mkString
    t should include("AAyeetal.(2000)B(Deeetal.2001)")
    t should include("Dee,Di,etal.2001.")
    t should not include "~"
    for w <- 60 to 160 by 4 do
      withClue(s"at $w: ") {
        val lines = citeLines(w, db)
        lines.count(_.contains("Ayeetal.")) shouldBe 1
        lines.count(_.contains("Deeetal.")) shouldBe 1
      }
  }

  "an unknown key is shown, not fatal" in {
    val t = text("A \\cite{nosuch} B \\citet{sicp nosuch}\n\n\\printbibliography")
    t should include("A(nosuch?)B")
    t should include("BAbelsonandSussman(1985);nosuch?")
  }

  "without the package, thebibliography and its cite are unchanged" in {
    var out = Seq.empty[String]
    Console.withOut(new java.io.ByteArrayOutputStream) {
      Passes.untilStable() { () => new RecordingTypesetter } { case t: RecordingTypesetter =>
        val handler = new TypesetterHandler(t)
        val proc    = new Processor(handler)
        registerTypesettingPrimitives(proc, handler)
        proc.process(
          "\\use{document}\nA \\cite{k}\n\n\\begin{thebibliography}\n\\bibitem{k} Knuth.\n\\end{thebibliography}\n",
        )
        t.end()
        out = t.sheets.map(_.mkString.replace(" ", "")).toSeq.filter(_.nonEmpty)
      }
    }
    out.mkString should include("A[1]")
  }
