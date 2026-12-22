package io.github.edadma.texish

import java.io.File
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

/** `tools/brew-formula.sh`, run with a stand-in `curl` that serves a release lacking the assets it is told to lack. */
class BrewFormulaTests extends AnyFreeSpec with Matchers:

  private val assets = Seq("macos-arm64", "linux-x86_64", "linux-arm64", "share.tar.gz.sha256")

  /** The script's exit code, what it said, and the formula it wrote, if it wrote one. */
  private def run(missing: String*): (Int, String, Option[String]) =
    val dir  = Files.createTempDirectory("brew-formula")
    val curl = dir.resolve("curl")
    val out  = dir.resolve("texish.rb")
    val log  = dir.resolve("log")
    try
      val cases = missing.map(m => s"  *-$m) exit 22 ;;\n").mkString
      Files.write(
        curl,
        s"""#!/bin/sh
           |for url in "$$@"; do :; done
           |case $$url in
           |$cases  *.sha256) echo "${"a" * 64}  share" ;;
           |  *) echo "$$url" ;;
           |esac
           |""".stripMargin.getBytes(UTF_8),
      )
      curl.toFile.setExecutable(true)
      val pb = new ProcessBuilder("sh", "tools/brew-formula.sh", "1.2.3", "-o", out.toString)
      pb.environment.put("PATH", s"$dir${File.pathSeparator}${System.getenv("PATH")}")
      pb.redirectErrorStream(true).redirectOutput(log.toFile)
      val code = pb.start().waitFor()
      (code, read(log), Option.when(Files.exists(out))(read(out)))
    finally
      Seq(curl, out, log).foreach(Files.deleteIfExists(_))
      Files.delete(dir)

  private def read(p: Path): String = new String(Files.readAllBytes(p), UTF_8)

  "a release with all its assets gives a formula with every marker filled in" in {
    val (code, said, formula) = run()
    withClue(said) { code shouldBe 0 }
    formula.get should include("version \"1.2.3\"")
    formula.get should include("a" * 64)
    formula.get should not include "\"REPLACE_"
  }

  "a release lacking an asset gives no formula, and the asset is named" in {
    for a <- assets do
      withClue(s"$a: ") {
        val (code, said, formula) = run(a)
        code should not be 0
        said should include(s"texish-1.2.3-$a")
        formula shouldBe None
      }
  }

  "every asset lacking is named, not the first alone" in {
    val (code, said, formula) = run(assets*)
    code should not be 0
    for a <- assets do said should include(s"texish-1.2.3-$a")
    formula shouldBe None
  }
