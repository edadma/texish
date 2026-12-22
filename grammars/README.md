# Bundled TextMate grammars

Every `<language>.tmLanguage.json` here is compiled into texish by the `EmbeddedGrammars`
sourceGenerator in `build.sbt` and is what `\code[<language>]` finds when no grammar file of that
name is on disk. Adding a language is adding its file; there is no other list to update.

## Third-party grammars

Each is the file Visual Studio Code ships, copied verbatim; its own `information_for_contributors`
and `version` fields name the upstream repository and commit it was converted from. All are MIT.

| File | Taken from | Upstream (the file's `version` field) | Licence |
|---|---|---|---|
| `bash.tmLanguage.json` | VS Code `extensions/shellscript` | jeff-hykin/better-shell-syntax `35020b0` | MIT |
| `c.tmLanguage.json` | VS Code `extensions/cpp/syntaxes/c.tmLanguage.json` at microsoft/vscode `a20760f3eac8efa4dfaa2604dc063f2244a7f7ac` | jeff-hykin/better-c-syntax `34712a6` | MIT, Copyright (c) 2019 Jeff Hykin |
| `java.tmLanguage.json` | VS Code `extensions/java/syntaxes/java.tmLanguage.json` at microsoft/vscode `a20760f3eac8efa4dfaa2604dc063f2244a7f7ac` | redhat-developer/vscode-java `28e5962` | MIT, Copyright (c) 2014 GitHub Inc. (derived from atom/language-java and textmate/java.tmbundle, whose licence permits copying, use, modification and distribution) |
| `json.tmLanguage.json` | VS Code `extensions/json` | microsoft/vscode-JSON.tmLanguage `9bd83f1` | MIT |
| `python.tmLanguage.json` | VS Code `extensions/python` | MagicStack/MagicPython `7d0f2b2` | MIT |

The licences are as VS Code's `cgmanifest.json` for each extension records them. C's grammar
includes `source.asm`, `source.arm`, `source.x86` and `source.x86_64` for inline assembly; texish
bundles none of those, so that one rule highlights nothing and everything else is unaffected.

The MIT licence, under which the copyright holders above grant these files:

> Permission is hereby granted, free of charge, to any person obtaining a copy of this software
> and associated documentation files (the "Software"), to deal in the Software without
> restriction, including without limitation the rights to use, copy, modify, merge, publish,
> distribute, sublicense, and/or sell copies of the Software, and to permit persons to whom the
> Software is furnished to do so, subject to the following conditions:
>
> The above copyright notice and this permission notice shall be included in all copies or
> substantial portions of the Software.
>
> THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING
> BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
> NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
> DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
> OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

## Written for texish

`algol`, `avin`, `b`, `bnf`, `clojure`, `erlang`, `fortran`, `go`, `haskell`, `lisp`, `prolog`, `rust`, `scala`, `scheme`, `simula`, `smalltalk`, `sml`, `sql`, `sysl` and `texish` were written here. `scheme` follows R7RS with SICP's
forms and `lisp` is Common Lisp after the HyperSpec; in both a special form is a keyword only where it
opens a list. `fortran` takes both the fixed form (FORTRAN II to 77: comment letters, labels, Hollerith
constants) and the free form, and `haskell` follows the Haskell 2010 Report. `sml` follows the Definition of
Standard ML (Revised); `smalltalk` is Smalltalk-80 as the Blue Book writes it; `simula` is Simula 67 in any
letter case, with all three comment forms (the words after `END` among them); `algol` is the ALGOL 60
Revised Report, its reserved words plain or stropped in quotes and its symbols in Unicode or ASCII; and `bnf`
is the report's own `<name> ::= …` notation. `go` follows the Go specification and `rust` the Rust Reference
(lifetimes, raw strings, nested block comments and macro calls included); `erlang` follows the Erlang
Reference Manual and `prolog` ISO Prolog with the common Edinburgh built-ins, both colouring the name a
clause defines; `clojure` colours a special form or core function only where it opens a list, as `lisp`
does; and `sql` is ISO SQL with the common PostgreSQL, MySQL and SQLite additions, its keywords in any
letter case. `avin` began as a copy of the avin
repository's own `editors/vscode/syntaxes/avin.tmLanguage.json`; it adds the contract words (`require`,
`ensure`, `old(…)`, `invariant`, `within`, `where`, `distinct type`, `opaque type`), the words
of actors and machines, `derive` and `select`, and colours a plain name
in a `${…}` hole as plain. `b` is Thompson and Ritchie's B,
after Ken Thompson's *Users' Reference to B* (1972) and Brian Kernighan's *A Tutorial
Introduction to the Language B*: its character constants hold up to four characters in single
quotes, and both they and strings take B's `*` escapes (`*n *t *0 *e *( *) ** *' *"`).
