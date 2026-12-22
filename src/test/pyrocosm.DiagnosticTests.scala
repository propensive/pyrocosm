                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃    Pyrocosm, version 0.1.0.                                                                      ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://propensive.dev/pyrocosm/                                                          ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package pyrocosm

// Excluded from the umbrella: `Channel` (anticipation), `Control` (coaxial), `Glyph` (phoenicia)
// and `Language` (cosmopolite), which would outrank this package's own definitions, since a
// wildcard import beats a package member declared in another file.
import soundness.{Channel as _, Control as _, Filter as _, Glyph as _, Language as _, Origin as _,
  Status as _, *}

import codepages.utf8Codepage
import dysasymptotics.{linearAccess, linearSize}
import discriminables.jsonByKindDiscriminable
import errorDiagnostics.emptyDiagnostics
import formatting.compactJsonFormatting
import formatting.indentedCssFormatting
import harlequin.Scala
import logging.silentLogging
import palettes.solarizedDarkGaugePalette
import strategies.throwUnsafely
import tableStyles.thickTableStyle
import termcapDefinitions.xtermTrueColorTermcap
import textMetrics.uniformMetric

// A diagnostic in a terminal: its ribbon, the link its line is, and the name of its file, given
// once above every diagnostic about it.
object DiagnosticTests extends Suite(m"Pyrocosm diagnostic tests"):
  def run(): Unit =
    val renderer = TerminalRenderer()

    def problem(file: Text, line: Int, message: Text, tone: Tone = Tone.Failure): Block =
      Block.Diagnostic
        ( tone, Block.Location(file, line, 5, t"/work"), List(Block.paragraph(message)) )

    val unadorned = TerminalRenderer(ribbons = false)

    test(m"a diagnostic's headline is its line and its message, without its file or a word"):
      unadorned.block(problem(t"Foo.scala", 2, t"Not found: x"), 80).map(_.plain)

    . assert(_ == List(t" ✗  2  Not found: x"))

    test(m"a diagnostic's headline is a ribbon of three grounds, in shades of its tone"):
      val diagnostic =
        Block.Diagnostic
          ( Tone.Failure, Block.Location(t"Foo.scala", 2), List(Block.paragraph(t"broken")),
            code = Bolts(Bolts.remote, 1, 3) )

      val line = renderer.block(diagnostic, 80).head.or(e"").render(xtermTrueColorTermcap)
      val (first, second, third) = renderer.theme.ribbon(Tone.Failure)

      List(first, second, third).map: (ground: Chroma) =>
        line.contains(t"48;2;${ground.red};${ground.green};${ground.blue}")

    . assert(_ == List(true, true, true))

    test(m"a ribbon is green for information, and yellow for a warning"):
      val theme = renderer.theme

      ( theme.ribbon(Tone.Info)(0) == theme.tone(Tone.Success),
        theme.ribbon(Tone.Warning)(0) == theme.tone(Tone.Warning) )

    . assert(_ == (true, true))

    test(m"a diagnostic's line is a link to the very place in its file"):
      renderer.block(problem(t"src/Foo.scala", 2, t"Not found: x"), 80).head.or(e"")
      . render(xtermTrueColorTermcap)

    . assert(_.contains(t"\e]8;;file:///work/src/Foo.scala#2:5\e\\"))

    test(m"an editor's own scheme is written from its template"):
      val zed = Editor(t"zed://file{path}:{line}:{column}")
      zed.link(Block.Location(t"src/My Foo.scala", 2, 5, t"/work"))

    . assert(_ == t"zed://file/work/src/My%20Foo.scala:2:5")

    test(m"a file known only by a relative path is not linked to"):
      Editor.default.link(Block.Location(t"src/Foo.scala", 2, 5))

    . assert(_ == Unset)

    test(m"diagnostics about one file stand under its name, which is given once"):
      val found: List[Block] =
        List
          ( problem(t"Foo.scala", 2, t"Not found: x"),
            problem(t"Foo.scala", 9, t"unused import", Tone.Warning),
            problem(t"Bar.scala", 4, t"Not found: y") )

      unadorned.blocks(found, 80).map(_.plain)

    . assert: lines =>
        lines ==
          List
            ( t"Foo.scala", t" ✗  2  Not found: x", t" △  9  unused import", t"", t"Bar.scala",
              t" ✗  4  Not found: y" )

    test(m"what a diagnostic says after its first line stands beneath, behind its bar"):
      val message: List[Inline] =
        List(Inline.Textual(t"Not found: x"), Inline.Break(), Inline.Textual(t"did you mean y?"))

      val diagnostic =
        Block.Diagnostic(Tone.Failure, Block.Location(t"Foo.scala", 2), List(Block.Paragraph(message)))

      unadorned.block(diagnostic, 80).map(_.plain)

    . assert(_ == List(t" ✗  2  Not found: x", t"▌ did you mean y?"))

    test(m"a headline too long for the line goes on beneath, under where it began"):
      val message = t"one two three four five six seven eight nine ten eleven twelve thirteen"
      unadorned.block(problem(t"Foo.scala", 2, message), 40).map(_.plain)

    . assert: lines =>
        lines.size == 3 && lines.at(Sec).lay(false)(_.starts(t"▌      ")) &&
          lines.all(_.length <= 40)

    test(m"a diagnostic's headline in a terminal has its bolt code before its message"):
      val diagnostic =
        Block.Diagnostic
          ( Tone.Failure, Block.Location(t"Foo.scala", 2), List(Block.paragraph(t"broken")),
            code = Bolts(Bolts.remote, 1, 3) )

      TerminalRenderer(ribbons = false).block(diagnostic, 60).map(_.plain)

    . assert(_ == List(t" ✗  2  ↯/f.8.1.3  broken"))

    test(m"the link a diagnostic's line is ends with the line's number"):
      val line: Text =
        renderer.block(problem(t"src/Foo.scala", 2, t"Not found: x"), 80).head.or(e"")
        . render(xtermTrueColorTermcap)

      // What is linked: the text from the link's opening to its close.
      val linked: Text =
        line.cut(t"#2:5\e\\").at(Sec).let(_.cut(t"\e]8;;\e\\").at(Prim)).or(t" ")

      (line.contains(t"\e]8;;\e\\"), linked.starts(t"2"), linked.contains(t" "))

    . assert(_ == (true, true, false))
