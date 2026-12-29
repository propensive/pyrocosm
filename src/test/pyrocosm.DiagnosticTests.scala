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

    // A report is printed in a manner (`Manner`), by `Reports`, which decides what each block
    // becomes and which stream it is printed on.
    suite(m"A report in each manner"):
      val coded: Block.Diagnostic =
        Block.Diagnostic
          ( Tone.Failure, Block.Location(t"src/Foo.scala", 2, 5, t"/work"),
            List(Block.paragraph(t"Not found: x")), code = Bolts(Bolts.remote, 1, 3) )

      val caution: Block.Diagnostic =
        Block.Diagnostic
          ( Tone.Warning, Block.Location(t"src/Foo.scala", 7), List(Block.paragraph(t"50% done")) )

      val summary: Block = Block.paragraph(t"2 problems in 1 file")
      val terse: Text = t"src/Foo.scala:2:5: error: ↯/f.8.1.3 Not found: x"

      def shown(manner: Manner, blocks: List[Block]): List[(Boolean, Text)] =
        Reports.lines(blocks, 80, manner, unadorned, t"/work").map: (line: Reports.Line) =>
          (line.error, line.text.plain)

      test(m"a report is annotated in a workflow, else terse off a terminal or for an agent"):
        import ethereal.Terminus

        List
          ( Manner(Terminus.Terminal, Invoker.Human, false, false),
            Manner(Terminus.Terminal, Invoker.Human, false, true),
            Manner(Terminus.Pipe, Invoker.Human, false, false),
            Manner(Terminus.Terminal, Invoker.Claude, false, false),
            Manner(Terminus.Terminal, Invoker.Human, true, false),
            Manner(Terminus.Pipe, Invoker.Codex, true, true) )

      . assert:
          _ == List(Manner.Rich, Manner.Terse, Manner.Terse, Manner.Terse, Manner.Annotated,
              Manner.Annotated)

      test(m"a terse diagnostic is one line: its place, its severity, its code and its message"):
        Reports.line(coded)

      . assert(_ == terse)

      test(m"a terse diagnostic with no place or code begins with its severity"):
        val placeless: Block.Diagnostic =
          Block.Diagnostic(Tone.Info, Unset, List(Block.paragraph(t"one"), Block.paragraph(t"two")))

        (Reports.line(placeless), Reports.line(caution))

      . assert(_ == (t"note: one two", t"src/Foo.scala:7: warning: 50% done"))

      test(m"a terse report is a line for each diagnostic, with no excerpt, on the error stream"):
        val excerpted: Block.Diagnostic =
          coded.copy(excerpt = List(Block.paragraph(t"an excerpt")), detail = List(summary))

        shown(Manner.Terse, List(excerpted, caution))

      . assert(_ == List((true, terse), (true, t"src/Foo.scala:7: warning: 50% done")))

      test(m"what is not a diagnostic is printed plainly, on the output stream"):
        shown(Manner.Terse, List(coded, summary))

      . assert(_ == List((true, terse), (false, t"2 problems in 1 file")))

      test(m"an annotated report has a workflow's annotation before each diagnostic's line"):
        shown(Manner.Annotated, List(coded, caution))

      . assert: lines =>
          val annotated: Text =
            t"::error file=src/Foo.scala,line=2,col=5,title=↯/f.8.1.3::Not found: x"

          val cautioned: Text = t"::warning file=src/Foo.scala,line=7::50%25 done"
          val warned: Text = t"src/Foo.scala:7: warning: 50% done"

          lines == List((false, annotated), (true, terse), (false, cautioned), (true, warned))

      test(m"an annotation's file is named from the workspace only where it is beneath it"):
        ( Reports.annotation(coded, t"/elsewhere").contains(t"file=/work/src/Foo.scala,"),
          Reports.annotation(coded).contains(t"file=/work/src/Foo.scala,"),
          GithubActions.annotation(t"notice", t"one\ntwo", title = t"a, b: c") )

      . assert(_ == (true, true, t"::notice title=a%2C b%3A c::one%0Atwo"))

      test(m"a rich report is the renderer's, its diagnostics on the error stream"):
        val rich: List[(Boolean, Text)] = shown(Manner.Rich, List(coded, caution, summary))
        val drawn: List[Text] = unadorned.blocks(List(coded, caution), 80).map(_.plain)

        ( rich.filter(_(0)).map(_(1)) == drawn, rich.filter(!_(0)).map(_(1)),
          drawn.head.or(t"") )

      . assert(_ == (true, List(t"", t"2 problems in 1 file"), t"src/Foo.scala"))
