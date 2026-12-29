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

import soundness.*
import ethereal.Terminus

object Manner:
  def apply(output: Terminus, invoker: Invoker, annotated: Boolean, terse: Boolean): Manner =
    if annotated then Annotated
    else if terse || invoker.terse || output != Terminus.Terminal then Terse
    else Rich

  // The manner of this invocation's report, where `terse` is whether its command line asked
  // for a terse one. The environment is the invocation's, never the daemon's own.
  def detect(terse: Boolean = false)(using resident: Resident, environment: Environment): Manner =
    Manner(resident.cliOutput, Invoker.detect, GithubActions.enabled, terse)

// How a command's report is printed. `Rich` is for a reader at a terminal: every block as the
// terminal renderer draws it, a diagnostic with its ribbon, its excerpt and whatever follows.
// `Terse` is for a log, a pipe or an agent: a diagnostic is one plain line a search can find,
// `src/Foo.scala:12:5: error: ↯/f.21.1 what is wrong`, and every other block is its characters
// alone. `Annotated` is terse, with an annotation for the workflow beside each diagnostic, so
// that GitHub shows it against its line of the file.
//
// No tool chooses for itself: the report is annotated where the invocation's environment says
// a GitHub Actions workflow ran the command; else terse where the user asked (`--terse`), or
// an agent ran it (`Invoker`), or the output is not a terminal; else rich. It is the output
// stream alone which is asked, as for `Medium.styled`, since a report is only printed: a
// command whose input is a pipe, and whose reader is at a terminal, is still read there.
enum Manner:
  case Rich, Terse, Annotated

  def terse: Boolean = this != Manner.Rich

// A command's report, printed: the one place which decides what each block becomes in each
// `Manner`, and which stream it is printed on. What a command was asked for is printed on
// standard output, and what is wrong on standard error, so a diagnostic goes to the error
// stream, in whichever manner, and every other block — a table of results, a summary, a
// sentence — to the output stream. An annotation is a line for the workflow, and is printed
// on the output stream, as `GithubActions` prints its own.
object Reports:
  // One line of a report, and whether it is the error stream's.
  case class Line(text: Teletype, error: Boolean)

  // How a diagnostic's severity is said in a terse line, and to a workflow, which has `notice`
  // for whatever is neither an error nor a warning.
  def level(tone: Tone): Text = tone match
    case Tone.Failure => t"error"
    case Tone.Warning => t"warning"
    case _            => t"note"

  private def command(tone: Tone): Text = tone match
    case Tone.Failure => t"error"
    case Tone.Warning => t"warning"
    case _            => t"notice"

  // What a diagnostic says, in one line: its message's paragraphs, each on one line, a space
  // between them. Its excerpt and its detail are a rich report's.
  def message(diagnostic: Block.Diagnostic): Text =
    val paragraphs: List[Text] = diagnostic.message.bind:
      case Block.Paragraph(content) => List(Inline.plain(content).sub(t"\n", t" "))
      case _                        => Nil

    paragraphs.join(t" ")

  // A diagnostic as one line: where, how severe, its code, and what, as a compiler writes one
  // and an editor reads it: `src/Foo.scala:12:5: error: ↯/f.21.1 what is wrong`. One with no
  // place begins with its severity, and one with no code goes without.
  def line(diagnostic: Block.Diagnostic): Text =
    val place: Text = diagnostic.location.lay(t""): (location: Block.Location) =>
      t"${location.text}: "

    val coded: Text = diagnostic.code.lay(t""): (code: fulminate.Bolt) => t"${code.label} "

    t"$place${level(diagnostic.tone)}: $coded${message(diagnostic)}"

  // A diagnostic as a workflow's annotation, against its file, named from the `workspace`
  // where it is beneath it, and titled with its code.
  def annotation(diagnostic: Block.Diagnostic, workspace: Optional[Text] = Unset): Text =
    val location: Optional[Block.Location] = diagnostic.location

    GithubActions.annotation
      ( command(diagnostic.tone),
        message(diagnostic),
        location.let { location => location.file.or(location.path) },
        location.let(_.line),
        location.let(_.column),
        diagnostic.code.let(_.label),
        workspace )

  private def diagnostic(block: Block): Boolean = block match
    case Block.Diagnostic(_, _, _, _, _, _) => true
    case _                                  => false

  // The blocks in runs of diagnostics and of everything else, in order: a run is rendered
  // together, so that diagnostics about one file stand under its name, and is one stream's.
  private def runs(blocks: List[Block]): List[List[Block]] =
    blocks.fold(Nil: List[List[Block]]): (runs: List[List[Block]], block: Block) =>
      runs match
        case (head :: tail) :: more if diagnostic(head) == diagnostic(block) =>
          (block :: head :: tail) :: more

        case _ =>
          List(block) :: runs

    . map(_.reverse).reverse

  // The lines of a report in a manner, each with its stream. A rich report has a blank line
  // between one run and the next, on the stream of the later; a terse one has none, since
  // its diagnostics are a line each, and a stream which is only its results begins with them.
  def lines
    ( blocks:    List[Block],
      width:     Int,
      manner:    Manner,
      renderer:  TerminalRenderer,
      workspace: Optional[Text] = Unset )
  :   List[Line] =

    var first: Boolean = true

    runs(blocks).bind: (run: List[Block]) =>
      val error: Boolean = run.head.lay(false)(diagnostic(_))
      val rich: Boolean = manner == Manner.Rich
      val gap: List[Line] = if first || !rich then Nil else List(Line(renderer.blank, error))
      first = false

      def drawn: List[Line] = renderer.blocks(run, width).map: (line: Teletype) => Line(line, error)

      def plain: List[Line] = renderer.plain(run, width).cut(t"\n").map: (line: Text) =>
        Line(Teletype(line), false)

      if rich then gap + drawn else if !error then plain else run.bind:
        case diagnostic: Block.Diagnostic =>
          val said: Line = Line(Teletype(line(diagnostic)), true)

          if manner != Manner.Annotated then List(said)
          else List(Line(Teletype(annotation(diagnostic, workspace)), false), said)

        case _ =>
          Nil

  // The report, printed in a manner at a width: the one way a command prints its blocks.
  def print
    ( blocks: List[Block], width: Int, manner: Manner, renderer: TerminalRenderer )
    ( using Stdio, Environment )
  :   Unit =

    val suited: TerminalRenderer = if manner == Manner.Rich then renderer.suited else renderer

    lines(blocks, width, manner, suited, GithubActions.workspace).each: (line: Line) =>
      if line.error then Err.println(line.text) else Out.println(line.text)
