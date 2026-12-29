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

import java.util.concurrent as juc

import scala.caps

import soundness.{Control as _, Status as _, *}
import gigantism.Every
import pyrocosm.Board

// Showing a board in the terminal while a run works: `board.show(grace)(work)` runs `work` on
// the calling thread while a `TerminalFrontend` paints the board on another. The frontend opens
// only if the work is still running after `grace` milliseconds, so a run that finishes at once
// never flashes the alternate screen; and it is closed, and the terminal restored, before
// `show` returns, so whatever the caller prints next — the report — lands on the ordinary
// screen. Leaving the board (Escape, Ctrl+C, Ctrl+D, or an interrupt sent to the command)
// before the work is done marks the board `aborted`, for the work to notice, and tells a
// watch which was given the board (`Attend.watch`, `Attend.aborting`).
//
// Beneath the board's own progress are the daemon's other running jobs, from its registry
// (`Jobs.shared`), for as long as the board is on the screen: a build begun from another
// terminal or by an agent, a run for another machine. The tool does nothing for that.
//
// Where the output is not a terminal (see `Medium`) there is no board to show: `show` only
// runs the work, and what the caller prints next is the whole of the output. And a terminal
// which cannot be made into a screen costs the board, never the work: the painter gives up,
// and the work, which was never its to run, goes on as it would on a stream. So no caller
// need recover from a `Terminal.Error`, and `show` asks for no tactic for one.
object Boards:
  // A board for a run, where there is a screen to show it on; and none otherwise, so that a
  // `reporter` prints each problem as it is found.
  def board(title: Text)(using Resident): Optional[Board] =
    if Medium.detect == Medium.Screen then Board(title) else Unset

  // The same, for a run whose report is printed in a `manner`: a board is a rich report's, and
  // a terse one has none even on a screen, where each problem is a line as it is found.
  // A run which is a job of the daemon's registry gives the job's id, so that the board's
  // gauge is the job's (`Board`).
  def board(title: Text, manner: Manner, job: Optional[Text] = Unset)(using Resident)
  :   Optional[Board] =

    if manner == Manner.Rich && Medium.detect == Medium.Screen then Board(title, job = job)
    else Unset

  // The work behind a board, where there is one, and by itself where there is none: what a
  // command does with the `Optional[Board]` which `board` gave it.
  def showing[result]
    ( board:     Optional[Board],
      grace:     Long                = 1000L,
      occupancy: Optional[Tui.Occupancy] = Unset,
      theme:     TerminalTheme       = TerminalTheme.default )
    ( work: => result )
    ( using Resident, Console, Monitor, Probate, Environment, Every[Terminal.Feature],
            Text is Measurable, Hyphenation, Table.Style, Gauging, Gaugeable.Glyphs,
            Tui.Block.Anchoring, Tui.Block.Growth, Tui.Block.Shrink )
  :   result =

    board.lay(work): (board: Board) => board.show(grace, occupancy, theme)(work)

  extension (board: Board)
    def show[result]
      ( grace:     Long                = 1000L,
        occupancy: Optional[Tui.Occupancy] = Unset,
        theme:     TerminalTheme       = TerminalTheme.default )
      ( work: => result )
      ( using Resident, Console, Monitor, Probate, Environment, Every[Terminal.Feature],
              Text is Measurable, Hyphenation, Table.Style, Gauging, Gaugeable.Glyphs,
              Tui.Block.Anchoring, Tui.Block.Growth, Tui.Block.Shrink )
    :   result =

      if Medium.detect == Medium.Stream then work else
        // The frontend, once the painter has made it, for the calling thread to stop.
        val painted: Atomic[Optional[TerminalFrontend]] = Atomic(Unset)
        val finished: Atomic[Boolean] = Atomic(false)
        val done: Promise[Unit] = Promise()
        val closed: Promise[Unit] = Promise()

        // The painter is a task of the monitor in scope: it waits out the grace, and opens the
        // frontend only if the work is still running after it. It waits for the work and not
        // for the clock, so work which is done within the grace is not kept waiting for the
        // rest of it. The frontend is made here, under a tactic of the painter's own, so that
        // a terminal which fails ends the painting and nothing else. Work which ends between
        // the frontend's being made and its being run finds it already stopped, or is seen
        // here to have finished.
        async:
          try
            safely(done.await((grace/1000.0)*Second))

            if !finished() then safely:
              val frontend: TerminalFrontend =
                caps.unsafe.unsafeAssumePure(TerminalFrontend(occupancy, theme, Jobs.shared))

              painted() = frontend

              if !finished() then
                frontend.run(board.interface):
                  case Event.Closed => if !finished() then board.leave()
                  case _            => ()
          catch case Survivable(_) => ()
          finally closed.offer(())

        try work
        finally
          finished() = true
          done.offer(())
          painted().let(_.stop())
          safely(closed.await(5*Second))

  // Where a run's problems go: to the board as each is found, where there is one, or straight
  // to the terminal, so that it is seen at once either way; and every problem is kept, for the
  // report once the board has closed, unless it was already printed as it came.
  def reporter(board: Optional[Board], width: Int, theme: TerminalTheme = TerminalTheme.default)
    ( using Stdio, Text is Measurable, Hyphenation, Table.Style, Gauging, Gaugeable.Glyphs )
  :   Reporter =

    Reporter(board, width, TerminalRenderer(theme))

  // The same, for a run whose report is printed in a `manner`: a problem printed as it comes
  // is printed so, a line for each in a terse report, with its annotation in a workflow.
  def reporter(board: Optional[Board], width: Int, manner: Manner)
    ( using Stdio, Environment, Text is Measurable, Hyphenation, Table.Style, Gauging,
            Gaugeable.Glyphs )
  :   Reporter =

    Reporter(board, width, TerminalRenderer(), manner, GithubActions.workspace)

  // A problem printed as it comes is on the error stream, as the report prints it afterwards
  // (`Reports.print`), which is where a diagnostic belongs.
  final class Reporter
    ( board:     Optional[Board],
      width:     Int,
      renderer:  TerminalRenderer,
      manner:    Manner         = Manner.Rich,
      workspace: Optional[Text] = Unset )
    ( using Stdio ):

    private val found: juc.ConcurrentLinkedQueue[Block] = juc.ConcurrentLinkedQueue()

    private def print(blocks: List[Block]): Unit =
      if manner == Manner.Rich then renderer.print(blocks, width)
      else Reports.lines(blocks, width, manner, renderer, workspace).each: (line: Reports.Line) =>
        if line.error then Err.println(line.text) else Out.println(line.text)

    def report(block: Block): Unit =
      found.add(block)
      board.lay(print(List(block))): (board: Board) => board.append(block)

    // Several at once are printed as one run, so that diagnostics about one file stand under
    // its name together.
    def reports(blocks: List[Block]): Unit =
      blocks.each(found.add(_))
      board.lay(print(blocks)): (board: Board) => blocks.each(board.append(_))

    // Every problem found, in order; and whether they were already printed as they came.
    def problems: List[Block] = found.to[List]
    def streamed: Boolean = board.absent
