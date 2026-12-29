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
import _root_.pyrocosm.Board

// Waiting on a terminal until the user says stop: `until` runs `action` every quarter of a
// second until Ctrl+C — the signal, or, on a terminal, the byte the launcher forwards for it,
// or Ctrl+D — or until `finished` says so. What `<tool> serve`, `<tool> listen`, a log
// follower and a presentation all do, the same way.
//
// And working until the user says stop: `watch` traps the interrupt, for work to ask about as
// it goes, and a command which was interrupted ends with `Tool.Aborted`, status 130, as a
// shell reports one, whatever its work had made of itself by then. `aborting` is the two
// together, round the work.
object Attend:
  // Whether the user has interrupted the command, since `watch` began to watch.
  final class Watch private[pyrocosm] (hook: () -> Unit = () => ()):
    private val flag: Atomic[Boolean] = Atomic(false)

    def interrupted: Boolean = flag()

    // The interrupt itself, from the signal or from a board which was left: the work which
    // asks is answered from now on, and the work which must be told is told, unless the watch
    // had been interrupted already; so it is told once, whichever of the signal and the
    // boards' being left comes first, and whichever threads they come on.
    private[pyrocosm] def heard(): Unit = if !flag.swap(true) then hook()

    // Has the watch hear of this board's being left too, as it would have had the board been
    // given when the watch was made (`Attend.watch`): for a command which makes its watch
    // before it has a board, or shows several boards in turn, each of which is attended as it
    // is made. Leaving any of them, by whichever key or by the signal while it is on the
    // screen, is the interrupt, and what the watch tells is still told once. It is the board
    // which keeps the means of telling the watch, so a board which is finished with takes it
    // away with it, and nothing of one board is left to a later one. A board which had already
    // been left when it was attended has nothing more to say, so the watch hears of it here.
    def attend(board: Optional[Board]): Unit = board.let: board =>
      board.onLeave(() => heard())
      if board.aborted then heard()

    // An interrupt from elsewhere than the signal: a key read from the terminal, a deadline
    // which has passed, another command which cancels this one.
    def interrupt(): Unit = flag() = true

    // What the command ends with: `Tool.Aborted` if it was interrupted, or if its `board` was
    // left before its work was done, and otherwise the `result` of its work. The type is
    // whatever the work may end with, and `Tool.Aborted` besides.
    def outcome[ended >: Tool.Aborted.type](result: ended, board: Optional[Board] = Unset)
    :   ended =

      if interrupted || board.lay(false)(_.aborted) then Tool.Aborted else result

  // Traps the interrupt for the rest of the invocation. `interrupted` is run when it comes, on
  // the thread which delivers the signal, for work which must be told and does not ask: it
  // should do no more than say so.
  //
  // A `board` which the work is shown on is watched too: leaving it is an interrupt, whether
  // it is left with Escape, Ctrl+C or Ctrl+D, or by the signal, which the terminal's session
  // takes for as long as the board is on the screen (`TerminalFrontend`), since a board which
  // is up has the interrupt key's signal as its own. So the watch is told either way, and
  // `interrupted` run, once: by this trap where there is no board on the screen, and by the
  // board's being left where there is.
  def watch(interrupted: () -> Unit = () => (), board: Optional[Board] = Unset)(using cli: Cli)
  :   Watch =

    val watch: Watch = new Watch(interrupted)

    trap:
      case profanity.Signal(Interrupt.Int, _, _, _) =>
        watch.heard()
        Signal.Response.Accept

    watch.attend(board)
    watch

  // The work, watched: it is given the watch to ask as it goes, and the command ends with
  // `Tool.Aborted` if it was interrupted, or its `board` left, however the work ended.
  def aborting[ended >: Tool.Aborted.type](board: Optional[Board] = Unset)(work: Watch => ended)
    ( using Cli )
  :   ended =

    val watch: Watch = Attend.watch(board = board)
    watch.outcome(work(watch), board)

  // Runs `action` four times a second until the work has `finished` or the user interrupts.
  // A command which already has a `watch` gives it, so that the interrupt which ends the wait
  // is one its own watch has heard: a watch made here would take the signal first, as the
  // newer trap, and the command's own would never know.
  def until(finished: => Boolean, watch: Optional[Watch] = Unset)(action: => Unit)
    ( using cli: Cli, resident: Resident, stdio: Stdio, monitor: Monitor )
  :   Unit =

    val tty: Boolean = resident.cliInput == ethereal.Terminus.Terminal
    val watch0: Watch = watch.or(Attend.watch())
    var running: Boolean = true

    while running do
      if tty then while stdio.in.available() > 0 do
        val byte: Int = stdio.in.read()
        if byte == 3 || byte == 4 then watch0.interrupt()

      action

      if !watch0.interrupted && !finished then snooze(0.25*Second) else running = false

  // Waits until Ctrl+C alone.
  def interrupt()(using Cli, Resident, Stdio, Monitor): Unit = until(false)(())
