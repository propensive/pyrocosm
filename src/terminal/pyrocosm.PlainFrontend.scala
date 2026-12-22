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
import java.util.concurrent.atomic as juca

import scala.caps

import soundness.{Control as _, Status as _, *}

// A stream as a `Frontend`: what a tool's interface comes to when its output is not a terminal
// (see `Medium`). There is no session: nothing is drawn, no key is read, and no escape
// sequence is written. The interface's main panel — its `Primary`, or else its `Transcript`,
// or else the first that is `Essential` — is printed once, as plain text, when the interface
// has come to rest: when no activity is in flight and nothing in the panel animates, or when
// the application calls `stop`. Everything around the panel belongs to a screen and is left
// out: the title, the controls, the other panels, the hints, and the activities, which are
// the gauges of work in progress; and a block still animating when the frontend is stopped (a
// placeholder for a result which never came) is left out too.
//
// It is printed once, and not as it grows, because a panel's content may be rebuilt whole (a
// board's `refresh`), and a line once printed cannot be taken back.
class PlainFrontend(theme: TerminalTheme = TerminalTheme.default, width: Optional[Int] = Unset)
  ( using stdio:       Stdio,
          environment: Environment,
          metric:      Text is Measurable,
          hyphenation: Hyphenation,
          tableStyle:  Table.Style,
          gauging:     Gauging,
          glyphs:      Gaugeable.Glyphs )
extends Frontend:

  private val stopped: juca.AtomicBoolean = juca.AtomicBoolean(false)
  private val changes: juc.Semaphore = juc.Semaphore(0)

  def stop(): Unit =
    stopped.set(true)
    changes.release()

  def run(interface: Interface)(handle: Event => Unit): Unit =
    val panel: Optional[Panel] = PlainFrontend.main(interface)
    val wake: () -> Unit = caps.unsafe.unsafeAssumePure(() => changes.release())
    val cells: List[Live[?]] =
      panel.lay(List[Live[?]](interface.activities)): panel =>
        List[Live[?]](interface.activities, panel.content)

    def busy: Boolean =
      !interface.activities().nil || panel.lay(false) { panel => Actions.animated(panel.content()) }

    try
      cells.each(_.bindWake(wake))

      // Woken by every assignment and by `stop`; and looking again a few times a second in
      // any case, so that a wake lost between the test and the wait costs a moment at most.
      while !stopped.get && busy do
        changes.tryAcquire(250L, juc.TimeUnit.MILLISECONDS)
        changes.drainPermits()

      panel.let: panel =>
        val renderer = TerminalRenderer(theme, ribbons = false)
        val blocks: Sequence[Block] = PlainFrontend.settled(panel.content())

        renderer.blocks(blocks, width.or(Medium.columns)).each: (line: Teletype) =>
          // Without the padding a screen's rows are filled out with.
          Out.println(line.plain.s.stripTrailing().nn.tt)

    finally
      cells.each(_.unbindWake(wake))
      handle(Event.Closed)

object PlainFrontend:
  // The panel a stream is given: the interface's content, as opposed to the means of finding a
  // way around it.
  def main(interface: Interface): Optional[Panel] =
    def first(role: Panel.Role): Optional[Panel] = interface.panels.seek(_.role == role)

    first(Panel.Role.Primary)
    . or(first(Panel.Role.Transcript))
    . or(interface.panels.seek(_.priority == Panel.Priority.Essential))

  // The blocks which are at rest.
  def settled(blocks: Sequence[Block]): Sequence[Block] =
    blocks.filter: (block: Block) => !Actions.animated(List(block))
