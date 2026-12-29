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

import scala.caps

import soundness.*

// A cell whose content is many things — a panel's blocks, a field's history, the activities in
// flight — holds a `Sequence` of them, so that one more joins either end, and one is counted or
// found by its position, without the others being walked or copied: a transcript grows by a
// block for each thing said, for as long as its session lasts.
object Live:
  extension [element](live: Live[Sequence[element]])
    def append(element: element): Unit = live.amend(_ :+ element)
    def prepend(element: element): Unit = live.amend(element +: _)

// A reactive cell: the one place where the model is mutable. An application assigns to it from
// any thread — a benchmark reporter, a compile task, an event handler — and every frontend
// currently showing it repaints. Modelled on ultimatum's `Reading`, and subject to the same
// capture-checking seam: the wake callbacks genuinely capture a running frontend's event loop
// and escape into this longer-lived cell, which capture checking cannot yet express, so they
// are laundered with a single, localised `unsafeAssumePure`, exactly as `Reading.bindWake` is.
// It is sound for the same reasons: a frontend re-binds on every run and unbinds when it
// finishes, so a wake never references a finished loop.
class Live[value](initial: value):
  // Volatile: a frontend reads the cell on its own thread, and must see the writer's value.
  @volatile
  @caps.unsafe.untrackedCaptures
  private var current: value = initial

  @caps.unsafe.untrackedCaptures
  private var wakes: List[() -> Unit] = Nil

  private[pyrocosm] def bindWake(wake: () => Unit): Unit = synchronized:
    wakes = caps.unsafe.unsafeAssumePure(wake) :: wakes

  private[pyrocosm] def unbindWakes(): Unit = synchronized { wakes = Nil }

  // Removes one wake, by reference: a process-wide cell is bound by every session showing it,
  // and a session that ends must not silence the rest.
  private[pyrocosm] def unbindWake(wake: () -> Unit): Unit = synchronized:
    wakes = wakes.filter(_ ne wake)

  // How many times the cell has been assigned.
  @caps.unsafe.untrackedCaptures
  private var count: Int = 0

  def apply(): value = current

  // The value with the number of the assignment which gave it, read together: what a frontend
  // which sends only what changed says its change is from, and to.
  def versioned: (value, Int) = synchronized((current, count))

  // Paired with `apply`, this gives assignment syntax: `progress() = Status.Fraction(0.42)`.
  def update(value: value): Unit =
    val current0 = synchronized:
      current = caps.unsafe.unsafeAssumePure(value)
      count += 1
      wakes

    current0.each(_())

  // Assigns the value only if it is not the one the cell has, and says whether it did: what
  // something rebuilt on a timer is given to, so that a cell whose content has not changed
  // wakes nobody and a quiet interface sends nothing. The comparison and the assignment are
  // one step, as `amend`'s reading and writing are.
  def settle(value: value): Boolean = synchronized:
    if current == value then false else
      update(value)
      true

  // Atomic: a frontend's thread and the application's may both amend.
  def amend(lambda: value => value): Unit = synchronized(update(lambda(current)))
