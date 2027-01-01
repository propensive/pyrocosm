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

import soundness.{Registry as _, *}

// Which of two hubs is to be the machine's (doc/lsp.md §3.3). A hub is whichever tool's
// daemon started it, from that daemon's Pyrocosm, and it stays for as long as any tool is
// linked to it; so a tool which is newer than the hub would be served by less than it
// has — an editor which a hub of an earlier Pyrocosm has no door for, most of all. A daemon
// whose Pyrocosm is newer than the hub's has the hub give way to one of its own.
//
// *Newer* is by the version's three numbers; and of two with the same numbers, a release
// is newer than what was built before it, which is named for the release it will be
// (`0.30.1-3ed95434815d`, for `0.30.1`). Two builds which are not releases, with the same
// numbers, are neither newer than the other: which was made first is not in their names,
// and two tools which each took theirs for the newer would take the hub from each other
// without end. A version which cannot be read is newer than nothing, and nothing is newer
// than it.
object Succession:
  // The last release whose hub had no door for editors: a hub of it, or of anything before
  // it, attends none, and is stopped without being asked.
  val frontless: Text = t"0.30.0"

  // A hub as a tool which would be served by it finds it: as new as the tool, or newer, or
  // not to be compared with it, and left; older, with no door for editors, and stopped;
  // or older, and asked to retire, which it does only while it attends no editor.
  enum Standing:
    case Current, Frontless, Fronted

  // A version's three numbers, and whether it is a release.
  def read(version: Text): Optional[(Int, Int, Int, Boolean)] =
    val dash: Int = version.s.indexOf('-')
    val numbers: Text = if dash < 0 then version else version.keep(dash)

    def number(text: Text): Optional[Int] =
      val digits: Boolean = !text.s.isEmpty && text.s.forall(_.isDigit) && text.length < 10
      if digits then text.s.toInt else Unset

    numbers.cut(t".") match
      case major :: minor :: patch :: Nil =>
        number(major).let: major =>
          number(minor).let: minor => number(patch).let((major, minor, _, dash < 0))

      case _ =>
        Unset

  // Whether the first of two versions' numbers are the greater, the less, or the same.
  private def ordered(left: (Int, Int, Int, Boolean), right: (Int, Int, Int, Boolean)): Int =
    if left(0) != right(0) then left(0).compare(right(0))
    else if left(1) != right(1) then left(1).compare(right(1))
    else left(2).compare(right(2))

  // Whether `mine` is newer than `theirs`.
  def newer(mine: Text, theirs: Text): Boolean =
    read(mine).lay(false): mine =>
      read(theirs).lay(false): theirs =>
        val order: Int = ordered(mine, theirs)
        order > 0 || (order == 0 && mine(3) && !theirs(3))

  // How a hub stands to a daemon whose Pyrocosm is `mine`. A hub whose record names no
  // tool which started it is of a Pyrocosm from before hubs said their own version, and
  // what it gives as its version is that tool's.
  def standing(mine: Text, hub: Registry.Record): Standing =
    if read(mine).absent then Standing.Current
    else if hub.starter.absent then Standing.Frontless
    else if !newer(mine, hub.version) then Standing.Current
    else
      val early: Boolean = read(hub.version).lay(false): theirs =>
        read(frontless).lay(false)(ordered(theirs, _) <= 0)

      if early then Standing.Frontless else Standing.Fronted
