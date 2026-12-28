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

import proscenium.List

// What every tool's command line shares, where it can be asked without a daemon: the exit
// statuses which are Pyrocosm's and the check a tool's suite makes of its own.
object CommandTests extends Suite(m"Pyrocosm command-line tests"):
  // Statuses as a tool would declare them: two in order, one below the range, one above it, and
  // one with the number of another.
  object Unbuilt extends Status(32, t"the project was not built")
  object Unlinked extends Status(33, t"the project was not linked")
  object Low extends Status(4, t"a status from before the ranges")
  object High extends Status(100, t"a status beyond the last")
  object Twin extends Status(33, t"the project was not packaged")

  def run(): Unit =
    suite(m"Exit statuses"):
      test(m"the statuses of the conditions every tool has are Pyrocosm's"):
        List(Tool.Failed, Tool.UsageError, Tool.Missing, Tool.Misconfigured, Tool.Crashed)
        . map(_.code)

      . assert(_ == List(1, 2, 3, 17, 18))

      test(m"the harness and `Tool` agree on which statuses are a tool's own"):
        (Harness.firstToolStatus, Harness.lastToolStatus)

      . assert(_ == (Tool.firstToolStatus, Tool.lastToolStatus))

      test(m"statuses within 32–99, no two the same, have nothing wrong with them"):
        Harness.statuses(List(Unbuilt, Unlinked))

      . assert(_ == Nil)

      test(m"a tool with no statuses of its own has nothing wrong with them"):
        Harness.statuses(Nil)

      . assert(_ == Nil)

      test(m"a status below 32 or above 99 is named, with its number"):
        Harness.statuses(List(Low, Unbuilt, High))

      . assert: faults =>
          val expected: List[Text] =
            List
              ( t"4 (a status from before the ranges) is not within 32–99",
                t"100 (a status beyond the last) is not within 32–99" )

          faults == expected

      test(m"two statuses with one number are named together"):
        Harness.statuses(List(Unbuilt, Unlinked, Twin))

      . assert: faults =>
          val both: Text = t"(the project was not linked) and (the project was not packaged)"
          faults == List(t"33 is both $both")

      test(m"each of Pyrocosm's own statuses is refused as a tool's"):
        Harness.statuses(Tool.statuses).map(_.cut(t" ").head).join(t" ")

      . assert(_ == Tool.statuses.map(_.code.show).join(t" "))
