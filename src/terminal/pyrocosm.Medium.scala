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

import soundness.{Control as _, Status as _, *}
import ethereal.Terminus

// What a command's output goes to: a `Screen`, when the client's input and output are both a
// terminal, which is what a terminal session needs — it draws on one and reads keys from the
// other — or otherwise a `Stream`: a file, a pipe, another program. A tool shows its interface
// on a screen, and prints plainly to a stream: only its content, with no session, no gauge of
// its progress and no escape sequences. The choice is never the user's to make; it follows from
// what the launcher reports of the client's streams (`Resident.cliInput`, `cliOutput`).
//
// It is not `Invoker`, which is who ran the command, and decides how much a report says.
enum Medium:
  case Screen, Stream

object Medium:
  def apply(input: Terminus, output: Terminus): Medium =
    if input == Terminus.Terminal && output == Terminus.Terminal then Screen else Stream

  def detect(using resident: Resident): Medium = Medium(resident.cliInput, resident.cliOutput)

  // The streams to print through: as they are when the output is a terminal, and otherwise
  // with a termcap of no escape sequences, so that styled text is printed as its characters
  // alone. (The daemon's termcap says every client is a terminal.) The termcap is one for both
  // streams, so the error stream of a command whose output is piped is plain too.
  def stdio(stdio: Stdio)(using resident: Resident): Stdio =
    if resident.cliOutput == Terminus.Terminal then stdio else plain(stdio)

  def plain(stdio: Stdio): Stdio =
    val termcap0: Termcap = stdio.termcap

    val termcap: Termcap = new Termcap:
      def ansi: Boolean = false
      def color: ColorDepth = termcap0.color
      override def width: Int = termcap0.width
      override def height: Int = termcap0.height

    Stdio(stdio.out, stdio.err, stdio.in, termcap)

  // The width to print at where there is no terminal to ask: `COLUMNS`, when the environment
  // has it, else 100; and never more than 160, as `Tool.columns` has it.
  def columns(using Environment): Int =
    val declared: Optional[Int] =
      safely(Environment.columns[Text].as[Int]).let: width => if width > 0 then width else Unset

    declared.or(100).min(160)
