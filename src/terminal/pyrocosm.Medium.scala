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

  // Whether a command's output is styled: only where its output stream is a terminal and
  // `NO_COLOR` is not set to anything in its environment (https://no-color.org/, by which a
  // variable set to nothing is as good as unset). It is plain otherwise, which is its
  // characters alone, with no escape sequences.
  def styled(output: Terminus, noColor: Optional[Text]): Boolean =
    output == Terminus.Terminal && noColor.or(t"") == t""

  def styled(output: Terminus, environment: Environment): Boolean =
    styled(output, environment.variable(t"NO_COLOR"))

  // Whether what is printed on the error stream is sent down the output stream instead: only
  // where both are a terminal. The two streams reach the client by routes of their own, the
  // launcher writing each as it arrives, so what is printed on one and then on the other may
  // be read in the other order, or with a line of one in the middle of a line of the other,
  // or of an escape sequence. Where both are the terminal nothing tells them apart but that,
  // so both go by one route, in the order they were printed. It is the output stream's, since
  // a board is drawn there, and the report printed after it must follow the board's leaving
  // the screen; and its termcap is the one both are styled by. Where either is redirected or
  // piped, each has its own, as the rule for streams says: there is then no one reader for
  // whom they have an order.
  def joined(output: Terminus, error: Terminus): Boolean =
    output == Terminus.Terminal && error == Terminus.Terminal

  // The streams, with the error stream the output stream's where the two are `joined`.
  def routed(stdio: Stdio, output: Terminus, error: Terminus): Stdio =
    if joined(output, error) then Stdio(stdio.out, stdio.out, stdio.in, stdio.termcap) else stdio

  // The streams to print through: as they are where the output is styled, and otherwise with a
  // termcap of no escape sequences, so that styled text is printed as its characters alone.
  // (The daemon's termcap says every client is a terminal.) A `Stdio` has one termcap for both
  // of its streams, so it is the output stream which decides for the error stream too: the
  // errors of a command whose output is piped are plain though they go to a terminal, and those
  // of a command whose errors alone are redirected (`2> file`) are styled like its output. The
  // launcher does say what the error stream is (`Resident.cliError`); a `Stdio` has nowhere to
  // put the answer.
  //
  // `environment` is the invocation's, never the daemon's own, which was fixed when the daemon
  // started, by whoever started it. `ambient` and the standard subcommands print through these
  // streams already, so only a command with an `execute` of its own need ask for them.
  def stdio(stdio: Stdio, environment: Environment)(using resident: Resident): Stdio =
    val streams: Stdio = routed(stdio, resident.cliOutput, resident.cliError)
    if styled(resident.cliOutput, environment) then streams else plain(streams)

  // The same, for a caller with no environment to ask: by the output stream alone.
  def stdio(stdio: Stdio)(using resident: Resident): Stdio =
    val streams: Stdio = routed(stdio, resident.cliOutput, resident.cliError)
    if styled(resident.cliOutput, Unset) then streams else plain(streams)

  def plain(stdio: Stdio): Stdio =
    val termcap0: Termcap = stdio.termcap

    val termcap: Termcap = new Termcap:
      def ansi: Boolean = false
      def color: ColorDepth = termcap0.color
      override def width: Int = termcap0.width
      override def height: Int = termcap0.height

    Stdio(stdio.out, stdio.err, stdio.in, termcap)

  // The width to print at: `COLUMNS`, when the invocation's environment has it; else what the
  // terminal says of itself, where there is one to ask and its termcap has a width (one with
  // none is unbounded); else 100; and never more than 160, past which a line of prose is hard
  // to read. The one place the rule is written: `Tool#columns` is this.
  def columns(termcap: Optional[Termcap])(using Environment): Int =
    val declared: Optional[Int] =
      safely(Environment.columns[Text].as[Int]).let: width => if width > 0 then width else Unset

    val reported: Optional[Int] =
      termcap.let(_.width).let: width => if width > 0 && width < Int.MaxValue then width else Unset

    declared.or(reported).or(100).min(160)

  // The same, where there is no terminal to ask.
  def columns(using Environment): Int = columns(Unset)
