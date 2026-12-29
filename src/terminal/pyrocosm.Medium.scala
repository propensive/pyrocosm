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

import java.io as ji

import soundness.{Control as _, Status as _, *}
import ethereal.Terminus

// A stream which writes what it is given without its escape sequences: for an error stream
// which is not a terminal, behind a `Stdio` whose one termcap is that of an output stream
// which is. It passes over a sequence a byte at a time, since a sequence may be written in
// parts: one which begins `ESC [` and ends with a letter or another final byte, which is how
// text is styled and a cursor moved; one which begins `ESC ]`, or `P`, `X`, `^` or `_`, and
// ends with a bell or `ESC \`, which is how a link or a title is written; and any other
// `ESC` with the one byte after it. Every byte of such a sequence is ASCII, so the bytes of
// a character encoded as several are never taken for one. Soundness has no stream which does
// this, so the `OutputStream` is the JDK's, here alone.
private class Unstyled(underlying: ji.OutputStream) extends ji.OutputStream:
  // 0 in text; 1 after `ESC`; 2 in a control sequence; 3 in a string; 4 after `ESC` in one.
  private var state: Int = 0

  def write(byte: Int): Unit = synchronized:
    val value: Int = byte & 0xff

    state match
      case 0 => if value == 0x1b then state = 1 else underlying.write(value)

      case 1 => value.toChar match
        case '[' => state = 2
        case ']' | 'P' | 'X' | '^' | '_' => state = 3
        case _ => state = 0

      case 2 => if value >= 0x40 && value <= 0x7e then state = 0
      case 3 => if value == 0x07 then state = 0 else if value == 0x1b then state = 4

      case _ =>
        if value.toChar == '\\' then state = 0 else
          state = 1
          write(value)

  override def flush(): Unit = underlying.flush()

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

  // Whether what is printed on the error stream is printed without its escape sequences
  // though the output stream's is styled: where the output is a terminal and the error stream
  // is not. A `Stdio` has one termcap for both its streams, which is the output stream's, so
  // a diagnostic printed while `2> file` is in force is rendered with the colours the
  // terminal would show, and they are taken out of it on its way to the file.
  def bare(output: Terminus, error: Terminus): Boolean =
    output == Terminus.Terminal && error != Terminus.Terminal

  // The streams with an error stream which writes no escape sequences, whatever is printed.
  def unstyled(stdio: Stdio): Stdio =
    val error: ji.PrintStream = ji.PrintStream(Unstyled(stdio.err), true, stdio.err.charset())
    Stdio(stdio.out, error, stdio.in, stdio.termcap)

  // The streams, with the error stream the output stream's where the two are `joined`, and
  // one of no escape sequences where it is `bare`.
  def routed(stdio: Stdio, output: Terminus, error: Terminus): Stdio =
    if joined(output, error) then Stdio(stdio.out, stdio.out, stdio.in, stdio.termcap)
    else if bare(output, error) then unstyled(stdio)
    else stdio

  // The streams to print through: as they are where the output is styled, and otherwise with a
  // termcap of no escape sequences, so that styled text is printed as its characters alone.
  // (The daemon's termcap says every client is a terminal.) A `Stdio` has one termcap for both
  // of its streams, so it is the output stream which decides for the error stream too, as far
  // as a termcap can: the errors of a command whose output is piped are plain though they go
  // to a terminal. Those of a command whose errors alone are redirected (`2> file`) are plain
  // too, since no stream which is not a terminal is sent an escape sequence, whatever the
  // other is: the launcher says what the error stream is (`Resident.cliError`), and where a
  // `Stdio` has nowhere to put the answer, its error stream is made to (`routed`).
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
