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

// One reading of a command's arguments, word by word, which is all that is known of them
// before a flag is read: exoskeleton's interpreter is asked for one flag at a time, and cannot
// say which words no flag accounted for. A word which begins with `-` is an option, by the
// flag it is written with: `--port`, of `--port` and `--port=8080`, and `-p`, of `-p` and
// `-p8080`. A word after an option which takes a value, and has not been given one in the same
// word, is its value. Every other word is an operand, and so is every word after a `--`, and
// a `-` alone.
private[pyrocosm] object Scan:
  enum Word:
    case Operand, Value, Terminator
    case Option(flag: Text)

  // How a flag or a setting is written on a command line, by its name and each of its aliases.
  def spellings(parameter: Flag | Setting): List[Text] = parameter match
    case flag: Flag       => (flag.name :: flag.aliases).map(Flag.serialize(_))
    case setting: Setting => spellings(setting.flag)

  private def flag(word: Text): Optional[Text] =
    if !word.starts(t"-") || word == t"-" then Unset
    else if !word.starts(t"--") then word.keep(2)
    else word.cut(t"=") match
      case name :: _ => name
      case _         => word

  // Each argument with what it is, where `valued` are the options which take a value.
  def apply(arguments: List[Argument], valued: List[Text]): List[(Argument, Word)] =
    def recur(todo: List[Argument], awaited: Boolean, done: List[(Argument, Word)])
    :   List[(Argument, Word)] =

      todo match
        case argument :: more =>
          val word: Text = argument()

          if word == t"--" then
            val rest: List[(Argument, Word)] = more.map: argument => (argument, Word.Operand)
            ((argument, Word.Terminator) :: done).reverse + rest
          else
            flag(word) match
              case flag: Text =>
                val awaits: Boolean = word == flag && valued.has(flag)
                recur(more, awaits, (argument, Word.Option(flag)) :: done)

              case _ =>
                val kind: Word = if awaited then Word.Value else Word.Operand
                recur(more, false, (argument, kind) :: done)

        case _ =>
          done.reverse

    recur(arguments, false, Nil)

// The words of a command line, as every tool reads them: `words` is every argument as text,
// and `flagged` whether a flag is present — read, which is what registers it for
// tab-completion and the manpage. `operands` are the arguments which are neither options nor
// the values of options, given the flags and settings which take a value (`valued`), since
// nothing else says that the `8080` of `--port 8080` is not an operand: `--port=8080` and
// `-p8080` carry their value, `--port 8080` and `-p 8080` take the next word unless it is an
// option itself, and everything after `--` is an operand. They are arguments, so that a
// completion can be offered for one; `.words` is their text. `strays` are the options a
// command does not take, given every flag and setting it does: each as it is written, `--fast`
// or `-x`, once, in the order they are met, for the command to refuse (`Tool#misuse`), since
// an option nothing reads is otherwise silently dropped.
extension (arguments: List[Argument])
  def words: List[Text] = arguments.map: (argument: Argument) => argument()

  def operands(valued: List[Flag | Setting] = Nil): List[Argument] =
    Scan(arguments, valued.bind(Scan.spellings(_))).bind: (argument, word) =>
      if word == Scan.Word.Operand then List(argument) else Nil

  def strays(accepted: List[Flag | Setting]): List[Text] =
    val taken: List[Text] = accepted.bind(Scan.spellings(_))

    val options: List[Text] = Scan(arguments, Nil).bind: (argument, word) =>
      word match
        case Scan.Word.Option(flag) if !taken.has(flag) => List(flag)
        case _                                          => Nil

    options.distinct

extension (flag: Flag of Unit)
  def flagged(using Cli, Interpreter): Boolean = flag().present

// The decoders and interpreters a tool's settings and flags need and Soundness does not have:
// `true`, `yes` and `on` (case-insensitively) as a Boolean; an `Int` flag read purely, with
// `Unset` for an absent or non-numeric value; and every operand of a repeatable flag
// (`--tag a --tag b`), where the `Text` topic reads only the first.
object decodables:
  given boolean: Boolean is Decodable in Text = (value: Text) =>
    value.lower == t"true" || value.lower == t"yes" || value.lower == t"on"

// The instance is in the companion, so that a `Flag[Repeated]` is read with no import.
object Repeated:
  given interpretable: Repeated is Interpretable = new Interpretable:
    type Self = Repeated
    def interpret(arguments: List[Argument]): Optional[Repeated] = Repeated(arguments.words)

case class Repeated(values: List[Text])

object interpretables:
  given int: Int is Interpretable = new Interpretable:
    type Self = Int

    def interpret(arguments: List[Argument]): Optional[Int] =
      arguments.head.lay(Unset): value => safely(value().as[Int])

  given repeated: Repeated is Interpretable = Repeated.interpretable

// Every command body takes `Stdio`, `Console`, `Environment` and `WorkingDirectory` as pure
// `using` parameters; `execute` provides them through an `Invocation` whose derived
// capabilities are tracked, so each arm seals them once with `unsafeAssumePure` — they
// outlive the command they drive — before calling the body. What every tool's dispatch does
// around each of its arms.
//
// The `Stdio` is plain, writing styled text as its characters alone, unless the command's
// output is a terminal and its environment has no `NO_COLOR` (`Tool.stdio`): what the
// `Resident` is asked for. A body prints through it without asking again.
//
// The body is given everything `execute` gives its own: the erased `Effectful`, so a flag read
// outside as a `Prospective` is resolved inside; and the `Invocation`, which is the `Cli` a
// body finds, and the `Resident`. They are given, and not left for the body to take from where
// `ambient` is called, because `ambient` is passed those two as well: a body which trapped an
// interrupt through the one it was called with (`Attend`) would hold what another argument of
// the same call holds, which separation checking refuses.
inline def ambient[result <: Termination: scala.Precise]
  ( inline body: (erased effectful: Effectful) ?=>
                     (Invocation, Resident, Stdio, Console, Environment, WorkingDirectory) ?=>
                       result )
  ( using Cli, Resident )
  ( using result is Status.Admissible )
:   Execution to result =

  execute:
    (erased effectful: Effectful) ?=> (invocation: Invocation) ?=>
      given Stdio = scala.caps.unsafe.unsafeAssumePure(Tool.stdio)
      given Console = scala.caps.unsafe.unsafeAssumePure(summon[Console])
      given Environment = scala.caps.unsafe.unsafeAssumePure(invocation.environment)
      given WorkingDirectory = scala.caps.unsafe.unsafeAssumePure(invocation.workingDirectory)
      body
