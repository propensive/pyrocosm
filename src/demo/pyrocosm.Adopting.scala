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

// Separation checking, which the rest of Pyrocosm is compiled without and the tools built on it
// are compiled with: this file is checked as theirs are.
import scala.language.experimental.separationChecking

import soundness.{Status as _, *}

import probates.cancelProbate
import systems.javaBaseSystem

// The shapes of command a tool writes with `ambient`, each as a tool compiled with capture and
// separation checking writes it. Nothing runs these: that they compile is the check that a
// tool needs no `execute` of its own, nor any vouching, for a body which resolves a flag read
// outside it, which traps an interrupt through the `Cli`, or which prints from a task; and
// that a list of paths is read, with what completes it, in one call.
private[pyrocosm] object Adopting:
  val Say: Subcommand = Subcommand("say", "print a greeting")
  val Wait: Subcommand = Subcommand("wait", "work until interrupted")
  val Tick: Subcommand = Subcommand("tick", "print from a task")
  val Greeting = Flag[Text]("greeting", true, Nil, "what to say")
  val Entries: Setting of Text = Setting[Text](t"entries", t"a ':'-separated list of paths")

  // The dispatch is a method with the parameters a tool's has inside `<Tool>.standard`.
  def command()(using Cli, Resident, Monitor, Environment, Interpreter, Configurator): Execution =
    arguments match
      // A flag read as a `Prospective`, outside, is resolved inside: the body has the
      // `Effectful` which that asks for. The setting is a list of paths, read once, with the
      // completions of a pathname.
      case Say() :: _ =>
        val greeting: Prospective[Text] = Greeting()
        val directory: Text = summon[Cli].workingDirectory.directory()
        given WorkingDirectory = () => directory
        val pathnames: Text is Discoverable = (operand, tab) => Pathname.complete(operand, tab)
        val project: Tool.Project = Gallery.project(directory)
        val entries: List[Path on Linux] = Gallery.paths(Entries, project, pathnames)

        ambient:
          Out.println(greeting().or(t"hello"))
          entries.each: (entry: Path on Linux) => Out.println(entry.encode)
          Exit.Ok: Exit

      // An interrupt is trapped through the `Cli`, and waited for with the `Resident`, while a
      // task prints: the body's `Cli` and `Resident` are those it is given.
      case Wait() :: _ =>
        ambient:
          val watch: Attend.Watch = Attend.watch()
          val stopped: Atomic[Boolean] = Atomic(false)

          async:
            try Out.println(t"working") finally stopped() = true

          Attend.until(stopped(), watch)(())
          watch.outcome(Exit.Ok: Exit)

      // A task captures the `Stdio` the body is given, and each of the others is pure.
      case Tick() :: _ =>
        ambient:
          val console: Console^{} = summon[Console]
          val environment: Environment^{} = summon[Environment]
          val directory: WorkingDirectory^{} = summon[WorkingDirectory]
          async(Out.println(t"tick"))
          Exit.Ok: Exit

      case _ =>
        ambient(Gallery.usage(List(Say, Wait, Tick)))
