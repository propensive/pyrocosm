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
import environments.emptyEnvironment
import interpreters.posixInterpreter
import proscenium.List
import sortingAlgorithms.timsort
import stdios.muteStdio
import workingDirectories.javaBaseWorkingDirectory

// What the subcommands and options every tool has are offered as a command line is completed,
// where that can be asked without a daemon: whether a line is the daemon's `serve`, which
// decides whether `serve` and `stop` are offered, and how often; and the levels `--log-level`
// takes. Each is asked of a completion made here for the last of some words, as bash asks.
object CompletionTests extends Suite(m"Pyrocosm completion tests"):
  private def completion(words: List[Text]): Completion =
    val focus: Int = words.count(_ => true) - 1
    val arguments: List[Argument] = Cli.arguments(words, focus, Unset)

    Completion
      ( arguments, arguments, summon[Environment], summon[WorkingDirectory], Shell.Bash, focus,
        Unset, summon[Stdio], t"", Prim, Login(t"tester", Unset) )

  // What a line asks of the web front-end, and every word it is offered for its last, however
  // many times each is offered.
  private def served(serve: Subcommand, words: Text*): (Tool.Serving, List[Text]) =
    val completion: Completion = this.completion(List(words*))
    val serving: Tool.Serving = Tool.serving(serve, completion.arguments)(using completion)
    (serving, completion.cursorSuggestions.filter(!_.hidden).map(_.core).order(_.s))

  // What bash is told for the value of `--log-level`, the last of some words.
  private def levels(words: Text*): List[Text] =
    val completion: Completion = this.completion(List(words*))
    given Cli = completion
    given Text is Discoverable = Swarming.thresholds
    given Configurator = name => Unset
    Tool.ui.Threshold()
    completion.serialize.order(_.s)

  // A tool with a setting which is a list of paths, and what is offered for its value: two
  // names, after whatever of the value is written.
  private val probe: Tool = Tool(t"probe", prose = t"A tool.")
  private val entries: Setting of Text = Setting[Text](t"entries", t"some paths")

  private val offers: Text is Discoverable =
    (operand, _) => List(Suggestion(t"${operand}a.jar"), Suggestion(t"${operand}b.jar"))

  private val project: Tool.Project =
    Tool.Project
      ( unsafely(t"/work/project".as[Path on Linux]), Unset, Unset,
        unsafely(t"/work/project/src".as[Path on Linux]) )

  // What bash is told for the last of some words, once the setting has been read by `read`.
  private def offered(words: Text*)(read: Cli => Unit): List[Text] =
    val completion: Completion = this.completion(List(words*))
    read(completion)
    completion.serialize.order(_.s)

  def run(): Unit =
    suite(m"Completing a setting read with where it was written"):
      test(m"a list is offered the values its one reading is given"):
        offered(t"--entries", t"lib/"): cli => probe.list(entries, offers)(using cli).unit

      . assert(_ == List(t"lib/a.jar", t"lib/b.jar"))

      test(m"a list of paths, and a path, are offered them too"):
        val listed: List[Text] = offered(t"--entries", t""): cli =>
          probe.paths(entries, project, offers)(using cli).unit

        val single: List[Text] = offered(t"--entries", t""): cli =>
          probe.path(entries, project, offers)(using cli).unit

        (listed, single)

      . assert(_ == (List(t"a.jar", t"b.jar"), List(t"a.jar", t"b.jar")))

      test(m"a list read with no values is offered none"):
        val listed: List[Text] = offered(t"--entries", t""): cli =>
          probe.list(entries)(using cli).unit

        val paths: List[Text] = offered(t"--entries", t""): cli =>
          probe.paths(entries, project)(using cli).unit

        (listed, paths)

      . assert(_ == (Nil, Nil))

      test(m"the reading which registers the values is the one which gives the entries"):
        given Cli = completion(List(t"--entries", t"x.jar:/opt/y.jar", t""))

        (probe.list(entries, offers), probe.paths(entries, project, offers).map(_.encode))

      . assert: read =>
          read ==
            ( Tool.Sourced(List(t"x.jar", t"/opt/y.jar"), Tool.Origin.Invocation),
              List(t"/work/project/src/x.jar", t"/opt/y.jar") )

    suite(m"Completing `serve`"):
      test(m"`serve` is offered once for the first word"):
        val once: (Tool.Serving, List[Text]) = (Tool.Serving.Neither, List(t"serve"))
        (served(Tool.ui.Serve, t"") == once, served(Tool.ui.Serve, t"se") == once)

      . assert(_ == (true, true))

      test(m"`serve` is not offered for a tool with no web front-end, and is still the daemon's"):
        (served(Tool.ui.HiddenServe, t""), served(Tool.ui.HiddenServe, t"serve")(0))

      . assert(_ == ((Tool.Serving.Neither, Nil), Tool.Serving.Start))

      test(m"`stop` is offered once after `serve`, which is left to the application until then"):
        served(Tool.ui.Serve, t"serve", t"")

      . assert(_ == (Tool.Serving.Neither, List(t"stop")))

      test(m"`serve` alone, or with options, is the daemon's, and `serve stop` stops it"):
        ( served(Tool.ui.Serve, t"serve")(0), served(Tool.ui.Serve, t"serve", t"--port", t"-")(0),
          served(Tool.ui.Serve, t"serve", t"stop")(0) )

      . assert(_ == (Tool.Serving.Start, Tool.Serving.Start, Tool.Serving.Stop))

      test(m"the value of `--port`, as a word of its own, is no word of the application's"):
        ( served(Tool.ui.Serve, t"serve", t"--port", t"8080")(0),
          served(Tool.ui.Serve, t"serve", t"--port=8080")(0),
          served(Tool.ui.Serve, t"serve", t"--port", t"8080", t"repl")(0),
          served(Tool.ui.Serve, t"serve", t"8080")(0) )

      . assert: served =>
          served ==
            (Tool.Serving.Start, Tool.Serving.Start, Tool.Serving.Neither, Tool.Serving.Neither)

      test(m"the value of a setting a service declares is no word of the application's"):
        val token: Setting of Text = Setting[Text](t"listenToken", t"a token")
        val words: List[Text] = List(t"serve", t"--listen-token", t"secret", t"--port", t"0")
        val arguments: List[Argument] = completion(words).arguments
        given Cli = completion(words)

        ( Tool.serving(Tool.ui.Serve, arguments, List(Tool.ui.Port, token)),
          Tool.serving(Tool.ui.Serve, arguments) )

      . assert(_ == (Tool.Serving.Start, Tool.Serving.Neither))

      test(m"`serve` with a word of the application's, and any other line, is left to it"):
        (served(Tool.ui.Serve, t"serve", t"repl")(0), served(Tool.ui.Serve, t"about")(0))

      . assert(_ == (Tool.Serving.Neither, Tool.Serving.Neither))

    suite(m"Completing `swarm log`"):
      test(m"the levels are offered for the value of `--log-level`"):
        (levels(t"--log-level", t""), levels(t"--follow", t"--log-level", t"w"))

      . assert(_ == (List(t"fail", t"fine", t"info", t"warn"), List(t"warn")))

      test(m"a level is offered after the `=` of the option, with what is before it"):
        levels(t"--log-level=f")

      . assert(_ == List(t"--log-level=fail", t"--log-level=fine"))

      test(m"every level which is offered is one the log is read at, and no other is"):
        val offered: List[Text] = Swarming.thresholds.discover(t"", Prim).map(_.core)

        (offered + List(t"nonsense")).map(Swarming.level(_).toString.tt).join(t" ")

      . assert(_ == t"Fine Info Warn Fail Info")

    suite(m"The options every tool has"):
      test(m"`--terse` and `-t` ask for a terse report, and a line without them does not"):
        def asked(words: Text*): Boolean = Tool.terse(using completion(List(words*)))

        (asked(t"check", t"--terse", t""), asked(t"check", t"-t", t""), asked(t"check", t""))

      . assert(_ == (true, true, false))

    suite(m"A command which is interrupted"):
      type Ending = Exit | Tool.Failed.type | Tool.Aborted.type

      test(m"an interrupted command is aborted, whatever its work made of itself"):
        val watch: Attend.Watch = Attend.watch()(using completion(List(t"")))
        val before: Ending = watch.outcome(Tool.Failed)
        watch.interrupt()
        val after: Ending = watch.outcome(Tool.Failed)

        (before == Tool.Failed, after == Tool.Aborted, watch.interrupted)

      . assert(_ == (true, true, true))

      test(m"what tells the work of an interrupt is not run until one comes"):
        val told: Atomic[Boolean] = Atomic(false)
        val watch: Attend.Watch = Attend.watch { () => told() = true } (using completion(List(t"")))

        (told(), watch.interrupted)

      . assert(_ == (false, false))

      test(m"a command whose board was left is aborted, and one whose work ended is not"):
        given Cli = completion(List(t""))
        val left: Board = Board(t"left")
        left.leave()

        def ending(board: Optional[Board], result: Ending): Ending =
          Attend.aborting(board): (watch: Attend.Watch) => result

        val abandoned: Ending = ending(left, Exit.Ok)
        val finished: Ending = ending(Board(t"kept"), Exit.Ok)
        val unwatched: Ending = ending(Unset, Tool.Failed)

        (abandoned == Tool.Aborted, finished == Exit.Ok, unwatched == Tool.Failed)

      . assert(_ == (true, true, true))

      // Leaving the board is how every key which leaves it, and the signal while it is on the
      // screen, reaches the work: the watch hears of it as it hears the signal, and once.
      test(m"a watch given a board is told when the board is left, once"):
        given Cli = completion(List(t""))
        val told: Atomic[Int] = Atomic(0)
        val board: Board = Board(t"watched")
        val watch: Attend.Watch = Attend.watch(() => told() = told() + 1, board)
        val before: Boolean = watch.interrupted
        board.leave()
        board.leave()

        (before, watch.interrupted, told())

      . assert(_ == (false, true, 1))

      // A command which makes its watch before it has a board, and shows several in turn.
      test(m"a watch which attends a board made later is told when that board is left"):
        given Cli = completion(List(t""))
        val told: Atomic[Int] = Atomic(0)
        val watch: Attend.Watch = Attend.watch(() => told() = told() + 1)
        val board: Board = Board(t"later")
        watch.attend(board)
        val before: (Boolean, Int) = (watch.interrupted, told())
        board.leave()

        (before, watch.interrupted, told(), watch.outcome[Ending](Exit.Ok))

      . assert(_ == ((false, 0), true, 1, Tool.Aborted))

      test(m"a watch which attends boards in turn is told by whichever is left, once in all"):
        given Cli = completion(List(t""))
        val told: Atomic[Int] = Atomic(0)
        val watch: Attend.Watch = Attend.watch(() => told() = told() + 1)
        val first: Board = Board(t"first")
        val second: Board = Board(t"second")
        watch.attend(first)
        watch.attend(second)
        watch.attend(Unset)
        val before: Boolean = watch.interrupted
        second.leave()
        val between: (Boolean, Int) = (watch.interrupted, told())
        first.leave()

        (before, between, told(), first.aborted, second.aborted)

      . assert(_ == (false, (true, 1), 1, true, true))

      test(m"a board which nobody left tells the watch nothing, and one left before does"):
        given Cli = completion(List(t""))
        val told: Atomic[Int] = Atomic(0)
        val watch: Attend.Watch = Attend.watch(() => told() = told() + 1)
        watch.attend(Board(t"kept"))
        val kept: (Boolean, Int) = (watch.interrupted, told())
        val left: Board = Board(t"left")
        left.leave()
        watch.attend(left)

        (kept, watch.interrupted, told())

      . assert(_ == ((false, 0), true, 1))

      test(m"the signal tells a watch whose board came later, and the board's leaving no more"):
        val cli: Completion = completion(List(t""))
        val told: Atomic[Int] = Atomic(0)
        val watch: Attend.Watch = Attend.watch(() => told() = told() + 1)(using cli)
        val board: Board = Board(t"later")
        watch.attend(board)

        val response: Signal.Response =
          cli.dispatchSignal(profanity.Signal(profanity.Interrupt.Int))

        board.leave()

        (response, watch.interrupted, told())

      . assert(_ == (Signal.Response.Accept, true, 1))

      test(m"the interrupt's signal tells the watch, and is accepted"):
        val cli: Completion = completion(List(t""))
        val told: Atomic[Int] = Atomic(0)
        val board: Board = Board(t"watched")
        val watch: Attend.Watch = Attend.watch(() => told() = told() + 1, board)(using cli)

        val response: Signal.Response =
          cli.dispatchSignal(profanity.Signal(profanity.Interrupt.Int))

        board.leave()

        (response, watch.interrupted, told())

      . assert(_ == (Signal.Response.Accept, true, 1))
