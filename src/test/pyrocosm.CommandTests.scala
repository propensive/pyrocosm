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

import soundness.{operands as _, *}

// Soundness has a `words` of its own, of a text, which the umbrella's wildcard would give this
// file in place of the one here, of a command line.
import _root_.pyrocosm.words
import proscenium.List

// What every tool's command line shares, where it can be asked without a daemon: the exit
// statuses which are Pyrocosm's and the check a tool's suite makes of its own; which lines ask
// for help, and of what; how a tool says that a command line was not understood; and what
// its backstop makes of a failure which escaped a command.
object CommandTests extends Suite(m"Pyrocosm command-line tests"):
  // What a tool prints, to standard output and to standard error, each as its lines.
  private def printed(run: Stdio ?=> Unit): (List[Text], List[Text]) =
    val plain: Termcap = new Termcap:
      def ansi: Boolean = false
      def color: ColorDepth = ColorDepth.NoColor

    val output = ji.ByteArrayOutputStream()
    val error = ji.ByteArrayOutputStream()
    val out = ji.PrintStream(output, true, "UTF-8")
    val err = ji.PrintStream(error, true, "UTF-8")
    run(using Stdio(out, err, null, plain))
    out.flush()
    err.flush()

    def lines(bytes: ji.ByteArrayOutputStream): List[Text] =
      String(bytes.toByteArray, "UTF-8").nn.tt.cut(t"\n").to[List].filter(_ != t"")

    (lines(output), lines(error))

  private val demo: Tool = Tool(t"demo", prose = t"A tool.")

  // A help tree as a tool's is: two subcommands of its own, one with a subcommand, and the
  // standard `hub` with its `ping`; `upgrade` is hidden, and so not in it.
  private val tree: Help =
    Help
      ( t"demo",
        Unset,
        Nil,
        List
          ( Help(t"run", t"run a script", Nil, Nil),
            Help(t"cache", Unset, Nil, List(Help(t"clear", Unset, Nil, Nil))),
            Help(t"hub", Unset, Nil, List(Help(t"ping", Unset, Nil, Nil))) ) )

  private def viewed(words: Text*): Optional[Text] =
    Tool.helpView(tree, List(words*)).let(_.command)

  // A command's flags and settings: two which take a value, one of them a setting with a short
  // form, and two which take none.
  private val Port: Setting of Text = Setting[Text](t"port", t"the port", List('p'))
  private val Tag: Flag of Text = Flag[Text]("tag", true, List('t'), "a tag")
  private val Force: Flag of Unit = Flag[Unit]("force", false, List('f'), "do it anyway")
  private val DryRun: Flag of Unit = Flag[Unit]("dry-run", false, List('n'), "do nothing")

  private def arguments(words: Text*): List[Argument] = Cli.arguments(List(words*))

  // Statuses as a tool would declare them: two in order, one below the range, one above it, and
  // one with the number of another.
  object Unbuilt extends Status(32, t"the project was not built")
  object Unlinked extends Status(33, t"the project was not linked")
  object Low extends Status(4, t"a status from before the ranges")
  object High extends Status(100, t"a status beyond the last")
  object Twin extends Status(33, t"the project was not packaged")

  def run(): Unit =
    suite(m"Help"):
      test(m"`--help` and `-h`, first on the line, ask about the tool"):
        (Tool.helpFlagged(List(t"--help")), Tool.helpFlagged(List(t"-h", t"run")))

      . assert(_ == (Nil, Nil))

      test(m"either, straight after some words, asks about those words"):
        ( Tool.helpFlagged(List(t"run", t"--help")),
          Tool.helpFlagged(List(t"cache", t"clear", t"-h", t"--force")) )

      . assert(_ == (List(t"run"), List(t"cache", t"clear")))

      test(m"a line with no flag, or whose first flag is another, does not ask"):
        ( Tool.helpFlagged(Nil), Tool.helpFlagged(List(t"run", t"script.scala")),
          Tool.helpFlagged(List(t"--force", t"--help")),
          Tool.helpFlagged(List(t"run", t"-f", t"-h")) )

      . assert(_ == (Unset, Unset, Unset, Unset))

      test(m"`help` is not a flag: the subcommand is matched as any other is"):
        Tool.helpFlagged(List(t"help", t"run"))

      . assert(_ == Unset)

      test(m"the view from no words is the tool's, and from a subcommand's words is its own"):
        (viewed(), viewed(t"run"), viewed(t"cache", t"clear"))

      . assert(_ == (t"demo", t"demo run", t"demo cache clear"))

      test(m"a manpage has every subcommand of a tool which names none as its own"):
        Tool.manual(tree, Unset).subcommands.map(_.command)

      . assert(_ == List(t"run", t"cache", t"hub"))

      test(m"a manpage has a tool's own subcommands and the standard ones, and no other"):
        Tool.manual(tree, Set(t"cache")).subcommands.map(_.command)

      . assert(_ == List(t"cache", t"hub"))

      test(m"a subcommand kept in a manpage keeps its own subcommands"):
        Tool.manual(tree, Set(t"cache")).subcommands.bind(_.subcommands).map(_.command)

      . assert(_ == List(t"clear", t"ping"))

      test(m"words which are not a subcommand have no view, so a flag after them is theirs"):
        (viewed(t"script.scala"), viewed(t"run", t"script.scala"), viewed(t"cache", t"all"))

      . assert(_ == (Unset, Unset, Unset))

      test(m"a standard subcommand is viewed from as far as the tree goes, hidden or not"):
        (viewed(t"upgrade"), viewed(t"hub", t"ping", t"farm"), viewed(t"serve", t"stop"))

      . assert(_ == (t"demo", t"demo hub ping", t"demo"))

    suite(m"Usage"):
      test(m"the reserved first words are the standard subcommands, `help` among them"):
        List(t"about", t"help", t"install", t"quit", t"serve", t"hub", t"log", t"upgrade")
        . map(Tool.reserved.has(_))

      . assert(_ == List(true, true, true, true, true, true, true, true))

      test(m"`swarm`, which `hub` was, and the words under `hub` and `serve` are not reserved"):
        List(t"swarm", t"stop", t"restart", t"ping").map(Tool.reserved.has(_))

      . assert(_ == List(false, false, false, false))

      test(m"a misuse is said on standard error, after the tool's name and the code"):
        printed(demo.misuse(t"demo run <file>"))

      . assert(_ == (Nil, List(t"demo: ↯/f.14.1 usage: demo run <file>")))

      test(m"a misuse names the options the command does not take"):
        ( printed(demo.misuse(t"demo run <file>", List(t"--fast")))(1),
          printed(demo.misuse(t"demo run <file>", List(t"--fast", t"-x")))(1) )

      . assert: lines =>
          val one: Text = t"demo: ↯/f.14.1 unknown option --fast; usage: demo run <file>"
          val two: Text = t"demo: ↯/f.14.1 unknown options --fast, -x; usage: demo run <file>"
          lines == (List(one), List(two))

      test(m"a misuse is a usage error, and what is not implemented is `Unimplemented`"):
        var statuses: List[Int] = Nil

        printed:
          val misused: Int = demo.misuse(t"demo").code
          statuses = List(misused, demo.unimplemented(t"`demo lsp`").code)

        statuses

      . assert(_ == List(2, 15))

      test(m"what is not implemented is said so, with its own code"):
        printed(demo.unimplemented(t"`demo lsp`"))

      . assert(_ == (Nil, List(t"demo: ↯/f.14.2 `demo lsp` is not implemented yet")))

      test(m"usage lists a tool's subcommands, then the standard ones, on standard error"):
        val (output, error) = printed(demo.usage(List(Subcommand("run", "run a script"))))

        error match
          case first :: listed => (output, first, listed.map(_.trim.cut(t" ").head))
          case _               => (output, t"", Nil)

      . assert: usage =>
          val names: List[Text] =
            List(t"run", t"help", t"about", t"install", t"quit", t"upgrade", t"hub", t"log")

          usage == (Nil, t"demo: ↯/f.14.1 usage: demo <subcommand>", names)

      test(m"a tool with no machine or credential of a name says which, with its code"):
        printed:
          demo.unconfigured(t"farm")
          demo.uncredentialed(t"anthropic")

      . assert: lines =>
          val machine: Text = t"demo: ↯/f.14.5 no machine named farm is configured"
          val credential: Text = t"demo: ↯/f.14.6 no credential named anthropic is configured"
          lines == (Nil, List(machine, credential))

    suite(m"Operands"):
      val valued: List[Flag | Setting] = List(Port, Tag)

      test(m"the value of an option which takes one is not an operand, long or short"):
        arguments(t"a.txt", t"--port", t"80", t"b.txt", t"-t", t"x", t"c.txt").operands(valued)
        . words

      . assert(_ == List(t"a.txt", t"b.txt", t"c.txt"))

      test(m"an option which carries its value takes no other word"):
        arguments(t"--port=80", t"a.txt", t"-p80", t"b.txt").operands(valued).words

      . assert(_ == List(t"a.txt", t"b.txt"))

      test(m"an option which takes no value takes no word"):
        arguments(t"--force", t"a.txt", t"-n", t"b.txt").operands(valued).words

      . assert(_ == List(t"a.txt", t"b.txt"))

      test(m"an option is never another's value"):
        arguments(t"--port", t"--force", t"a.txt").operands(valued).words

      . assert(_ == List(t"a.txt"))

      test(m"everything after `--` is an operand, and `-` alone is one"):
        arguments(t"-", t"--port", t"80", t"--", t"--port", t"-x", t"a.txt").operands(valued)
        . words

      . assert(_ == List(t"-", t"--port", t"-x", t"a.txt"))

      test(m"told of no option which takes a value, every word but an option is an operand"):
        arguments(t"--port", t"80", t"a.txt").operands().words

      . assert(_ == List(t"80", t"a.txt"))

      test(m"an operand is the argument itself, where it stands on the line"):
        arguments(t"--port", t"80", t"a.txt").operands(valued).map(_.position)

      . assert(_ == List(2))

      test(m"a repeated flag's values are read with no import"):
        summon[Repeated is Interpretable].interpret(arguments(t"a", t"b")).let(_.values)

      . assert(_ == List(t"a", t"b"))

    suite(m"Options a command does not take"):
      test(m"a line of the options a command takes, and operands, has no strays"):
        arguments(t"a.txt", t"--port", t"80", t"-f", t"--tag=x", t"-n", t"b.txt")
        . strays(List(Port, Tag, Force, DryRun))

      . assert(_ == Nil)

      test(m"an option the command does not take is a stray, long or short, as it is written"):
        arguments(t"--fast", t"a.txt", t"-x", t"--force").strays(List(Force))

      . assert(_ == List(t"--fast", t"-x"))

      test(m"an option given a value in the same word is known by its flag"):
        ( arguments(t"--port=80", t"-p80", t"--tag=a=b").strays(List(Port, Tag)),
          arguments(t"--depth=3", t"-d3").strays(List(Port, Tag)) )

      . assert(_ == (Nil, List(t"--depth", t"-d")))

      test(m"a stray is named once, however often it is written"):
        arguments(t"-x", t"--fast", t"-x", t"--fast=1").strays(Nil)

      . assert(_ == List(t"-x", t"--fast"))

      test(m"nothing after `--` is an option, and neither is `-` alone"):
        arguments(t"-", t"--force", t"--", t"--fast", t"-x").strays(List(Force))

      . assert(_ == Nil)

      test(m"a setting is taken by its kebab-case flag"):
        arguments(t"--dry-run", t"--dryRun").strays(List(DryRun))

      . assert(_ == List(t"--dryRun"))

    suite(m"The backstop"):
      // What the backstop makes of a failure: the status it ends with, and what it says.
      def stopped(error: Throwable): (Int, List[Text], List[Text]) =
        var status: Int = 0
        val (output, said) = printed { status = demo.backstop.handle(error)() }
        (status, output, said)

      test(m"a failure which escapes a command ends it with `Crashed`, and nothing on output"):
        val (status, output, _) = stopped(IllegalStateException("mislaid"))
        (status, output)

      . assert(_ == (18, Nil))

      test(m"it is said on standard error, after its code, as the JVM describes it"):
        stopped(IllegalStateException("mislaid"))(2).head.or(t"")

      . assert: line =>
          val failure: Text = t"java.lang.IllegalStateException: mislaid"
          line == t"demo: ↯/f.14.11 the command failed unexpectedly: $failure"

      test(m"where it was thrown follows, in at most eight frames, innermost first"):
        val frames: List[Text] = stopped(IllegalStateException("mislaid"))(2).filter: line =>
          line.starts(t"    at ")

        val innermost: Boolean = frames.head.or(t"").contains(t"pyrocosm.CommandTests")
        (frames.count(_ => true) > 0, frames.count(_ => true) <= 8, innermost)

      . assert(_ == (true, true, true))

      test(m"a coded error's code is carried by the backstop's"):
        import errorDiagnostics.emptyDiagnostics
        val error: Peer.Error = Peer.Error(Peer.Error.Reason.Disconnected)
        stopped(error)(2).head.or(t"").starts(t"demo: ↯/f.14.11/f.8.1.6 the command failed")

      . assert(_ == true)

      test(m"a failure caused by an exhausted heap is one, however deep, and no other is"):
        val exhausted: Throwable = OutOfMemoryError("Java heap space")
        val wrapped: Throwable = RuntimeException("outer", RuntimeException("inner", exhausted))

        ( Tool.exhausted(exhausted), Tool.exhausted(wrapped),
          Tool.exhausted(RuntimeException("outer", IllegalStateException("inner"))),
          Tool.exhausted(null) )

      . assert(_ == (true, true, false, false))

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

    suite(m"Where a path was written"):
      val root: Path on Linux = unsafely(t"/work/project".as[Path on Linux])
      val directory: Path on Linux = unsafely(t"/work/project/src/main".as[Path on Linux])
      val project: Tool.Project = Tool.Project(root, Unset, Unset, directory)

      test(m"a path from a configuration file is under the project's root, whoever's file"):
        ( project.resolve(Tool.Sourced(t"lib/a.jar", Tool.Origin.Project)).encode,
          project.resolve(Tool.Sourced(t"lib/a.jar", Tool.Origin.User)).encode )

      . assert(_ == (t"/work/project/lib/a.jar", t"/work/project/lib/a.jar"))

      test(m"a path from the invocation is under its working directory"):
        ( project.resolve(Tool.Sourced(t"lib/a.jar", Tool.Origin.Invocation)).encode,
          project.resolve(Tool.Sourced(t"../a.jar", Tool.Origin.Invocation)).encode )

      . assert(_ == (t"/work/project/src/main/lib/a.jar", t"/work/project/src/a.jar"))

      test(m"an absolute path is itself, wherever it was written"):
        List(Tool.Origin.Invocation, Tool.Origin.Project, Tool.Origin.User).map: origin =>
          project.resolve(t"/opt/a.jar", origin).encode

      . assert(_ == List(t"/opt/a.jar", t"/opt/a.jar", t"/opt/a.jar"))

      test(m"a project with no working directory resolves everything against its root"):
        val rootless: Tool.Project = Tool.Project(root, Unset, Unset)
        rootless.resolve(t"a.jar", Tool.Origin.Invocation).encode

      . assert(_ == t"/work/project/a.jar")

      test(m"the invocation is asked before the project's file, and that before the user's"):
        ( Tool.sourced[Text](t"a", t"b", t"c"), Tool.sourced[Text](Unset, t"b", t"c"),
          Tool.sourced[Text](Unset, Unset, t"c"), Tool.sourced[Text](Unset, Unset, Unset) )

      . assert:
          _ == ( Tool.Sourced(t"a", Tool.Origin.Invocation),
                 Tool.Sourced(t"b", Tool.Origin.Project), Tool.Sourced(t"c", Tool.Origin.User),
                 Unset )

    suite(m"Lists"):
      import codepages.utf8Codepage

      val entries: Text = t"classpath lib/a.jar\nclasspath http://host:8080/b.jar"
      val text: Text = t"tel 1.0\n\n$entries\nmachine farm\n  host x\n"

      val document: Tel = unsafely(text.read[Tel])
      val root: Path on Linux = unsafely(t"/work/project".as[Path on Linux])
      val directory: Path on Linux = unsafely(t"/work/project/src".as[Path on Linux])
      val project: Tool.Project = Tool.Project(root, Unset, document, directory)

      test(m"a file writes a field for each entry, which may have a colon in it"):
        Tool.listed(document, t"classpath")

      . assert(_ == List(t"lib/a.jar", t"http://host:8080/b.jar"))

      test(m"a setting the file does not have is unset, and a block is no entry"):
        (Tool.listed(document, t"sourcePath"), Tool.listed(document, t"machine"))

      . assert(_ == (Unset, Unset))

      test(m"the invocation separates its entries with colons"):
        Tool.separated(t"x.jar::lib/y.jar:")

      . assert(_ == List(t"x.jar", t"lib/y.jar"))

      test(m"a flag replaces the configured list, and nothing is merged"):
        Tool.sourced[List[Text]]
          ( Tool.separated(t"x.jar"), Tool.listed(document, t"classpath"), Unset )

      . assert(_ == Tool.Sourced(List(t"x.jar"), Tool.Origin.Invocation))

      test(m"without a flag the list is the file's"):
        Tool.sourced[List[Text]](Unset, Tool.listed(document, t"classpath"), List(t"z.jar"))
        . let(_.origin)

      . assert(_ == Tool.Origin.Project)

      test(m"a list's paths are resolved by where the list was written"):
        val flagged: Tool.Sourced[List[Text]] =
          Tool.Sourced(List(t"x.jar", t"/opt/y.jar"), Tool.Origin.Invocation)

        val filed: Tool.Sourced[List[Text]] = Tool.Sourced(List(t"lib/a.jar"), Tool.Origin.Project)

        ( project.paths(flagged).map(_.encode), project.paths(filed).map(_.encode),
          project.paths(Unset) )

      . assert:
          _ == ( List(t"/work/project/src/x.jar", t"/opt/y.jar"), List(t"/work/project/lib/a.jar"),
                 Nil )

    suite(m"Ports"):
      import dysasymptotics.linearSize

      val Listen: Tool.PortSetting =
        Tool.port(t"listenPort", Ports.fumeListener, t"the port to listen on")

      def ported(written: Optional[Text], origin: Tool.Origin): Tool.Ported =
        Tool.Ported(Listen.setting, Listen.default, written.let(Tool.Sourced(_, origin)))

      test(m"a port is a whole number from 0 to 65535"):
        List(t"0", t"80", t"8091", t"65535").map(Ports.parse(_))

      . assert(_ == List(0, 80, 8091, 65535))

      test(m"anything else is not a port"):
        List(t"", t"65536", t"-1", t"80a", t" 80", t"8e3", t"99999999999").map(Ports.parse(_))

      . assert(_ == List(Unset, Unset, Unset, Unset, Unset, Unset, Unset))

      test(m"no two fixed ports are one number, and Pyrocosm's own are the table's"):
        ( Ports.all.map(_(1)).to[Set].size == Ports.all.size, Wire.port == Ports.gateway,
          _root_.pyrocosm.pyrocosm.port == Ports.hub )

      . assert(_ == (true, true, true))

      test(m"a port setting has a flag of its name, and its default"):
        (Listen.setting.name, Flag.serialize(Listen.setting.flag.name), Listen.default)

      . assert(_ == (t"listenPort", t"--listen-port", 8091))

      test(m"a port nothing is written for is its default, and one written is that"):
        ( ported(Unset, Tool.Origin.Invocation).number,
          ported(t"9000", Tool.Origin.Project).number )

      . assert(_ == (8091, 9000))

      test(m"a port written as something else is none, and is not the default"):
        (ported(t"soon", Tool.Origin.Invocation).number, ported(t"soon", Tool.Origin.User).valid)

      . assert(_ == (Unset, false))

      test(m"a flag which is not a port is a command line not understood, named by its flag"):
        var status: Optional[Status] = Unset
        val lines = printed { status = demo.misported(ported(t"soon", Tool.Origin.Invocation)) }
        (lines, status)

      . assert: found =>
          val reason: Text = t"must be a port, a whole number from 0 to 65535, and not `soon`"
          found == ((Nil, List(t"demo: ↯/f.14.12 --listen-port $reason")), Tool.UsageError)

      test(m"a file's which is not a port is a configuration not valid, named by its keyword"):
        var status: Optional[Status] = Unset
        val lines = printed { status = demo.misported(ported(t"80a", Tool.Origin.Project)) }
        (lines, status)

      . assert: found =>
          val reason: Text = t"must be a port, a whole number from 0 to 65535, and not `80a`"
          found == ((Nil, List(t"demo: ↯/f.14.12 `listen-port` $reason")), Tool.Misconfigured)

    suite(m"A service's settings"):
      val Token: Setting of Text = Setting[Text](t"listenToken", t"the secret callers present")

      val listener: Tool.Service = new Tool.Service:
        def keyword: Text = t"listen"
        def portKeyword: Text = t"listenPort"
        def port: Int = Ports.fumeListener
        def serve(port: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit = ()
        def stop(): Unit = ()
        override def declared: List[Setting of Text] = List(Token)

      test(m"a tool has the settings its services declare, and a service declares none unasked"):
        val tool: Tool = Tool(t"demo", prose = t"A tool.", services = List(listener))
        (tool.serviceSettings.map(_.name), demo.serviceSettings.map(_.name))

      . assert(_ == (List(t"listenToken"), Nil))

    suite(m"Directories"):
      import environments.javaBaseEnvironment

      test(m"a project's state is under the tool's state directory, one for each project"):
        val one: Optional[Text] = demo.projectState(t"/work/one").let(_.encode)
        val two: Optional[Text] = demo.projectState(t"/work/two").let(_.encode)
        val state: Text = demo.stateDirectory.let(_.encode).or(t"")
        (one != two, one.lay(false)(_.starts(t"$state/")), one != demo.projectCache(t"/work/one"))

      . assert(_ == (true, true, true))

      test(m"a path beneath one of the tool's directories is named from there"):
        val state: Text = demo.stateDirectory.let(_.encode).or(t"")
        val cache: Text = demo.cacheDirectory.let(_.encode).or(t"")

        ( demo.statePath(t"runs").let(_.encode) == t"$state/runs",
          demo.cachePath(t"store", t"pending").let(_.encode) == t"$cache/store/pending",
          demo.cachePath().let(_.encode) == cache )

      . assert(_ == (true, true, true))
