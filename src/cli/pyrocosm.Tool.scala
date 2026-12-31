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

import soundness.{operands as _, *}

import charsets.utf8Charset
import codepages.utf8Codepage
import dysasymptotics.linearSize
import errorDiagnostics.stackTracesDiagnostics
import filesystemBackends.javaBaseFilesystem
import httpBackends.javaNetHttp
import internetAccess.online
import logging.silentLogging
import probates.cancelProbate
import systems.javaBaseSystem
import textSanitizers.skipSanitizer

object Tool:
  // A service the daemon runs for as long as it lives, once a configuration asks for it, or
  // from its start if it is one the daemon `always` runs: a bare
  // `keyword` in a config file starts it when the daemon starts, `portKeyword` names the setting
  // giving its port (defaulting to `port`), and `serve` binds and returns only when `stop` is
  // called from another thread. `settings` reads any other setting the service needs, by its
  // camelCase name, through the same cascade a `Setting` uses. The web front-end is one such
  // service (`Web`); a listener for other machines (fume's remote worker) is another.
  //
  // A setting the service reads may be `declared`, as the `Setting` it is: its port's, or any
  // other. A declared setting has a flag, is completed, and is in the manpage, as a tool's own
  // settings are (`standard` registers it), and the flag is honoured by `settings`, ahead of
  // the rest of the cascade. One which is not declared is read from the cascade alone, by its
  // name, as before.
  trait Service:
    def keyword: Text
    def portKeyword: Text
    def port: Int
    def serve(port: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit
    def stop(): Unit
    def declared: List[Setting of Text] = Nil

    // Whether the daemon runs the service whether or not a configuration asks for it: one
    // which serves this machine alone, as a tool's MCP server does. A listener for other
    // machines is never one (`PeerService`): a machine takes the work of others only where
    // its user has asked it to.
    def always: Boolean = false

    // The port the service is reached on, where it is not the one it was asked to serve on: a
    // service asked for port 0 takes a free port of its own, and says here which, once it has.
    def bound: Optional[Int] = Unset

  // A web front-end the daemon can serve, started by `serve` on `port`. Pyrocosm's
  // `WebFrontend` is the usual implementation, but this module does not depend on it, so that
  // a tool with no web front-end depends on no web server either.
  trait Web extends Service:
    def keyword: Text = t"serve"
    def portKeyword: Text = t"port"
    def serve(port: Int)(using Monitor, Probate): Unit

    def serve(port: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit =
      serve(port)

  // A `Status` must be an `object`, not a `val` (soundness#1811), so that the precise union of
  // an `execute` block's result type documents it in the manpage's EXIT STATUS section.
  object InstallFailed extends Status(8, t"the tab-completions or manpage could not be installed")
  object NoUpgrade extends Status(9, t"no newer release is available")
  object UpgradeFailed extends Status(10, t"the newer release could not be downloaded or staged")
  object UsageError extends Status(2, t"the command line was not understood")
  object NoMachine extends Status(11, t"no machine of that name is configured")
  object NoWeb extends Status(13, t"this tool has no web front-end to serve")
  object NotServing extends Status(14, t"the web front-end was not being served")
  object RemoteFailed extends Status(12, t"the connection to another machine could not be made")
  object Unimplemented extends Status(15, t"this feature is not implemented yet")
  object NoCredential extends Status(16, t"no credential of that name is configured")
  object Aborted extends Status(130, t"the command was interrupted")

  // The conditions every tool has, each with one number whichever tool reports it: the work was
  // done and found failures (tests which failed, violations, a build which did not succeed);
  // what was to be worked on is missing (no project, no configuration, no such file); the
  // configuration was read and is not valid; and a failure which nothing anticipated escaped the
  // command, which is the backstop's to report.
  object Failed extends Status(1, t"the work found failures")
  object Missing extends Status(3, t"there was nothing to work on")
  object Misconfigured extends Status(17, t"the configuration is not valid")
  object Crashed extends Status(18, t"the command failed unexpectedly")

  // Every status which is Pyrocosm's, and so the same in every tool.
  val statuses: List[Status] =
    List
      ( Failed, UsageError, Missing, InstallFailed, NoUpgrade, UpgradeFailed, NoMachine,
        RemoteFailed, NoWeb, NotServing, Unimplemented, NoCredential, Misconfigured, Crashed,
        Aborted )

  // A project a command runs in: the nearest `.pyrocosm/<name>/config.tel` at or above the
  // working directory names it, and its root is three levels up from the file — the directory
  // holding `.pyrocosm/`. Without one, the working directory is the root and there is no
  // configuration. Every path a configuration names is resolved against the root: absolute if
  // it starts with `/`, and under the root otherwise.
  //
  // A path which is not from a configuration file is not the project's but the invocation's: a
  // flag, a system property or an environment variable is written by whoever ran the command,
  // where they ran it, so a relative path from one of those is resolved against `directory`,
  // the invocation's working directory. `Tool#sourced` and `Tool#list` say which a setting's
  // value is, and `resolve` and `paths` take what they say. A project made without a
  // `directory` resolves everything against its root.
  case class Project
    ( root:      Path on Linux,
      file:      Optional[Path on Linux],
      config:    Optional[Tel],
      directory: Optional[Path on Linux] = Unset ):

    // A path a configuration file names, against the root.
    def resolve(entry: Text): Path on Linux = Tool.absolute(root.encode, entry)

    // A path by where it was written: against the working directory if the invocation gave it,
    // and against the root if a configuration file did, the project's or the user's.
    def resolve(entry: Text, origin: Origin): Path on Linux = origin match
      case Origin.Invocation => Tool.absolute(directory.or(root).encode, entry)
      case _                 => resolve(entry)

    def resolve(sourced: Sourced[Text]): Path on Linux = resolve(sourced.value, sourced.origin)

    // The paths a list-valued setting names (`Tool#list`), each resolved by where the list was
    // written; nothing for an unset one.
    def paths(listed: Optional[Sourced[List[Text]]]): List[Path on Linux] =
      listed.lay(Nil: List[Path on Linux]): (listed: Sourced[List[Text]]) =>
        listed.value.map(resolve(_, listed.origin))

    // The paths a `:`-separated setting names, resolved against the root; nothing for an unset
    // one.
    def entries(setting: Optional[Text]): List[Path on Linux] =
      setting.lay(Nil: List[Text])(_.cut(t":")).filter(_ != t"").map(resolve(_))

    // `path` relative to the root, when it is beneath it.
    def relative(path: Path on Linux): Text = Filing.relative(root.encode, path.encode)
    def relative(path: Text): Text = Filing.relative(root.encode, path)

    // The non-empty primary atoms of every field of the configuration named `keyword`.
    def atoms(keyword: Text): List[Text] = Tool.atoms(config, keyword)

  // The non-empty primary atoms of every field of a document named `keyword`: a list-valued
  // setting as a TEL file writes one, a field per entry.
  def atoms(document: Optional[Tel], keyword: Text): List[Text] =
    document.lay(Nil: List[Text]): tel =>
      tel.fields(keyword).to[List].map(_.primaryAtom).filter(_ != t"")

  // An entry as an absolute path: itself if it starts with `/`, and under `base` otherwise. It
  // is written by hand, so it may name the base itself (`.`), a directory above it
  // (`../shared`), or end in a `/`: its `.`s and empty names are dropped and each `..` takes
  // the name before it, as far as `/`, since a path is not decoded from a text which has them.
  def absolute(base: Text, entry: Text): Path on Linux =
    val written: Text = if entry.starts(t"/") then entry else base + t"/" + entry

    def recur(names: List[Text], done: List[Text]): List[Text] = names match
      case name :: more =>
        if name == t"" || name == t"." then recur(more, done)
        else if name == t".." then recur(more, done.skip(1))
        else recur(more, name :: done)

      case _ =>
        done.reverse

    unsafely((t"/" + recur(written.cut(t"/"), Nil).join(t"/")).as[Path on Linux])

  // Where a setting's value was written: on the invocation, which is its flag, a system
  // property or an environment variable; in the project's configuration file; or in one of the
  // user's, their file for the tool or the one they share between the tools. The `Setting`
  // cascade gives a value and not its source, and a relative path means a different place by
  // which it is (`Project.resolve`), so `Tool#sourced` and `Tool#list` give both.
  enum Origin:
    case Invocation, Project, User

  case class Sourced[value](value: value, origin: Origin)

  // The first of a setting's sources to give a value, with which it was. The invocation's is
  // ahead of the project's file, and that ahead of the user's, as in the cascade.
  def sourced[value]
    ( invoked: Optional[value], project: => Optional[value], user: => Optional[value] )
  :   Optional[Sourced[value]] =

    invoked.let(Sourced(_, Origin.Invocation)).or:
      project.let(Sourced(_, Origin.Project)).or(user.let(Sourced(_, Origin.User)))

  // A list-valued setting as the invocation writes one, its entries separated by `:`.
  def separated(value: Text): List[Text] = value.cut(t":").filter(_ != t"")

  // A list-valued setting as a document writes one, a field for each entry: the entries, where
  // the document has any field of the setting's keyword, and `Unset` where it has none. A field
  // with children is a block, and no entry.
  def listed(document: Optional[Tel], name: Text): Optional[List[Text]] =
    document.let: tel =>
      val matches: List[Tel] =
        tel.fields(name.uncamel.kebab).to[List].filter(_.childCompounds.length == 0)

      if matches.nil then Unset else matches.map(_.primaryAtom).filter(_ != t"")

  // A setting which is a port, with the port it is when nothing says: `Tool.port` makes one,
  // and `Tool#port` reads it.
  case class PortSetting(setting: Setting of Text, default: Int)

  def port
    ( name: Text, default: Int, description: Text, aliases: List[Text | Char] = Nil )
  :   PortSetting =

    PortSetting(Setting[Text](name, description, aliases), default)

  // A port setting as it was read: what was written for it, and where, if anything was. Its
  // `number` is the default where nothing was written, and `Unset` where what was written is
  // not a port (`Ports.parse`), which whoever read it reports (`Tool#misported`) in place of
  // going on with a port nobody chose.
  case class Ported(setting: Setting of Text, default: Int, written: Optional[Sourced[Text]]):
    def number: Optional[Int] =
      written.lay[Optional[Int]](default): (written: Sourced[Text]) => Ports.parse(written.value)

    def valid: Boolean = number.present

  // What is said of a value which was to be a port, and is not one.
  private[pyrocosm] def notPort(subject: Text, written: Text): Text =
    t"$subject must be a port, a whole number from 0 to 65535, and not `$written`"

  // The exit statuses: `1`, `2`, `3` and `8` to `31` are Pyrocosm's, for the statuses above and
  // those to come; a tool's own are `32` to `99`, so that no tool's collides with the standard
  // ones, and `Harness.statuses` is the check a tool's suite makes of that; `130` is a command
  // the user interrupted, as a shell reports one, and is `Aborted`, above, for every tool. `4` to
  // `7` are nobody's, and no tool ends with one.
  val firstToolStatus: Int = 32
  val lastToolStatus: Int = 99

  // The standard subcommands and flags, in an object so that `Install` does not shadow
  // `exoskeleton.Install`, the error type, for the rest of this one.
  object ui:
    val About = Subcommand("about", "show this tool's name, version, runtime and swarm")
    val Install = Subcommand("install", "install shell tab-completions and the manpage")
    val Quit = Subcommand("quit", "stop the background daemon, and any web front-end it serves")

    // `serve` starts the web front-end in the daemon and returns; `serve stop` stops it. The
    // word is suggested only for a tool with a web front-end, through the hidden twin.
    val Serve = Subcommand("serve", "serve the web front-end from the daemon, in the background")
    val HiddenServe = Subcommand("serve", "serve the web front-end", hidden = true)
    val Stop = Subcommand("stop", "stop serving the web front-end")

    // The port the web front-end serves on: `--port` on the command line, or `port` in a config
    // file, which is also what starts it with the daemon; 0 is a free port behind the hub.
    val Port =
      Setting[Text](t"port", t"the port the web front-end serves on; 0 for one behind the hub")

    // `upgrade` is always accepted, but SUGGESTED only while a newer release is known: the
    // hidden twin is what `standard` matches against otherwise (`upgradeCommand`).
    val Upgrade = Subcommand("upgrade", "replace this executable with the newest release")

    val HiddenUpgrade =
      Subcommand("upgrade", "replace this executable with the newest release", hidden = true)

    val Version = Flag[Unit]("version", false, List('v'), "show the version")

    // `--terse`, or `-t`, asks for a report of one plain line for each finding, as a log, a
    // pipe and an agent are given without asking (`Manner`). A command which prints a report
    // reads it (`Tool.terse`) and prints with `Tool#report`.
    val Terse = Flag[Unit]("terse", false, List('t'), "one plain line per finding, for logs and CI")
    val Force = Flag[Unit]("force", false, List('f'), "overwrite an installed manpage")

    // `help`, and `help` with the words of a subcommand, show what the manpage says of it;
    // `--help` or `-h`, first on the line or straight after those words, shows the same.
    val Help = Subcommand("help", "show how this tool, or one of its subcommands, is used")
    val HelpFlag = Flag[Unit]("help", false, List('h'), "show how this tool is used")

    // The machine's hub, which every tool's daemon is linked to, and the subcommands of `hub`:
    // what they do is the machine's, and the same whichever tool is asked. Alone, it shows the
    // hub and every node on the swarm (`Swarm`).
    val Hub =
      Subcommand("hub", "see this machine's hub, and the Pyrocosm tools running here and elsewhere")

    val Halt = Subcommand("stop", "stop this machine's hub, until a tool is next used")

    val Restart =
      Subcommand("restart", "stop this machine's hub, and start it again from this tool's build")

    val HubLog = Subcommand("log", "show what this machine's hub has been doing")

    val Invite =
      Subcommand("invite", "invite another machine to join this one's swarm, in one word")

    val Join = Subcommand("join", "accept another machine's invitation, and stay linked to it")
    val Listen = Subcommand("listen", "accept other machines, as this machine's gateway")
    val Connect = Subcommand("connect", "keep a link to a configured machine open")
    val Ping = Subcommand("ping", "send a message to a configured machine and await its answer")
    val Identity = Subcommand("identity", "show this machine's identity, for another to declare")
    val Peers = Subcommand("peers", "list the machines this one has admitted by invitation")
    val Revoke = Subcommand("revoke", "refuse a machine this one admitted by invitation")
    val Log = Subcommand("log", "show what this daemon's node has been doing")

    val Disconnect =
      Subcommand("disconnect", "stop keeping a link to a machine, or stop accepting other machines")

    // How long an invitation may be accepted for: `--invite-expiry 30m`, `2h`, `1d`; an hour
    // unless said otherwise.
    val Expires =
      Setting[Text]
        ( t"inviteExpiry", t"how long the invitation may be accepted for, as 30m, 2h or 1d" )

    val Follow =
      Flag[Unit]("follow", false, proscenium.List('f'), "keep showing events until Ctrl+C")

    // The least a logged event must matter for `log` to show it.
    val Threshold =
      Setting[Text]
        ( t"logLevel", t"show only events at this level or above: fine, info, warn or fail" )

    // The port this machine accepts other machines on: `--port` or `-p` on the command line,
    // and `swarm-port` in a config file, since plain `port` is the web front-end's.
    val SwarmPort: Setting of Text =
      val description: Text = t"the port on which to accept other machines"

      new Setting(t"swarmPort", Flag[Text](t"port", false, List('p'), description), Unset):
        type Topic = Text

    // The words which describe this machine to another: what it is, or has, that a user of
    // another machine may choose it for. A tool's listener for other machines says them to
    // each caller (`PeerService`), and the daemon's node advertises them to the swarm.
    val Capability: Setting of Text =
      Setting[Text]
        ( t"capability", t"words describing this machine to another machine, ':'-separated" )

    // Every standard subcommand a command line may begin with, in the order `usage` lists
    // them: the one list `usage` and `reserved` are made from. `Serve` is listed only for a
    // tool with a web front-end, and is reserved for every tool. Last here, after every
    // subcommand it names has been made.
    val standard: List[Subcommand] =
      List(Help, About, Install, Quit, Upgrade, Hub, Log, Serve)

  // The first words which are every tool's, by name: `about`, `help`, `install`, `quit`,
  // `serve`, `hub`, `log` and `upgrade`. A tool which lets its users name things of their own that
  // a command line may begin with (a profile, a command of a build) refuses these names.
  val reserved: Set[Text] = ui.standard.map(_.name).to[Set]

  // The help tree a tool's manpage is written from. A tool which takes subcommands from the
  // place it is run in (the commands of a build file, say) names its `own`, and the manpage has
  // those and the standard ones alone: it is installed once, for every place, and so says
  // nothing of the one `install` happened to be run in. `help` still shows them there.
  private[pyrocosm] def manual(tree: Help, own: Optional[Set[Text]]): Help = own.lay(tree): own =>
    val kept: List[Help] = tree.subcommands.filter: node =>
      own.has(node.command) || reserved.has(node.command)

    tree.copy(subcommands = kept)

  // Where a command line asks for help with a flag: the words before its first flag, if that
  // flag is `--help` or `-h`. `fever --help` asks about `fever` and `fever run -h` about
  // `fever run`; `fever --force -h` does not ask, and neither does a line with no flag.
  // Whether the words are a subcommand, and the flag so the tool's rather than an operand's
  // (`fever script.scala --help` is the script's), is for whoever has the help to say.
  private[pyrocosm] def helpFlagged(words: List[Text]): Optional[List[Text]] =
    def recur(words: List[Text], before: List[Text]): Optional[List[Text]] = words match
      case word :: more =>
        if word == t"--help" || word == t"-h" then before.reverse
        else if word.starts(t"-") then Unset
        else recur(more, word :: before)

      case _ =>
        Unset

    recur(words, Nil)

  // The view of a help tree from the subcommand at `path`. Where there is no such subcommand
  // and the path begins with a standard one, it is the view from as far along the path as
  // there is one, so that `upgrade --help` and `hub ping farm -h` are answered with help, and
  // never by upgrading or pinging: a standard subcommand may be hidden, and so not in the tree
  // (`upgrade` while no release is newer), or be followed by an operand.
  private[pyrocosm] def helpView(tree: Help, path: List[Text]): Optional[Help] =
    def recur(path: List[Text]): Optional[Help] =
      tree.local(path).or:
        path match
          case head :: _ if reserved.has(head) => recur(path.reverse.skip(1).reverse)
          case _                               => Unset

    recur(path)

  // Whether a failure is the heap's exhaustion, or was caused by it.
  private[pyrocosm] def exhausted(error: Throwable | Null): Boolean = error match
    case null                    => false
    case error: OutOfMemoryError => true
    case error: Throwable        => error.getCause != error && exhausted(error.getCause)

  // What a backstop says of a failure: the JVM's own description of it, its class and its
  // message, since a `Throwable` has no other; and where it was thrown, the first `count`
  // frames of its stack, innermost first, each as its class, its method, and its file and line.
  private[pyrocosm] def crash(error: Throwable, count: Int): (Text, List[Text]) =
    val frames: List[Text] = StackTrace(error).frames.keep(count).map: frame =>
      val line: Text = frame.line.let(_.show).or(t"?")
      t"${frame.method.className}.${frame.method.method}(${frame.file}:$line)"

    (error.toString.tt, frames)

  // Stops the daemon a moment from now, once the command which failed has said so and ended.
  // A thread of the JVM's own, since a backstop has no monitor to run a task under, and a
  // halt, since a daemon out of memory cannot be relied on to shut down in order.
  private def retire(): Unit =
    val halt: Runnable = () =>
      try Thread.sleep(500L) catch case _: InterruptedException => ()
      java.lang.Runtime.getRuntime.nn.halt(Crashed.code)

    val thread: Thread = Thread(null, halt, "pyrocosm-retire", 0L)
    thread.setDaemon(true)
    thread.start()

  // A path beneath a directory, by its names from there.
  private def beneath(directory: Optional[Path on Linux], names: List[Text])
  :   Optional[Path on Linux] =

    names match
      case name :: more =>
        beneath(directory.let { directory => safely(directory / Name[Linux](name)) }, more)

      case _ =>
        directory

  // A configuration file's document, kept until the file changes (`Memo.document`), so that an
  // edit is honoured by the very next command with no daemon restart.
  private def document(file: Path on Linux): Optional[Tel] = Memo.document(file)

  // A table by name which every invocation's thread of the daemon reads and writes: a
  // proscenium registry, lent to one thread at a time. `claim` is the one step which must be
  // one: the name is taken only if nobody has it, and the caller is told whether it was.
  private[pyrocosm] final class Roster[value]()(using Map.Shape[Text, value]):
    private val held: Registry.Shared[Text, value] = Registry.Shared()

    def at(key: Text): Optional[value] = held(_.probe(key, Unset))
    def defines(key: Text): Boolean = held(_.defines(key))
    def update(key: Text, value: value): Unit = held(_(key) = value)
    def remove(key: Text): Optional[value] = held(_.pull(key, Unset))
    def entries: List[(Text, value)] = held(_.snapshot()).to[List]

    def claim(key: Text, value: value): Boolean = held: registry =>
      if registry.defines(key) then false else
        registry(key) = value
        true

  // The words of a `capability` setting as it is written, which is `:`-separated.
  def capabilities(written: Optional[Text]): List[Text] =
    written.lay(Nil: List[Text])(_.cut(t":").filter(_ != t""))

  // The services launched in this daemon, by tool name and keyword: at most one of each per
  // tool, for as long as the daemon lives, or until `quit`. The instances are pure, so the map
  // holds them without laundering.
  private val serving: Roster[Service] = Roster()

  // The services this daemon runs, as `<tool>/<keyword>` and the port each is reached on.
  def services: List[(Text, Int)] =
    ports.entries.map: (key, port) => (key, reached(key, port))

  // The port a launched service is reached on: the one it says it bound, else the one it was
  // asked to serve on.
  private def reached(key: Text, port: Int): Int =
    serving.at(key).lay(port) { (service: Service) => service.bound.or(port) }

  // The newest release each tool in this daemon knows of, by tool name, from the last check
  // (`refresh`); and the tools whose daily check has been started in this daemon.
  private val releases: Roster[Release] = Roster()
  private val checking: Roster[Boolean] = Roster()

  // How old a cached manifest may be before it is fetched again: the check is daily.
  private val checkInterval: Duration = 24.0*60.0*60.0*Second

  // A configuration source for the `Setting` cascade over one document: keyed by the setting's
  // canonical camelCase name, translated to its kebab-case TEL keyword, and applying the four
  // value rules below. A field with children is a block, and no setting's value: a `machine` or
  // a `credential` declared in a tool's file would otherwise also be that tool's setting of the
  // same name. The document is already resolved, so the configurator captures nothing.
  private def configurator(document: Optional[Tel]): Configurator =
    name =>
      listed(document, name).let: (atoms: List[Text]) =>
        if atoms.nil then t"true" else atoms.join(t":")

  // What the user says once for every tool: `$XDG_CONFIG_HOME/pyrocosm/config.tel`, whether or
  // not it exists; `Unset` if the environment names no configuration home.
  def sharedFile(using Environment): Optional[Path on Linux] =
    safely:
      Directories.configHome[Path on Linux] / Name[Linux](t"pyrocosm") / Name[Linux](t"config.tel")

  // The settings that file may give, which are the user's and no one tool's: the `language`
  // they read in, and the `editor-link` a place in a file is opened by (`Editor`). Any other
  // setting is a tool's own, and is not read from here.
  val sharedSettings: List[Text] = List(t"language", t"editorLink")

  // Has the renderers of this process link a place in a file as the user's settings say.
  private def attune()(using configurator: Configurator): Unit =
    Editor.prefer(configurator.read(t"editorLink").lay(Editor.default)(Editor(_)))

  // The shared file as the last source of the `Setting` cascade, for the settings it may give.
  def shared(using Environment): Configurator =
    val all: Configurator = configurator(sharedFile.let(document(_)))
    name => if sharedSettings.has(name) then all.read(name) else Unset

  // The streams a command prints through: the invocation's, plain where its output is not a
  // terminal or its environment has `NO_COLOR` (`Medium.stdio`). Every standard subcommand
  // prints through these, and so does every command a tool runs with `ambient`; a command with
  // an `execute` of its own takes them from here, so that the rule is asked in one place. Such
  // a command binds them to a `val`, vouched pure, before it gives them: a `given` written as
  // this call is made when it is first asked for, by a closure which holds the invocation, and
  // a task may not capture that. `ambient` has done so already, and gives its body everything
  // `execute` would, so a command seldom needs an `execute` of its own.
  def stdio(using invocation: Invocation, resident: Resident): Stdio =
    Medium.stdio(invocation.stdio, invocation.environment)

  // Reads (and so registers) a flag, and says whether it is present. NOT inline, and not
  // written at its use in `standard`: a `Flag`'s `apply()` is a transparent inline whose result
  // narrows to a `Prospective` only once it is expanded, and inside an inline method it is not
  // expanded when `.present` is resolved — which then finds `Optional`'s `present` on the
  // declared union, true for every handle, so every flag would read as present. Nor named
  // `present`, which an inline body resolves to that same extension applied as a function.
  // Public, for a tool's own inline dispatch, which has the same need.
  def flagPresent(flag: Flag of Unit)(using Cli, Interpreter): Boolean = flag().present

  // Whether the command line asks for a terse report: reads, and so registers, `--terse`.
  def terse(using Cli, Interpreter): Boolean = flagPresent(ui.Terse)

  // Whether every argument is a flag, or the value of one of the `valued`, which are the
  // settings that take a value: `serve --port 8080` is the daemon's `serve`, its `8080` the
  // value of `--port` and no word of the application's, while `serve repl` is the
  // application's own. A `-` alone is no word of the application's either, as it is the
  // start of an option still being typed.
  private def flagsOnly(arguments: List[Argument], valued: List[Flag | Setting]): Boolean =
    arguments.operands(valued).all: (argument: Argument) => argument().starts(t"-")

  // What a command line asks of the daemon's web front-end: to serve it, to stop serving it,
  // or neither, which leaves the line to the application.
  enum Serving:
    case Start, Stop, Neither

  // `serve` and `stop` are each matched once here, and so are each offered once as a command
  // line is completed: matching a `Subcommand` suggests it, and an arm for `serve stop` before
  // one for `serve` would offer `serve` twice. `valued` are the settings whose value may be
  // the word after them: the front-end's port, and with a tool's dispatch the settings its
  // services declare (`Tool#serviceSettings`), which `serve` takes as every command does.
  private[pyrocosm] def serving
    ( serve: Subcommand, arguments: List[Argument], valued: List[Flag | Setting] = List(ui.Port) )
    ( using Cli )
  :   Serving =

    arguments match
      case serve() :: rest =>
        rest match
          case Tool.ui.Stop() :: _          => Serving.Stop
          case _ if flagsOnly(rest, valued) => Serving.Start
          case _                            => Serving.Neither

      case _ =>
        Serving.Neither

  // Reads (and so registers) a setting, for the same reason. The values it may be given are
  // offered for it, after it or after its `=`, as a command line is completed. Public, as
  // `flagPresent` is.
  def settingValue
    ( setting:  Setting of Text,
      values:   Text is Discoverable = Discoverable.noSuggestions[Text] )
    ( using Cli, Interpreter, Configurator )
  :   Optional[Text] =

    given Text is Discoverable = values
    setting()

  // The ports of the services launched in this daemon, by tool name and keyword, for the
  // swarm to advertise.
  private val ports: Roster[Int] = Roster()

  // What this daemon serves, as the swarm advertises it: each service at the port it is reached
  // on. One which is still to bind a port of its own is nowhere yet, and is left out; but not
  // the web front-end, which says where it is through the presence, and which the swarm places.
  private def offered(tool: Tool): List[_root_.pyrocosm.Service] =
    val prefix: Text = t"${tool.name}/"

    ports.entries.bind: (key, port) =>
      if !key.starts(prefix) then Nil else
        val keyword: Text = key.skip(prefix.length)
        val number: Int = reached(key, port)

        if number == 0 && keyword != t"serve" then Nil
        else List(_root_.pyrocosm.Service(keyword, number))

  // The two services every tool's daemon asks of the machine's hub through its node: being the
  // machine's gateway (`swarm` in a config, on `swarm-port`, with `swarm-token` as the secret
  // callers present), and keeping links to the machines a `connect` line names. Both are the
  // machine's, not the tool's: the hub keeps them until `hub disconnect`, or until it ends,
  // which it does once its last tool has quit, so a tool quitting stops neither.
  private def gatewayService(tool: Tool): Service = new Service:
    def keyword: Text = t"swarm"
    def portKeyword: Text = t"swarmPort"
    def port: Int = Wire.port

    @scala.caps.unsafe.untrackedCaptures
    private var stopped: Optional[Promise[Unit]] = Unset

    def serve(number: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit =
      val waiting: Promise[Unit] = Promise()
      stopped = waiting
      val token: Optional[Text] = settings(t"swarmToken").let(Machine.secret(_))
      Swarm.of(tool.name).let(_.wantGateway(number, token))
      safely(waiting.attend())

    def stop(): Unit = stopped.let(_.offer(()))

  private[pyrocosm] def swarmServices(tool: Tool): List[Service] =
    List(gatewayService(tool), connectService(tool))

  private def connectService(tool: Tool): Service = new Service:
    def keyword: Text = t"connect"
    def portKeyword: Text = t"connectPort"
    def port: Int = 0

    @scala.caps.unsafe.untrackedCaptures
    private var stopped: Optional[Promise[Unit]] = Unset

    // A service has no invocation, and so no project: the machines are those the user's own
    // configuration and the shared file declare.
    def serve(number: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit =
      import environments.javaBaseEnvironment
      val known: List[Machine] = Machine.resolve(List(tool.userConfig, Machine.shared))
      val names: List[Text] = settings(t"connect").lay(Nil: List[Text])(_.cut(t":"))
      val waiting: Promise[Unit] = Promise()
      stopped = waiting

      Swarm.of(tool.name).let: swarm =>
        known.filter { machine => names.has(machine.name) }.each: machine => swarm.connect(machine)

      safely(waiting.attend())

    def stop(): Unit = stopped.let(_.offer(()))

  // Offers the configured machines' names at the argument after a swarm subcommand.
  private def suggestMachines(rest: List[Argument], known: List[Machine])(using Cli): Unit =
    rest.head.let: argument =>
      val names: List[Suggestion] = known.map: machine => Suggestion(machine.name, operand = true)
      summon[Cli].suggest(argument, names, t"", t"")

  // Offers the machines this one admitted by invitation, for the argument after `hub revoke`.
  private def suggestPeers(rest: List[Argument], admitted: List[Text])(using Cli): Unit =
    rest.head.let: argument =>
      val names: List[Suggestion] = admitted.map: name => Suggestion(name, operand = true)
      summon[Cli].suggest(argument, names, t"", t"")

  private def uptime(startTime: Long): Text = Timing.show(aviation.now().long - startTime)

  private def mebibytes(bytes: Long): Text = t"${(bytes/(1024*1024)).show} MiB"

  // One row of a table in `about`: a key, and its value. A row whose value is unknown is
  // left out, rather than shown empty.
  private case class Fact(key: Text, value: Text)

  private def facts(rows: (Text, Optional[Text])*): List[Fact] =
    val all: List[(Text, Optional[Text])] = List(rows*)
    all.bind: (key, value) => value.let(Fact(key, _)).lay(Nil: List[Fact])(List(_))

  // The faint, right-aligned keys of `about`'s tables, beside their values.
  private val faint: Chroma = Chroma(0x808080)

  // Each section of `about` as a table, its keys padded to the widest key of every section, so
  // that the values of all of them line up. The keys never wrap; a value too long for the line
  // wraps. With no title row and no rules at all: a blank line between the tables is all that
  // sets one section apart from the next.
  private def tables(sections: List[List[Fact]], width: Int): List[List[Teletype]] =
    import tableStyles.minimalTableStyle
    import textMetrics.uniformMetric
    import columnAttenuation.ignoreAttenuation

    val facts: List[Fact] = sections.bind(identity(_))
    val keyWidth: Int = facts.map(_.key.length).fold(0)(_.max(_))

    def key(fact: Fact): Teletype = e"${Fg(faint)}(${fact.key.pad(keyWidth, Rtl)})"
    def value(fact: Fact): Teletype = e"${fact.value}"

    val scaffold: Scaffold[Fact, Teletype] =
      Scaffold[Fact]
        ( Column(e"", TextAlignment.Right, sizing = columnar.Fixed(keyWidth))(key),
          Column(e"")(value) )

    // A grid's first section is its title row, which escritoire always lays out; it is dropped.
    sections.map: facts =>
      val grid: Grid[Teletype] = scaffold.tabulate(facts).grid(width)

      val rows: List[Table.Section[Teletype]] = grid.sections match
        case _ :: rows => rows
        case _         => Nil

      Grid(rows, grid.style).render.to[List]

  extension (tool: Tool)
    // The version this build of the tool was published as, from the `META-INF/pyrocosm/<name>/
    // version` resource its build writes (see the tool's build.mill): a release's `X.Y.Z`, a
    // snapshot's `X.Y.Z-<hex>`, or a development build's tree hash; `unknown` if no build wrote
    // one.
    def version: Text = tool.resource(t"version").or(t"unknown")

    // The date this build was released, `YYYY-MM-DD`, from the `META-INF/pyrocosm/<name>/date`
    // resource its build writes beside the version: the release's date, or for any other build
    // the date of the commit it was built from. `Unset` if no build wrote one.
    def releaseDate: Optional[Text] = tool.resource(t"date")

    // The trimmed contents of the `META-INF/pyrocosm/<name>/<file>` resource its build wrote,
    // read through the thread's context classloader, which is the loader that sees the tool's
    // own jar under Burdock. `Unset` if there is no such resource.
    def resource(file: Text): Optional[Text] =
      Resources.text(t"META-INF/pyrocosm/${tool.name}/$file").let(_.trim)

    // The version as a `Semver`, which only a release's (or a snapshot's) version is: `Unset`
    // for a development build, whose version is a tree hash.
    def releaseVersion: Optional[Semver] = safely(tool.version.as[Semver])

    // The nearest `.pyrocosm/<name>/config.tel` at or above `directory`, or `Unset` if no ancestor
    // has one. The FILE is what is sought: neither a `.pyrocosm` holding only other tools'
    // directories, nor a `.pyrocosm/<name>` without a `config.tel` (holding only state, say),
    // ends the search.
    def repoFile(directory: Text): Optional[Path on Linux] =
      Filing.nearest(directory, t".pyrocosm", tool.name, t"config.tel")

    // `$XDG_CONFIG_HOME/<name>/config.tel`, from the invocation's environment, whether or not it
    // exists.
    def userFile(using Environment): Optional[Path on Linux] =
      safely:
        Directories.configHome[Path on Linux] / Name[Linux](tool.name) / Name[Linux](t"config.tel")

    def repoConfig(directory: Text): Optional[Tel] = tool.repoFile(directory).let(Tool.document(_))
    def userConfig(using Environment): Optional[Tel] = tool.userFile.let(Tool.document(_))

    // The credential called `name`, resolved through the cascade every Pyrocosm tool shares:
    // the repository's `config.tel`, then the user's `<name>/config.tel`, then the shared
    // `$XDG_CONFIG_HOME/pyrocosm/credentials.tel`, then a built-in default for a well-known
    // name (`anthropic` reads `ANTHROPIC_API_KEY`). The first declaration wins, and its sources
    // are tried in order (see `Credential`). `Unset` if no source yields a value.
    def credential(name: Text, directory: Text)(using Environment, WorkingDirectory)
    :   Optional[Text] =

      val declared: List[Credential] =
        Credential.resolve(List(tool.repoConfig(directory), tool.userConfig, Credential.shared))

      (declared + Credential.defaults).filter(_.name == name).head.let(_.obtain())

    // The configuration files as one source for the `Setting` cascade, the repository's file
    // taking priority over the user's. The caller composes the properties and the environment
    // ahead of it (`standard` does so).
    def configurator(directory: Text)(using Environment): Configurator =
      Tool.configurator(tool.repoConfig(directory)) ++ Tool.configurator(tool.userConfig) ++
        Tool.shared

    // Wraps an application's dispatch with the standard subcommands. `dispatch` is the
    // application's own `arguments match`, run when none of the standard subcommands applies; it
    // receives the full `Configurator` cascade for its `Setting's: the flag, then the `<name>.*`
    // system property, the `<NAME>_*` environment variable, the repository's `config.tel` —
    // resolved from the INVOCATION's working directory (each daemon client has its own), never
    // the daemon process's — and the user's.
    //
    // Matching a `Subcommand` also SUGGESTS it, so `about`, `install`, `quit` and `serve` are
    // offered by tab-completion alongside the application's own subcommands, and the help tree
    // behind the manpage descends into them. `--version` is offered for `<name> -<TAB>` without
    // being attached to every subcommand. An application with a flag-first arm of its own still
    // sees
    // its invocation, since only a present `--version` is consumed here.
    //
    // HELP is answered before anything else: `<name> help [subcommand...]`, and `--help` or `-h`
    // first on the line or straight after the words of a subcommand, print what the manpage
    // says of it, from the same tree, on standard output, and end with status 0. A `--help`
    // after anything which is not a subcommand is not taken: it is an operand's, or the
    // application's to refuse.
    // `inline`, so that `dispatch` is expanded in place: as a closure it would capture the
    // `Cli` and `Resident` that are also passed here, which separation checking (on in
    // the tools' builds) rejects. The flags are read through `present`, below, and never here.
    inline def standard(inline dispatch: Configurator ?=> Execution)
      ( using cli: Cli, service: Resident, monitor: Monitor, environment: Environment )
      ( using Interpreter )
    :   Execution =

      val directory: Text = cli.workingDirectory.directory()
      given prefix: Configurator.Prefix = Configurator.Prefix(tool.name)

      given configurator: Configurator =
        Configurator.properties ++ Configurator.environment ++ tool.configurator(directory)

      Tool.attune()

      tool.launch()
      tool.report()

      // `--version` is read only when the first argument is a flag, so that it is registered
      // where a flag can stand without being attached to every subcommand; it is read
      // unconditionally there, because reading is what registers it. The subcommands are matched
      // only when the head is NOT a flag: matching a `Subcommand` suggests it, and a suggestion at
      // the cursor takes precedence over the flag list, so trying them at `<name> --ver<TAB>`
      // would hide the flags. An empty head (the word being completed, or the help tree's probe
      // of the root) registers the flag too, for the manpage, but is never a present flag.
      // `--help` is registered in the same places, and read by where it stands, before any of
      // this (`flaggedHelp`): a flag is present wherever on the line it is, and a `--help`
      // after an operand is not the tool's. The settings the tool's services declare are
      // registered there too (`declare`): they are the daemon's, and no one subcommand's.
      val help: Optional[Help] = tool.flaggedHelp

      arguments match
        case _ if help.present =>
          execute(tool.explain(help))

        case Argument(head) :: _ if head.starts(t"-") =>
          Tool.flagPresent(Tool.ui.HelpFlag)
          tool.declare()
          val version: Boolean = Tool.flagPresent(Tool.ui.Version)
          if version then execute(tool.showVersion()) else dispatch

        case Argument(head) :: rest =>
          if head == t"" then
            Tool.ui.Version()
            Tool.ui.HelpFlag()
            tool.declare()

          arguments match
            case Tool.ui.About() :: _ =>
              execute(tool.about(directory))

            case Tool.ui.Help() :: rest =>
              val words: List[Text] = rest.map: (argument: Argument) => argument()
              execute(tool.describe(words))

            case Tool.ui.Install() :: _ =>
              val force: Boolean = Tool.flagPresent(Tool.ui.Force)
              execute(tool.install(force))

            case Tool.ui.Quit() :: _ =>
              execute(tool.quit())

            // `log`: what this daemon's node has been doing.
            case Tool.ui.Log() :: _ =>
              val follow: Boolean = Tool.flagPresent(Tool.ui.Follow)

              val level: Log.Level =
                Swarming.level(Tool.settingValue(Tool.ui.Threshold, Swarming.thresholds))

              execute(tool.swarmLog(follow, level))

            // The `hub` subcommands: each arm reads what it needs through the non-inline
            // helpers and hands the work to `Swarming`, so that the inlined dispatch stays small.
            // `hub` is matched once, and what follows it in a match of its own: matching a
            // `Subcommand` suggests it, so an arm for each of `hub`'s subcommands which began
            // with `hub` again would offer `hub` once for every one of them.
            case Tool.ui.Hub() :: following =>
              following match
                case Tool.ui.Invite() :: _ =>
                  val port: Tool.Ported = tool.port(Tool.ui.SwarmPort, Wire.port)

                  val token: Optional[Text] = configurator.read(t"swarmToken")
                  val expires: Optional[Text] = Tool.settingValue(Tool.ui.Expires)

                  port.number match
                    case number: Int => execute(tool.swarmInvite(number, token, expires))
                    case _           => execute(tool.misported(port))

                case Tool.ui.Join() :: rest =>
                  val words: List[Text] = rest.map: (argument: Argument) => argument()
                  execute(tool.swarmJoin(words))

                case Tool.ui.Listen() :: _ =>
                  val port: Tool.Ported = tool.port(Tool.ui.SwarmPort, Wire.port)

                  val token: Optional[Text] = configurator.read(t"swarmToken")

                  port.number match
                    case number: Int => execute(tool.swarmListen(number, token))
                    case _           => execute(tool.misported(port))

                case Tool.ui.Connect() :: rest =>
                  val known: List[Machine] = Swarming.machines(tool, directory)
                  Tool.suggestMachines(rest, known)
                  val words: List[Text] = rest.map: (argument: Argument) => argument()
                  execute(tool.swarmConnect(words, known))

                case Tool.ui.Disconnect() :: rest =>
                  val known: List[Machine] = Swarming.machines(tool, directory)
                  Tool.suggestMachines(rest, known)
                  val words: List[Text] = rest.map: (argument: Argument) => argument()
                  execute(tool.swarmDisconnect(words))

                case Tool.ui.Ping() :: rest =>
                  val known: List[Machine] = Swarming.machines(tool, directory)
                  Tool.suggestMachines(rest, known)
                  val words: List[Text] = rest.map: (argument: Argument) => argument()
                  execute(tool.swarmPing(words, known))

                case Tool.ui.Identity() :: _ =>
                  val port: Tool.Ported = tool.port(Tool.ui.SwarmPort, Wire.port)

                  port.number match
                    case number: Int => execute(tool.swarmIdentity(number))
                    case _           => execute(tool.misported(port))

                case Tool.ui.Peers() :: _ =>
                  execute(tool.swarmPeers())

                case Tool.ui.Revoke() :: rest =>
                  Tool.suggestPeers(rest, Swarming.admitted(tool))
                  val words: List[Text] = rest.map: (argument: Argument) => argument()
                  execute(tool.swarmRevoke(words))

                case Tool.ui.Halt() :: _ =>
                  execute(tool.hubStop())

                case Tool.ui.Restart() :: _ =>
                  execute(tool.hubRestart())

                case Tool.ui.HubLog() :: _ =>
                  val follow: Boolean = Tool.flagPresent(Tool.ui.Follow)
                  execute(tool.hubLog(follow))

                case _ =>
                  execute(tool.swarmStatus())

            case _ =>
              val upgrade: Subcommand = tool.upgradeCommand
              val serve: Subcommand = tool.serveCommand

              // `serve` alone, or with flags, is the daemon's, as `serve stop` is; `serve` with
              // any other word after it is the application's own, as `gallery serve repl` is,
              // and is left to its dispatch. Which it is, is asked once (`Tool.serving`).
              val valued: List[Flag | Setting] = Tool.ui.Port :: tool.serviceSettings

              Tool.serving(serve, arguments, valued) match
                case Tool.Serving.Start =>
                  // The front-end's own port, or the one configured under a keyword of its
                  // own, is `startServing`'s to find where nothing is written for `port`.
                  val port: Tool.Ported = tool.port(Tool.ui.Port, 0)
                  val written: Boolean = port.written.present

                  port.number match
                    case number: Int =>
                      execute(tool.startServing(if written then number else Unset))

                    case _ =>
                      execute(tool.misported(port))

                case Tool.Serving.Stop =>
                  execute(tool.stopServing())

                case Tool.Serving.Neither => arguments match
                  case upgrade() :: _ =>
                    // The manifest is fetched afresh for a real invocation only — never for a
                    // tab-completion — so that `upgrade` sees a release published since the daily
                    // check. Two `execute` blocks, not one returning a three-way union of
                    // statuses, which capture checking rejects (soundness#1811).
                    cli match
                      case _: Invocation => tool.refresh(force = true)
                      case _             => ()

                    // The release is tested for by type, and `Unset` falls through to the
                    // default case: a value pattern for `Unset` is not seen, under
                    // `-Ycheck-all-patmat`, to cover the opaque type `Unset`.
                    tool.available match
                      case release: Release => execute(tool.stage(release))
                      case _                => execute(tool.noUpgrade())

                  case _ =>
                    dispatch

        case _ =>
          dispatch

    // Launches every service the configuration asks for (`serve`, `listen`, …), once per
    // daemon. Runs on every invocation, since the daemon starts with the first of them, but
    // only for a real invocation: never for a tab-completion or the help tree's probe. The
    // task runs under the daemon's own monitor, which the `cli` block supplies, so it outlives
    // the client that happened to start it.
    //
    // A service whose port is written as something which is not a port is not started, and the
    // invocation is told so, on standard error, for as long as it is so written: a port nobody
    // chose is not taken in its place.
    private def launch()
      ( using cli:          Cli,
              resident:     Resident,
              monitor:      Monitor,
              configurator: Configurator,
              environment:  Environment,
              interpreter:  Interpreter )
    :   Unit =

      cli match
        case invocation: Invocation =>
          tool.check()

          // The machine's hub, started if this daemon finds none, and the daemon's node on the
          // swarm, a leaf of it, started with the first invocation: it advertises whatever
          // services this daemon has launched. The leaf starts a hub again should the hub go.
          Presence.shared.prefix() = t"/${tool.name}"
          pyrocosm.ensure(tool.name, tool.version, wanted = true)

          // The names this daemon's sessions, runs or builds are called are the machine's.
          Names.establish()

          // The node advertises the words of `capability`, as a listener of the tool's says
          // them in its handshake: from its flag, where a service of the tool declares the
          // setting, and from the configuration. They are the node's from when it starts.
          val capability: Optional[Text] =
            tool.serviceSettings.seek(_.name == Tool.ui.Capability.name)
            . let { (setting: Setting of Text) => Tool.settingValue(setting) }
            . or(configurator.read(Tool.ui.Capability.name))

          val swarm: Swarm =
            Swarm.start
              ( tool.name,
                tool.version,
                () => Tool.offered(tool),
                Tool.capabilities(capability),
                revive = () => pyrocosm.ensure(tool.name, tool.version) )

          // The daemon's passage to the hub, which is the machine's one HTTP server: what
          // this process has mounted (its web front-end, its MCP server) the hub answers for.
          Passages.attend(swarm)

          tool.allServices.each: (service: Service) =>
            val wanted: Boolean = service.always || configurator.read(service.keyword).present
            val key: Text = Text(s"${tool.name.s}/${service.keyword.s}")

            if wanted && !Tool.serving.defines(key) then
              val settings: Text -> Optional[Text] = tool.reader(service)
              val written: Optional[Text] = settings(service.portKeyword)

              written.lay[Optional[Int]](service.port)(Ports.parse(_)) match
                case port: Int =>
                  if Tool.serving.claim(key, service) then
                    Tool.ports(key) = port
                    async(service.serve(port, settings))

                case _ =>
                  given Stdio = Tool.stdio(using invocation, resident)
                  val subject: Text = t"`${service.portKeyword.uncamel.kebab}`"
                  val reason: Text = Tool.notPort(subject, written.or(t""))
                  val unstarted: Text = t"`${service.keyword}` was not started"
                  tool.complain(CliBolts(CliBolts.notPort), t"$unstarted: $reason")

        case _ =>
          ()

    // Runs `service` interactively from an invocation (`<tool> serve`, `<tool> listen`), unless
    // the daemon already runs it, in which case nothing more is needed; returns when it stops.
    // Its settings are read from the cascade alone; given `settings`, which is `reader`'s to
    // make before the `execute` block this is called in, the flags of those it declares are
    // read too.
    def run(service: Service, port: Int)
      ( using monitor: Monitor, probate: Probate, configurator: Configurator )
    :   Unit =

      tool.run(service, port, configurator.read(_))

    def run(service: Service, port: Int, settings: Text => Optional[Text])
      ( using monitor: Monitor, probate: Probate )
    :   Unit =

      val key: Text = Text(s"${tool.name.s}/${service.keyword.s}")

      if Tool.serving.claim(key, service) then
        Tool.ports(key) = port

        try service.serve(port, settings) finally
          Tool.serving.remove(key)
          Tool.ports.remove(key)

    // Starts the daily check for a newer release, once per daemon, for a released build whose
    // configuration does not say `no-upgrade-check`. The task runs under the daemon's monitor,
    // so it outlives the invocation that started it, and it never raises: a failed check leaves
    // the last known release in place.
    private def check()
      ( using monitor: Monitor, configurator: Configurator, environment: Environment )
    :   Unit =

      val wanted: Boolean =
        tool.releaseVersion.present && !configurator.read(t"noUpgradeCheck").present

      if wanted && Tool.checking.claim(tool.name, true) then
        async:
          while true do
            tool.refresh(force = false)
            snooze(24*Hour)

    // The tool's directories under the XDG homes: `$XDG_CACHE_HOME/<name>` for what can be
    // made again, `$XDG_STATE_HOME/<name>` for what cannot (records of runs, say), and the
    // runtime directory for sockets and locks; and, for a project, a cache of its own under
    // the tool's, named by the digest of the project's root, so that two checkouts of one
    // project never share one.
    def cacheDirectory(using Environment): Optional[Path on Linux] =
      safely(Xdg.cacheHome[Path on Linux] / Name[Linux](tool.name))

    def stateDirectory(using Environment): Optional[Path on Linux] =
      safely(Xdg.stateHome[Path on Linux] / Name[Linux](tool.name))

    def runtimeDirectory(using Environment): Optional[Path on Linux] =
      safely(Xdg.runtimeDir[Path on Linux]).or(Unset).let: directory =>
        safely(directory / Name[Linux](tool.name))

    def projectCache(root: Text)(using Environment): Optional[Path on Linux] =
      Shares.cache(tool.name, root)

    // What the tool keeps for a project which cannot be made again (its history, say), under
    // the tool's state directory, named as the project's cache is: so that it is not in the
    // repository, and two checkouts of one project never share it.
    def projectState(root: Text)(using Environment): Optional[Path on Linux] =
      Shares.state(tool.name, root)

    // A file or a directory beneath one of the tool's directories, by its names from there:
    // `Fume.statePath(t"runs")`, `Fury.cachePath(t"store", t"pending")`. `Unset` where the
    // environment names no home for it, or a name cannot be a file's.
    def cachePath(names: Text*)(using Environment): Optional[Path on Linux] =
      Tool.beneath(tool.cacheDirectory, List(names*))

    def statePath(names: Text*)(using Environment): Optional[Path on Linux] =
      Tool.beneath(tool.stateDirectory, List(names*))

    def runtimePath(names: Text*)(using Environment): Optional[Path on Linux] =
      Tool.beneath(tool.runtimeDirectory, List(names*))

    // The sources of the `Setting` cascade which are the invocation's own, and no file's: the
    // `<name>.*` system property, then the `<NAME>_*` environment variable. A setting's flag,
    // which is ahead of both, is read by the setting itself.
    private def invoked(using Environment): Configurator =
      given prefix: Configurator.Prefix = Configurator.Prefix(tool.name)
      Configurator.properties ++ Configurator.environment

    // A setting's value with where it was written (`Tool.Origin`), which the cascade does not
    // say: the invocation's sources are asked first, and then each configuration file, in the
    // cascade's order. This reads, and so registers, the setting, as reading it does; and like
    // that it is done outside `execute`.
    def sourced
      ( setting: Setting of Text,
        values:  Text is Discoverable = Discoverable.noSuggestions[Text] )
      ( using cli: Cli, interpreter: Interpreter, environment: Environment )
    :   Optional[Tool.Sourced[Text]] =

      val directory: Text = cli.workingDirectory.directory()

      val direct: Optional[Text] =
        Tool.settingValue(setting, values)(using cli, interpreter, invoked)

      Tool.sourced
        ( direct,
          Tool.configurator(tool.repoConfig(directory)).read(setting.name),
          (Tool.configurator(tool.userConfig) ++ Tool.shared).read(setting.name) )

    // A list-valued setting, with where it was written. ONE source gives the whole list, the
    // first in the cascade to say anything: a flag replaces the list a file configures, and
    // the project's file the user's, and nothing is merged. The invocation writes the entries
    // separated by `:`, as `--classpath a.jar:b.jar`, and a file writes a field for each, so
    // an entry of a file may have a `:` in it. `Unset` where no source says anything. The
    // `values` are what is offered for the setting as a command line is completed, as they are
    // for `sourced`: the one reading registers the setting with them, so that a list of paths
    // which completes as a pathname is not read once for that and again for its entries.
    def list
      ( setting: Setting of Text,
        values:  Text is Discoverable = Discoverable.noSuggestions[Text] )
      ( using cli: Cli, interpreter: Interpreter, environment: Environment )
    :   Optional[Tool.Sourced[List[Text]]] =

      val directory: Text = cli.workingDirectory.directory()

      val direct: Optional[Text] =
        Tool.settingValue(setting, values)(using cli, interpreter, invoked)

      val name: Text = setting.name

      def shared: Optional[List[Text]] =
        if !Tool.sharedSettings.has(name) then Unset
        else Tool.listed(Tool.sharedFile.let(Tool.document(_)), name)

      Tool.sourced
        ( direct.let(Tool.separated(_)),
          Tool.listed(tool.repoConfig(directory), name),
          Tool.listed(tool.userConfig, name).or(shared) )

    // The path a setting names, and the paths a list-valued one does, each resolved by where
    // it was written (`Project.resolve`). Each takes the `values` offered for the setting as a
    // command line is completed, as `sourced` and `list` do.
    def path
      ( setting: Setting of Text,
        project: Project,
        values:  Text is Discoverable = Discoverable.noSuggestions[Text] )
      ( using Cli, Interpreter, Environment )
    :   Optional[Path on Linux] =

      tool.sourced(setting, values).let(project.resolve(_))

    def paths
      ( setting: Setting of Text,
        project: Project,
        values:  Text is Discoverable = Discoverable.noSuggestions[Text] )
      ( using Cli, Interpreter, Environment )
    :   List[Path on Linux] =

      project.paths(tool.list(setting, values))

    // A port setting as it is written, to be read outside `execute` as any setting is; inside,
    // its `number` is the port, or is `Unset` and `misported` says why.
    def port(setting: Setting of Text, default: Int)
      ( using Cli, Interpreter, Environment )
    :   Tool.Ported =

      Tool.Ported(setting, default, tool.sourced(setting))

    def port(port: Tool.PortSetting)(using Cli, Interpreter, Environment): Tool.Ported =
      tool.port(port.setting, port.default)

    // A port which is not one, `↯/f.14.12`: named by its flag if the invocation wrote it, which
    // is a command line not understood, and by its keyword if a configuration file did, which
    // is a configuration which is not valid.
    def misported(port: Tool.Ported)(using Stdio): Tool.UsageError.type | Tool.Misconfigured.type =
      val written: Text = port.written.let(_.value).or(t"")
      val filed: Boolean = port.written.lay(false)(_.origin != Tool.Origin.Invocation)

      val subject: Text =
        if filed then t"`${port.setting.name.uncamel.kebab}`"
        else Flag.serialize(port.setting.flag.name)

      tool.complain(CliBolts(CliBolts.notPort), Tool.notPort(subject, written))
      if filed then Tool.Misconfigured else Tool.UsageError

    // Reads, and so registers, every setting the tool's services declare, where a flag of the
    // tool itself can stand: so each has a flag, is completed, and is in the manpage.
    def declare()(using Cli, Interpreter, Configurator): Unit =
      tool.serviceSettings.each: (setting: Setting of Text) => Tool.settingValue(setting)

    // What a service reads its settings through: one it declares from its flag, then the rest
    // of the cascade; any other from the cascade, by its name. The declared ones are read now,
    // while the invocation's command line is there to read, and the reader holds what they
    // were. It outlives the invocation whose configurator it reads through, and a task may
    // retain only what is durable, so it is vouched pure here: a setting is read from the
    // daemon's configuration, which outlives every client.
    def reader(service: Service)
      ( using cli: Cli, interpreter: Interpreter, configurator: Configurator )
    :   Text -> Optional[Text] =

      val flagged: List[(Text, Text)] = service.declared.bind: (setting: Setting of Text) =>
        Tool.settingValue(setting).lay(Nil: List[(Text, Text)]): (value: Text) =>
          List((setting.name, value))

      scala.caps.unsafe.unsafeAssumePure: (name: Text) =>
        flagged.filter(_(0) == name).head.let(_(1)).or(configurator.read(name))

    // The cached manifest, `$XDG_CACHE_HOME/<name>/upgrade.tsv`, so that a daemon restarted
    // within a day of the last check does not fetch again.

    private def manifestCache(using Environment): Optional[Path on Linux] =
      tool.cacheDirectory.let: directory => safely(directory / Name[Linux](t"upgrade.tsv"))

    // The newest release, from the cache if it is fresh enough and `force` is not set, and
    // otherwise fetched (and cached). Whatever is learned is remembered for `available`; `Unset`
    // if nothing could be read.
    private def refresh(force: Boolean)(using Environment): Optional[Release] =
      val cache: Optional[Path on Linux] = tool.manifestCache

      val cached: Optional[Release] =
        if force then Unset else cache.let: file =>
          safely(summon[FilesystemBackend on Linux].stat(file, true)).let: stat =>
            val age: Duration = now() - Instant.of[Unix](stat.modified)

            if age < Tool.checkInterval then safely(file.read[Text]).let(Release.parse(_))
            else Unset

      val release: Optional[Release] = cached.or:
        safely(Release.manifestUrl(tool.name).as[HttpUrl].fetch().receive[Text]).let: text =>
          Release.parse(text).also:
            // The directory may not exist yet, and a write into a missing directory fails.
            tool.cacheDirectory.let: directory =>
              safely:
                if !directory.existent() then directory.create[Directory](CreateFlag.Parents)
                (directory / Name[Linux](t"upgrade.tsv")).write(text)

      release.let: release => Tool.releases(tool.name) = release

      release

    // The newest release this daemon knows of, if it is newer than the running build: by build
    // id when the launcher gave the daemon one, and by version otherwise.
    private def available(using resident: Resident): Optional[Release] =
      Tool.releases.at(tool.name).let: release =>
        val newer: Boolean =
          if resident.buildId > 0 then release.build > resident.buildId
          else
            tool.releaseVersion.let: current => safely(release.version.as[Semver]).let(current < _)
            . or(false)

        if newer then release else Unset

    // The `upgrade` subcommand to match: suggested while a newer release is known, hidden
    // otherwise. Either way the word is accepted.
    private def upgradeCommand(using resident: Resident): Subcommand =
      if tool.available.present then Tool.ui.Upgrade else Tool.ui.HiddenUpgrade

    // The `serve` subcommand to match: suggested for a tool with a web front-end, hidden
    // otherwise, when the word is still accepted, and answered.
    private def serveCommand: Subcommand =
      if tool.web.present then Tool.ui.Serve else Tool.ui.HiddenServe

    // The project the working directory is in (see `Project`).
    def project(directory: Text): Project =
      val file: Optional[Path on Linux] = tool.repoFile(directory)

      val root: Path on Linux =
        file.let(_.parent).let(_.parent).let(_.parent).or(unsafely(directory.as[Path on Linux]))

      Project(root, file, file.let(Tool.document(_)), safely(directory.as[Path on Linux]))

    // How every tool says that something is wrong: on standard error, the tool's name, the
    // code of what is wrong, and a sentence. Usage errors, failures and diagnostics alike are
    // said so, and never on standard output, which is for what a command was asked for.
    def complain(code: fulminate.Bolt, message: Text)(using Stdio): Unit =
      Err.println(t"${tool.name}: ${code.label} $message")

    // A command's report, printed: rich at a terminal, a plain line for each diagnostic where
    // `terse` was asked for, an agent ran the command or its output is not a terminal, and
    // with annotations in a GitHub Actions workflow (`Manner.detect`); a diagnostic on
    // standard error and every other block on standard output (`Reports.print`); at the width
    // every tool prints at. `terse` is `Tool.terse`, read outside `execute`.
    def report(blocks: List[Block], terse: Boolean = false)
      ( using Stdio, Environment, Resident, Text is Measurable, Hyphenation, Table.Style, Gauging,
              Gaugeable.Glyphs )
    :   Unit =

      tool.report(blocks, Manner.detect(terse), TerminalRenderer())

    // The same, in a manner the command has already asked for, since its board and its
    // reporter are made by it too, and through a renderer of its own where it has one.
    def report(blocks: List[Block], manner: Manner, renderer: TerminalRenderer)
      ( using Stdio, Environment )
    :   Unit =

      Reports.print(blocks, tool.columns, manner, renderer)

    // What ends an invocation which a failure escaped: an `Error`, such as the daemon running
    // out of memory, or an exception no command anticipated, which a silent backstop would end
    // with status 1 or 2 and no word, as though tests had failed or the command line were
    // wrong. It is reported on standard error after its code, `↯/f.14.11`, which carries the
    // code of what escaped where that has one, with where it was thrown; and the invocation
    // ends with `Tool.Crashed`. A tool makes it the backstop of its `cli` block:
    // `given Backstop = Fume.backstop`, in place of `import backstops.silentBackstop`.
    //
    // A daemon which has run out of memory is not one to keep: what it holds is whatever was
    // half-made when it failed, and the next command would fail as this one did, or wait for
    // ever on a thread which died. It says how its heap is set, and then stops, so that the
    // next command starts another.
    def backstop: Backstop = new Backstop:
      def handle(error: Throwable)(using Stdio): Exit =
        safely:
          val cause: fulminate.Bolt = error match
            case error: fulminate.Error => error.bolt
            case _                      => fulminate.Bolt.Uncoded

          val (description, frames) = Tool.crash(error, 8)
          val code: fulminate.Bolt = CliBolts(CliBolts.crashed).carrying(cause)
          tool.complain(code, t"${Tool.Crashed.description}: $description")
          frames.each: frame => Err.println(t"    at $frame")

          if Tool.exhausted(error) then
            val megabytes: Long = _root_.pyrocosm.Platform.heapLimit.long/(1024L*1024L)
            val variable: Text = t"${tool.name.upper}_JAVA_OPTIONS"

            val heap: Text = t"the daemon's heap of ${megabytes.show} MB is exhausted"
            val remedy: Text = t"A larger one is set with $variable, as $variable=-Xmx12g"
            val stopped: Text = t"$heap, and it has stopped"
            Err.println(t"${tool.name}: $stopped. $remedy, and is the next daemon's")

            Tool.retire()

        Tool.Crashed.exit

    // A command line which was not understood, `↯/f.14.1`: an unknown subcommand, an operand
    // which is missing or one too many, or options the command does not take (`strays`, as
    // `arguments.strays` finds them), which are named before the `synopsis` of how the command
    // is written, `fever run <file> [arguments...]`.
    def misuse(synopsis: Text, strays: List[Text] = Nil)(using Stdio): Tool.UsageError.type =
      val unknown: Text = strays match
        case _ :: _ :: _ => t"unknown options ${strays.join(t", ")}; "
        case stray :: _  => t"unknown option $stray; "
        case _           => t""

      tool.complain(CliBolts(CliBolts.usage), t"${unknown}usage: $synopsis")
      Tool.UsageError

    // A subcommand or a feature which is not implemented yet, `↯/f.14.2`: `what` is the subject
    // of the sentence, as `fever compile` is.
    def unimplemented(what: Text)(using Stdio): Tool.Unimplemented.type =
      tool.complain(CliBolts(CliBolts.unimplemented), t"$what is not implemented yet")
      Tool.Unimplemented

    // A machine a command names which no configuration declares, `↯/f.14.5`.
    def unconfigured(name: Text)(using Stdio): Tool.NoMachine.type =
      tool.complain(CliBolts(CliBolts.noMachine), t"no machine named $name is configured")
      Tool.NoMachine

    // A credential a command needs and `credential` did not yield, `↯/f.14.6`.
    def uncredentialed(name: Text)(using Stdio): Tool.NoCredential.type =
      tool.complain(CliBolts(CliBolts.noCredential), t"no credential named $name is configured")
      Tool.NoCredential

    // The usage a tool prints when its command line is not understood, as a misuse of it: its
    // own subcommands, then the standard ones (`Tool.ui.standard`), each with its description.
    // `<name> help` lists the same, with their options, and is not an error.
    def usage(own: List[Subcommand])(using Stdio): Tool.UsageError.type =
      val standard: List[Subcommand] = Tool.ui.standard.filter: subcommand =>
        subcommand != Tool.ui.Serve || tool.web.present

      val all: List[Subcommand] = own + standard
      val width: Int = all.map(_.name.length).fold(0)(_.max(_))

      def description(subcommand: Subcommand): Text = subcommand.description match
        case text: Text         => text
        case teletype: Teletype => teletype.plain
        case _                  => t""

      import textMetrics.uniformMetric

      tool.misuse(t"${tool.name} <subcommand>")
      Err.println(t"")

      all.each: subcommand =>
        val line: Text = t"  ${subcommand.name.pad(width + 4)}${description(subcommand)}"
        Err.println(line)

      Tool.UsageError

    // The help a command line asks for with `--help` or `-h`: the tool's own, or that of the
    // subcommand whose words the flag follows. `Unset` where the line does not ask, or where
    // what is before the flag is not a subcommand, when the flag is left to the application.
    // Only an invocation is answered: the help tree is made by running the dispatch again as a
    // completion, for each subcommand, and those runs must not ask for it in turn.
    private def flaggedHelp(using cli: Cli, resident: Resident): Optional[Help] =
      cli match
        case _: Invocation =>
          val words: List[Text] = cli.arguments.map: (argument: Argument) => argument()
          Tool.helpFlagged(words).let(tool.help(_))

        case _ =>
          Unset

    // The help tree, which is the manpage's, as seen from the subcommand at `path`
    // (`Tool.helpView`); the tool's own opens with its prose, as its manpage does. A
    // subcommand's view has the options of what is above it, and `--version` is left out of
    // it: it is read first on the line and nowhere else.
    private def help(path: List[Text])(using resident: Resident): Optional[Help] =
      val tree: Help = resident.help().copy(description = tool.prose)
      val version: Text = Flag.serialize(Tool.ui.Version.name)

      Tool.helpView(tree, path).let: view =>
        if view.command == tree.command then view
        else view.copy(parameters = view.parameters.filter(_.name != version))

    // Prints help, on standard output, at the width everything else is printed at. The help is
    // always there, since `standard` asks for this only when it is, in a guard which cannot
    // bind it.
    private def explain(help: Optional[Help])
      ( using invocation: Invocation, resident: Resident, environment: Environment )
    :   Exit =

      given Stdio = Tool.stdio
      val width: Int = Medium.columns(invocation.termcap)
      help.let: help => Out.println(help.teletype(width))
      Exit.Ok

    // `<name> help [subcommand...]`: the help of the tool, or of the subcommand the words
    // name. Words which name none are a misuse.
    private def describe(words: List[Text])
      ( using invocation: Invocation, resident: Resident, environment: Environment )
    :   Exit | Tool.UsageError.type =

      given Stdio = Tool.stdio

      tool.help(words.filter(!_.starts(t"-"))) match
        case help: Help => tool.explain(help)
        case _          => tool.misuse(t"${tool.name} help [subcommand...]")

    // The width to render at: the terminal's, from `COLUMNS` in the invocation's environment
    // when it is set, else 100 where nothing says; and never more than 160 (`Medium.columns`,
    // where the rule is written).
    def columns(using Environment): Int = Medium.columns

    // Where the web front-end on `port` is found: under the machine's hub for a port of 0,
    // which the hub holds, and at the port itself otherwise. The hub's origin is on the port
    // the hub says it is, which is not its usual one where that was taken when it started;
    // and on the usual one if the hub has not said within a few seconds, which is where it
    // will most likely be.
    def address(port: Int): Text =
      if port != 0 then t"http://localhost:${port.toString.tt}/" else
        def said(swarm: Swarm): Optional[Int] = Presences.hub(swarm.nodes(), swarm.node)

        // A daemon which has just started has not yet heard where the hub's origin is, and
        // would give the usual port, which may be another's: it waits a few seconds to hear.
        def heard(swarm: Swarm, attempts: Int): Optional[Int] =
          val port: Optional[Int] = said(swarm)

          if port.present || attempts == 0 then port else
            Thread.sleep(100L)
            heard(swarm, attempts - 1)

        val origin: Int = Swarm.of(tool.name).let(heard(_, 30)).or(pyrocosm.port)

        t"http://localhost:${origin.toString.tt}/${tool.name}/"

    // Starts the web front-end in the daemon, on the port asked for, else the configured one,
    // else the front-end's own, unless the daemon serves it already: the invocation returns at
    // once, and the front-end runs until `serve stop` or `quit`. The task runs under the
    // daemon's monitor, which outlives the invocation, as a configured `serve` does.
    private def startServing(port: Optional[Int])
      ( using invocation:   Invocation,
              resident:     Resident,
              monitor:      Monitor,
              configurator: Configurator )
    :   Tool.NoWeb.type | Exit =

      given Stdio = Tool.stdio

      def noWeb: Tool.NoWeb.type =
        tool.complain(CliBolts(CliBolts.noWeb), Tool.NoWeb.description)
        Tool.NoWeb

      tool.web.lay[Tool.NoWeb.type | Exit](noWeb): (web: Web) =>
        val key: Text = Text(s"${tool.name.s}/${web.keyword.s}")

        val chosen: Int =
          port.or:
            configurator.read(web.portKeyword).let(Ports.parse(_)).or(web.port)

        if !Tool.serving.claim(key, web) then
          val running: Int = Tool.ports.at(key).or(chosen)
          Out.println(t"${tool.name}: already serving at ${tool.address(running)}")
        else
          val settings: Text -> Optional[Text] =
            scala.caps.unsafe.unsafeAssumePure: (name: Text) => configurator.read(name)

          Tool.ports(key) = chosen
          async(web.serve(chosen, settings))
          val stopping: Text = t"`${tool.name} serve stop` stops it"
          Out.println(t"${tool.name}: serving at ${tool.address(chosen)} ($stopping)")

        Exit.Ok

    // Stops the web front-end the daemon serves, leaving the daemon running.
    private def stopServing()(using invocation: Invocation, resident: Resident)
    :   Tool.NotServing.type | Exit | Tool.NoWeb.type =

      given Stdio = Tool.stdio

      def notServing: Tool.NotServing.type =
        tool.complain(CliBolts(CliBolts.notServing), Tool.NotServing.description)
        Tool.NotServing

      tool.web match
        case web: Web =>
          val key: Text = Text(s"${tool.name.s}/${web.keyword.s}")

          Tool.serving.remove(key).lay[Tool.NotServing.type | Exit](notServing):
            (service: Service) =>
              service.stop()
              Tool.ports.remove(key)
              Out.println(t"${tool.name}: stopped serving")
              Exit.Ok

        case _ =>
          tool.complain(CliBolts(CliBolts.noWeb), Tool.NoWeb.description)
          Tool.NoWeb

    // Reports, once and on standard error, what the launcher did with a staged upgrade: this
    // invocation's launcher checked `.pending` before it connected, so its verdict is already on
    // disk. Nothing is printed for a tab-completion or the help tree's probe.
    private def report()(using cli: Cli, resident: Resident, environment: Environment): Unit =
      cli match
        case invocation: Invocation =>
          given Stdio = Tool.stdio(using invocation)

          Upgrade.outcome.let: outcome =>
            outcome.result match
              case Upgrade.Outcome.Result.Applied =>
                Err.println(t"${tool.name}: upgraded to ${tool.version}")

              case result =>
                val reason: Message = result.communicate
                val code: fulminate.Bolt = CliBolts(CliBolts.upgradeFailed, 5)
                tool.complain(code, t"the staged upgrade was not applied: $reason")

            Upgrade.acknowledge()

        case _ =>
          ()

    // `upgrade` when nothing newer is known: the manifest has just been fetched afresh by
    // `standard`, so this is the newest release, or the check could not reach it.
    private def noUpgrade()(using invocation: Invocation, resident: Resident)
    :   Tool.NoUpgrade.type =

      given Stdio = Tool.stdio
      val newest: Text = t"no release newer than ${tool.name} ${tool.version} is known"
      tool.complain(CliBolts(CliBolts.noUpgrade), newest)
      Tool.NoUpgrade

    // `upgrade` when `release` is newer: downloads its executable for this platform, checks the
    // digest, and stages it for the launcher to verify and apply. An executable built without a
    // key cannot be upgraded in place, and is told how to reinstall instead.
    private def stage(release: Release)
      ( using invocation: Invocation, resident: Resident, environment: Environment )
    :   Tool.UpgradeFailed.type | Exit =

      given Stdio = Tool.stdio

      if Upgrade.pending then
        Out.println(t"An upgrade is already staged, and takes effect when ${tool.name} next runs")
        Exit.Ok
      else if !Upgrade.enabled then
        val name: Text = tool.name
        val unkeyed: Text = t"$name ${release.version} is available, but this executable has no key"
        tool.complain(CliBolts(CliBolts.upgradeFailed, 1), unkeyed)
        Err.println(t"Reinstall it with: curl -fsSL https://propensive.dev/${tool.name} | sh")
        Tool.UpgradeFailed
      else
        val platform: Optional[Text] = Release.platform
        val executable: Optional[Release.Executable] = platform.let(release.executable(_))

        def failed(variant: Int, message: Text): Tool.UpgradeFailed.type =
          tool.complain(CliBolts(CliBolts.upgradeFailed, variant), message)
          Tool.UpgradeFailed

        val missing: Text = t"${tool.name} ${release.version} has no executable for this platform"

        executable.lay[Tool.UpgradeFailed.type | Exit](failed(2, missing)): executable =>
          Err.println(t"Downloading ${tool.name} ${release.version} for ${platform.or(t"?")}...")

          val corrupt: Text =
            t"the download failed, or did not have the digest the release promised"

          val download: Optional[Data] = Release.download(executable)

          download.lay[Tool.UpgradeFailed.type | Exit](failed(3, corrupt)): data =>
            recover:
              case error: Upgrade.Error =>
                failed(4, t"the upgrade could not be staged: ${error.message}")

            . protect:
                Upgrade.stage(data)
                val name: Text = tool.name
                val version: Text = release.version
                Out.println(t"$name $version is staged, and takes effect when $name next runs")
                Exit.Ok

    private def showVersion()(using invocation: Invocation, resident: Resident): Exit =
      given Stdio = Tool.stdio
      Out.println(tool.version)
      Exit.Ok

    private def about(directory: Text)
      ( using invocation:  Invocation,
              service:     Resident,
              environment: Environment,
              monitor:     Monitor )
    :   Exit =

      given Stdio = Tool.stdio

      val repo: Text = tool.repoFile(directory).let(_.encode).or(t"none")

      // A file which may be there, as `about` names it: its path, and whether it is absent.
      def named(file: Optional[Path on Linux]): Text =
        file.lay(t"unknown"): file =>
          if file.existent() then file.encode else t"${file.encode} (absent)"

      val upgrade: Optional[Text] = tool.available.let: release =>
        t"${release.version} is available; run `${tool.name} upgrade`"

      val build: Optional[Text] = if service.buildId > 0 then service.buildId.show else Unset

      val facts: List[Tool.Fact] =
        Tool.facts
          ( t"Tool"     -> tool.name,
            t"Version"  -> tool.version,
            t"Released" -> tool.releaseDate,
            t"Website"  -> t"https://propensive.dev/pyrocosm/${tool.name}",
            t"Platform" -> Release.platform,
            t"Build"    -> build,
            t"Upgrade"  -> upgrade,
            t"Licence"  -> t"Apache 2.0" )

      val heap: _root_.pyrocosm.Platform.Heap = _root_.pyrocosm.Platform.heap

      val memory: Text =
        t"${Tool.mebibytes(heap.used.long)} used of ${Tool.mebibytes(heap.allocated.long)} " +
          t"allocated, ${Tool.mebibytes(heap.limit.long)} at most"

      val swarm: Optional[Swarm] = Swarm.of(tool.name)
      val absent: Text = t"not started"

      val nodes: Optional[Text] = swarm.let: swarm =>
        val all: Sequence[Advert] = swarm.nodes()
        val local: Int = all.count(_.node.shares(swarm.node))
        t"${all.size.show} (${local.show} on this machine, ${(all.size - local).show} elsewhere)"

      val links: Optional[Text] = swarm.let: swarm =>
        val kept: List[Swarm.Connection] = swarm.connections

        if kept.nil then t"none" else kept.map: connection =>
          val linked: Boolean = connection.standing.heard.present
          t"${connection.machine.name} (${if linked then t"linked" else t"trying"})"

        . join(t", ")

      val gateway: Optional[Text] = swarm.let: swarm =>
        swarm.listening.lay(t"no"): port => t"accepting other machines on port ${port.show}"

      // The hub's version is Pyrocosm's own, and its record says which tool started it. A hub
      // of an earlier Pyrocosm names no starter, and gave that tool's version as its own.
      val hub: Optional[Text] = swarm.let: swarm =>
        swarm.hub.lay(t"not linked"): node =>
          val record: Optional[_root_.pyrocosm.Registry.Record] =
            _root_.pyrocosm.Registry(_root_.pyrocosm.Registry.directory).hub()

          val starter: Optional[Text] = record.let: record =>
            if record.pid == node.pid then record.starter else Unset

          starter.lay(t"pid ${node.pid.show}, started by version ${node.version}"): starter =>
            t"pid ${node.pid.show}, version ${node.version}, started by $starter"

      // Each service of the tool this daemon is running, with the port it is reached on: one
      // behind the hub, or still to take a port of its own, is named without one.
      val running: List[(Text, Int)] =
        val prefix: Text = t"${tool.name}/"

        Tool.services.bind: (key, port) =>
          if key.starts(prefix) then List((key.skip(prefix.length), port)) else Nil

        . stdlib.sortBy(_(0).s).to(List)

      val services: Text =
        if running.nil then t"none" else running.map: (keyword, port) =>
          if port == 0 then keyword else t"$keyword (port ${port.show})"

        . join(t", ")

      // After the user's own file, the three every tool shares, under
      // `$XDG_CONFIG_HOME/pyrocosm/`: each is named whether or not it is there.
      val details: List[Tool.Fact] =
        Tool.facts
          ( t"PID"           -> _root_.pyrocosm.Platform.pid.show,
            t"Uptime"        -> Tool.uptime(service.startTime),
            t"Services"      -> services,
            t"Memory"        -> memory,
            t"Threads"       -> _root_.pyrocosm.Platform.threads.show,
            t"Java"          -> _root_.pyrocosm.Platform.property(t"java.version"),
            t"Executable"    -> service.executable.encode,
            t"User config"   -> named(tool.userFile),
            t"Shared config" -> named(Tool.sharedFile),
            t"Credentials"   -> named(Credential.sharedFile),
            t"Machines"      -> named(Machine.sharedFile),
            t"Machine"       -> swarm.let(_.node.machine).or(absent),
            t"Hub"           -> hub.or(absent),
            t"Swarm nodes"   -> nodes.or(absent),
            t"Gateway"       -> gateway.or(absent),
            t"Links"         -> links.or(absent),
            t"Linked from"   -> swarm.let(_.visitors.size.show).or(absent) )

      // What depends on where the tool was invoked, apart from the tool and the machine.
      val here: List[Tool.Fact] = Tool.facts(t"Directory" -> directory, t"Repo config" -> repo)
      val width: Int = Medium.columns(invocation.termcap)

      Banner.lines(tool.name).each(Out.println(_))

      Tool.tables(List(facts, details, here), width).each: table =>
        Out.println(t"")
        table.each(Out.println(_))

      Exit.Ok

    // Installs the tool's shell tab-completions and its manpage. `Completions.ensure` writes the
    // zsh/bash/fish completion script (the same call the built-in `{admin} install` uses); it
    // needs an `Entrypoint`, which the ambient Ethereal `Resident` supplies (it extends
    // `Entrypoint`). The manpage's structure comes from `service.help()` — the same subcommand
    // and flag tree the completions register, discovered by re-running the dispatch in completion
    // mode — so `man <name>` can never disagree with the CLI, and the EXIT STATUS section is
    // populated from the `Status` unions of the `execute` blocks. `force = true` for the
    // completions installs even when the tool is not yet on the `PATH`, so a freshly-built binary
    // can set itself up before being installed as a command.
    private def install(force: Boolean)
      ( using invocation: Invocation, service: Resident )
      ( using erased permit: Effectful )
    :   Tool.InstallFailed.type | Exit =

      given Stdio = Tool.stdio

      // The `Resident` extends `Entrypoint`, and `Completions.ensure` accepts a TRACKED
      // `Entrypoint^`, so the service is passed on with its capture intact, without laundering.
      given entrypoint: (Entrypoint^{service}) = service
      given manual: Manpages.Manual = Manpages.Manual(prose = tool.prose, version = safely(tool.version.as[Semver]))

      recover:
        // `exoskeleton.Install`, qualified: the bare name `Install` is the subcommand in `Tool.ui`.
        case error: exoskeleton.Install.Error =>
          val code: fulminate.Bolt = CliBolts(CliBolts.installFailed).carrying(error.bolt)
          tool.complain(code, Tool.InstallFailed.description)
          Tool.InstallFailed

      . protect:
          Completions.ensure(force = true).each(Out.println(_))

          Manpages.install(Tool.manual(service.help(), tool.own).roff, force) match
            case Manpages.InstallResult.Installed(path) =>
              Out.println(t"Installed the manpage to $path")

            case Manpages.InstallResult.AlreadyInstalled(path) =>
              Out.println(t"A manpage is already installed at $path; use --force to overwrite it")

            case Manpages.InstallResult.NoWritableLocation =>
              val unwritable: Text = t"no writable location was found for the manpage"
              tool.complain(CliBolts(CliBolts.installFailed, 1), unwritable)

          Exit.Ok

    // The `hub` subcommands, and `log`, each a thin wrapper around `Swarming` with the invocation's
    // standard streams in scope.
    private def swarmInvite(port: Int, token: Optional[Text], expires: Optional[Text])
      ( using invocation:  Invocation,
              resident:    Resident,
              monitor:     Monitor,
              environment: Environment )
    :   Swarming.Swarmed =

      given Stdio = Tool.stdio
      val lifetime: Optional[Duration] = expires.let(Swarming.lifetime(_))

      if expires.present && lifetime.absent then
        val form: Text = t"an expiry is a whole number and a unit: 30m, 2h, 1d"
        tool.complain(CliBolts(CliBolts.usage), form)
        Tool.UsageError
      else
        Swarming.invite(tool, port, token, lifetime.or(3600.0*Second))

    private def swarmJoin(words: List[Text])
      ( using invocation:  Invocation,
              resident:    Resident,
              monitor:     Monitor,
              environment: Environment )
    :   Swarming.Swarmed =

      given Stdio = Tool.stdio

      words match
        case word :: name :: _ => Swarming.join(tool, word, name)
        case word :: _         => Swarming.join(tool, word, Unset)

        case _ =>
          tool.misuse(t"${tool.name} hub join <invitation> [name]")

    private def swarmListen(port: Int, token: Optional[Text])
      ( using invocation:  Invocation,
              resident:    Resident,
              monitor:     Monitor,
              environment: Environment )
    :   Swarming.Swarmed =

      given Stdio = Tool.stdio
      Swarming.listen(tool, port, token)

    private def swarmConnect(words: List[Text], known: List[Machine])
      ( using invocation: Invocation, resident: Resident, monitor: Monitor )
    :   Swarming.Connected =

      given Stdio = Tool.stdio

      words match
        case name :: _ =>
          known.seek(_.name == name) match
            case machine: Machine => Swarming.connect(tool, machine)

            case _ =>
              tool.unconfigured(name)

        case _ =>
          tool.misuse(t"${tool.name} hub connect <machine>")

    private def swarmDisconnect(words: List[Text])
      ( using invocation: Invocation, resident: Resident, monitor: Monitor )
    :   Swarming.Connected =

      given Stdio = Tool.stdio

      words match
        case name :: _ => Swarming.disconnect(tool, name)
        case _         => Swarming.deafen(tool)

    private def swarmPing(words: List[Text], known: List[Machine])
      ( using invocation: Invocation, resident: Resident, monitor: Monitor )
    :   Exit | Tool.RemoteFailed.type | Tool.NoMachine.type | Tool.UsageError.type =

      given Stdio = Tool.stdio

      words match
        case name :: note =>
          known.seek(_.name == name) match
            case machine: Machine => Swarming.ping(tool, machine, note.join(t" "))

            case _ =>
              tool.unconfigured(name)

        case _ =>
          tool.misuse(t"${tool.name} hub ping <machine> [note]")

    private def swarmIdentity(port: Int)
      ( using invocation: Invocation, resident: Resident, environment: Environment )
    :   Swarming.Pinged =

      given Stdio = Tool.stdio
      Swarming.identity(tool, port)

    private def swarmPeers()
      ( using invocation: Invocation, resident: Resident, environment: Environment )
    :   Swarming.Swarmed =

      given Stdio = Tool.stdio
      Swarming.peers(tool)

    private def swarmRevoke(words: List[Text])
      ( using invocation: Invocation, resident: Resident, environment: Environment )
    :   Swarming.Swarmed =

      given Stdio = Tool.stdio

      words match
        case name :: _ => Swarming.revoke(tool, name)

        case _ =>
          tool.misuse(t"${tool.name} hub revoke <name>")

    private def swarmLog(follow: Boolean, level: Log.Level)
      ( using invocation: Invocation, resident: Resident, monitor: Monitor )
    :   Exit =

      given Stdio = Tool.stdio
      Swarming.log(follow, level)

    private def swarmStatus()(using invocation: Invocation, resident: Resident, monitor: Monitor)
    :   Swarming.Connected =

      given Stdio = Tool.stdio
      Swarming.status(tool)

    private def hubStop()(using invocation: Invocation, resident: Resident, monitor: Monitor)
    :   Exit =

      given Stdio = Tool.stdio
      Swarming.stop(tool)

    private def hubRestart()(using invocation: Invocation, resident: Resident, monitor: Monitor)
    :   Swarming.Pinged =

      given Stdio = Tool.stdio
      Swarming.restart(tool)

    private def hubLog(follow: Boolean)
      ( using invocation: Invocation, resident: Resident, monitor: Monitor )
    :   Exit =

      given Stdio = Tool.stdio
      Swarming.hubLog(follow)

    // Stops the front-end this daemon serves, if any, then the daemon itself. The shutdown is
    // deferred until this invocation's exit status has been delivered, so the client returns
    // cleanly.
    private def quit()(using invocation: Invocation, service: Resident, monitor: Monitor): Exit =
      given Stdio = Tool.stdio

      tool.allServices.each: (service: Service) =>
        val key: Text = Text(s"${tool.name.s}/${service.keyword.s}")
        Tool.serving.remove(key).let(_.stop())
        Tool.ports.remove(key)

      Swarm.stop(tool.name)
      Out.println(t"${tool.name}: stopping the daemon")
      service.shutdown()
      Exit.Ok

// A command-line tool built on Pyrocosm, as its daemon knows it: the command's name, which is
// also the name of its configuration directories, the prose that opens its manpage, and the
// web front-end it can serve, if it has one. There is one `Tool` per application, and its
// `standard` method gives the application the subcommands every Pyrocosm tool shares —
// `about`, `install`, `upgrade`, `quit` and `--version` — and the configuration files every tool
// reads, without touching how the application defines its own subcommands and flags.
//
// Configuration comes from two TEL files: the repository's `.pyrocosm/<name>/config.tel`,
// found by walking up from the invocation's working directory exactly as `.git` is found, so a
// tool can be invoked from anywhere inside a project; and the user's own
// `$XDG_CONFIG_HOME/<name>/config.tel` (`~/.config/<name>/config.tel` by default). The
// repository's file takes priority over the user's. Both feed the `Configurator` cascade an
// exoskeleton `Setting` reads, after its command-line flag, a `<NAME>_`-prefixed environment
// variable and a `<name>.`-prefixed system property.
//
// The SCHEMA of a `config.tel` is the settings themselves: each `Setting`'s camelCase name
// maps to a kebab-case TEL keyword (the same derivation as its `--flag`). Four value rules:
//
//   classpath out/tests.jar     # a keyword with an atom: the setting's value is that atom
//   fail-fast                   # a bare keyword (a TEL flag): reads as `true`
//   classpath out/util.jar      # a REPEATED keyword: the atoms join with ':', so a multi-entry
//                               # classpath is written one entry per line
//   machine farm                # a keyword with CHILDREN is a block, which Pyrocosm or the tool
//     port 8421                 # reads for itself (`Machine`, `Credential`), and never the
//                               # value of a setting, even one of the same name
//
// Two keywords are read by `Tool` itself, for a tool with a `web` front-end: `port` is the
// port it serves on, and a bare `serve` asks for the front-end to be launched when the daemon
// starts, so that it is simply there, for as long as the daemon lives, without a `serve`
// command ever being run. A third, `no-upgrade-check`, turns off the daily check for a newer
// release (below).
//
// One setting is the user's rather than any tool's, and so is read last of all from a file
// every tool shares, `$XDG_CONFIG_HOME/pyrocosm/config.tel`: `language`, the language the
// user reads in (`fr`, or with a region `fr-CA`), which a web front-end opens its pages in
// unless a reader has chosen another there. A tool's own configuration may still say
// otherwise for itself.
//
// UPGRADES. Once a day, in the background of the daemon, a released tool fetches the manifest of
// its newest release (`Release`). When that is newer than the running build, the `upgrade`
// subcommand is offered by tab-completion; it is accepted at any time, and fails with
// `NoUpgrade` when there is nothing newer. `upgrade` downloads the executable for this platform,
// checks its digest, and stages it for the launcher (`Upgrade.stage`), which verifies its
// signature against the key in the RUNNING executable and swaps it in at the start of the next
// invocation — so the daemon never replaces itself, and the launcher's verdict is read, reported
// once, and acknowledged by the next invocation (`report`). A development build, whose version
// is not a release's, never checks.
//
// SUBCOMMANDS OF A PLACE. A tool may take subcommands from where it is run, as Fury takes the
// commands of a build file. Such a tool names its `own` subcommands, and its manpage, which is
// installed once for every place, has those and the standard ones alone (`Tool.manual`).
case class Tool
  ( name:     Text,
    prose:    Text,
    web:      Optional[Tool.Web]  = Unset,
    services: List[Tool.Service]  = Nil,
    own:      Optional[Set[Text]] = Unset ):

  // Every daemon-lifetime service the tool offers: its web front-end, if any, the rest, and the
  // swarm's own two, which every tool has.
  def allServices: List[Tool.Service] =
    web.lay(services) { web => web :: services } + Tool.swarmServices(this)

  // Every setting those services declare: what a tool adds to the options a command of its own
  // takes (`arguments.strays`, `arguments.operands`) where it reads one of them itself.
  def serviceSettings: List[Setting of Text] = allServices.bind(_.declared)
