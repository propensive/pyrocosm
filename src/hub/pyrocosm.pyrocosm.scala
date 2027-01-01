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

import java.nio.file as jnf

import soundness.{Registry as _, *}

import environments.javaBaseEnvironment
import probates.cancelProbate
import strategies.throwUnsafely
import threads.platformThreads
import webserverErrorPages.minimalErrorPage

// The `pyrocosm` process: one per machine, the hub of every Pyrocosm tool's node on it. A tool's
// daemon starts it (`ensure`) when the registry names no live hub, from the daemon's own
// classpath, as a JVM of its own; it runs `main`, which starts the `Hub` if it can take the
// hub's lock — two daemons which start one at once leave one — and ends once no leaf has been
// linked to it for a while, or when the JVM is told to stop. It serves the machine's one web
// origin, every tool's front-end under it (`Portal`), on `port` — 8090, which fume's dashboard
// had — or, while that is taken, on a port of its own, which it advertises either way. What it
// does is logged to a file beside the registry, since no invocation reaches its journal.
object pyrocosm:
  // How long the hub outlives its last leaf, which also covers its start, before any has linked.
  val grace: Duration = 30.0*Second

  // The port of the machine's web origin, from the table of the fixed ports.
  val port: Int = Ports.hub

  // How long a hub started by a daemon is given to register itself before another is started.
  val patience: Duration = 10.0*Second

  // The variables the hub needs of the daemon's environment: where the registry, the identity
  // and the shared files are.
  private val inherited: List[Text] =
    List
      ( t"HOME",
        t"USER",
        t"PATH",
        t"XDG_RUNTIME_DIR",
        t"XDG_STATE_HOME",
        t"XDG_CONFIG_HOME",
        t"XDG_CACHE_HOME",
        t"TMPDIR" )

  private def registry(using Environment): Registry = Registry(Registry.directory)

  // The log the hub writes, beside its record.
  private def logFile(using Environment): Optional[jnf.Path] =
    Registry.directory.let: directory => jnf.Path.of(directory.encode.s).nn.resolve("hub.log").nn

  // Pyrocosm's own version, from the `META-INF/pyrocosm/pyrocosm/version` resource its build
  // writes into this module's jar, as a tool's build writes the tool's: a release's `X.Y.Z`, a
  // snapshot's `X.Y.Z-<hex>`, or a development build's. It is what the hub gives as its version,
  // whichever tool started it; `unknown` if no build wrote one. Read through the loader of the
  // hub's own classes, which is the one that has the jar.
  def version: Text =
    Classloader[Hub].resource(t"META-INF/pyrocosm/pyrocosm/version").let(_.utf8.trim).or(t"unknown")

  // Whether a live hub is registered.
  def running(using Environment): Boolean = registry.hub().present

  // When this JVM last started a hub, if it has; none is started again until `patience` has
  // passed, since one started will register itself within it, and one which could not start
  // would only fail again.
  private var spawned: Optional[Instant over Unix] = Unset

  // Starts a hub for this machine, if none is registered and this JVM has not just started one,
  // and returns at once: a tool's node links to the hub whenever it has registered itself, so
  // nothing need wait for it. Whether a hub is registered now. `tool` and `version` are the
  // daemon's, which the hub records as what started it; its own version is Pyrocosm's.
  //
  // A hub which was stopped on purpose (`stop`) is not started again by a daemon which merely
  // finds it gone; it is by one which is `wanted`, as the daemon of a tool which has just been
  // invoked is.
  def ensure(tool: Text, version: Text, wanted: Boolean = false)(using environment: Environment)
  :   Boolean =

    if wanted && registry.resting then registry.rouse()

    if running then true else if registry.resting then false else
      val due: Boolean = synchronized:
        val moment: Instant over Unix = now()
        val due: Boolean = spawned.lay(true)(moment - _ > patience)
        if due then spawned = moment
        due

      if due then spawn(tool, version)
      false

  // Where the hub's log is, for `<tool> hub log`.
  def log(using Environment): Optional[Path on Linux] =
    Registry.directory.let: directory => safely(directory / "hub.log")

  // The registered hub's record, if a live one is registered.
  def record(using Environment): Optional[Registry.Record] = registry.hub()

  // Stops the machine's hub, if one is registered, and marks it stopped on purpose, so that the
  // daemons linked to it do not start another: it is asked to end, as an interrupt asks, and
  // waited for, for a few seconds. Its record, if there was one; the record of a hub which has
  // gone is deleted as it is next read.
  def stop()(using Environment): Optional[Registry.Record] =
    registry.hub().let: record =>
      registry.rest()
      val found: java.util.Optional[java.lang.ProcessHandle] =
        java.lang.ProcessHandle.of(record.pid).nn


      if found.isPresent then
        val handle: java.lang.ProcessHandle = found.get.nn
        handle.destroy()

        try handle.onExit.nn.get(5L, java.util.concurrent.TimeUnit.SECONDS)
        catch case _: Exception => ()

      synchronized { spawned = Unset }
      record

  // Stops the hub, if there is one, and starts another from this JVM's classpath, which is how
  // a hub of an older Pyrocosm is replaced by this one; waits until it has registered itself,
  // for as long as `patience`. Whether it has.
  def restart(tool: Text, version: Text)(using Environment): Boolean =
    stop()
    registry.rest()
    synchronized { spawned = now() }
    spawn(tool, version)
    val limit: Long = java.lang.System.currentTimeMillis + (patience.value*1000.0).toLong

    while !running && java.lang.System.currentTimeMillis < limit do Thread.sleep(100L)

    registry.rouse()
    running

  // How many times a hub of this JVM's Pyrocosm is started in place of an older one, for
  // one asking: a daemon of an older Pyrocosm may start its own in the moment the hub is
  // gone, and a hub which was started twice over is then left as it is.
  val attempts: Int = 2

  // Has the machine's hub give way to one started from this JVM's classpath, if it is of an
  // older Pyrocosm than this JVM's (`Succession`), for the daemon whose node is `swarm`. A
  // hub which has no door for editors is stopped; one which has is asked to retire, and
  // left if it attends an editor, or cannot be asked. The daemons which find the hub gone
  // start none meanwhile, since it is marked as stopped on purpose until the new one is
  // registered. Whether a hub was replaced.
  def succeed(swarm: Swarm)(using Monitor, Probate, Environment): Boolean =
    val tool: Text = swarm.node.tool
    var replaced: Boolean = false
    var tries: Int = 0
    var going: Boolean = true

    // The hub this daemon is linked to is the new one, or is waited for to be.
    def linked(): Unit =
      val limit: Long = java.lang.System.currentTimeMillis + (patience.value*1000.0).toLong

      def joined: Boolean =
        record.lay(true): record => swarm.hub.lay(false)(_.pid == record.pid)

      while !joined && java.lang.System.currentTimeMillis < limit do Thread.sleep(100L)

    // The hub is asked to retire, with the mark set before it is asked, so that no daemon
    // which sees it go starts another; and is waited for to be gone.
    def retired(hub: Registry.Record): Boolean =
      if Editorway.retire(swarm, hub.pid, () => registry.rest()) then
        val found: java.util.Optional[java.lang.ProcessHandle] =
          java.lang.ProcessHandle.of(hub.pid).nn

        if found.isPresent then
          val gone: java.util.concurrent.CompletableFuture[java.lang.ProcessHandle] =
            found.get.nn.onExit.nn

          try gone.get(Editorway.leaving, java.util.concurrent.TimeUnit.MILLISECONDS)
          catch case _: Exception => ()

        true
      else
        registry.rouse()
        false

    while going && tries < attempts do
      going = record.lay(false): hub =>
        Succession.standing(version, hub) match
          case Succession.Standing.Current   => false
          case Succession.Standing.Frontless => true
          case Succession.Standing.Fronted   => retired(hub)

      if going then
        tries += 1
        going = restart(tool, swarm.version)
        replaced = replaced || going
        linked()

    replaced

  // The classpath this JVM loaded Pyrocosm from, for the hub to be loaded from too: every jar
  // and directory of the loader of this class and its parents, where they are URL class loaders
  // — a launcher such as Burdock's loads a tool's libraries through one, from a cache, and
  // leaves only itself on `java.class.path` — then `java.class.path`, which is everything for a
  // JVM started on an assembly. A location is listed once.
  def classpath(loader: Optional[ClassLoader] = Optional(classOf[Hub].getClassLoader)): List[Text] =
    Runtimes.classpath(loader.or(Thread.currentThread.nn.getContextClassLoader.nn))

  // A JVM of its own, from the classpath this JVM loaded Pyrocosm from, with the daemon's
  // environment, its output to the log file; nothing is read from it, and it is not waited for.
  private def spawn(tool: Text, version: Text)(using environment: Environment): Unit =
    val executable: Text = t"${java.lang.System.getProperty("java.home").nn}/bin/java"
    val classpath: Text = pyrocosm.classpath().join(java.io.File.pathSeparator.nn.tt)
    val command: List[Text] =
      List(executable, t"-cp", classpath, t"pyrocosm.pyrocosm", tool, version)

    def pair(name: Text): List[(Text, Text)] =
      environment.variable(name).lay(Nil): value => List((name, value))

    val variables: List[(Text, Text)] = inherited.bind(pair(_))

    Processes.detach(command, variables, logFile.let(_.toString.tt), inherit = false)

  // The hub process. Its arguments are the tool which started it and that tool's version, which
  // it records; the version it advertises is Pyrocosm's own (`version`).
  def main(arguments: scala.Array[String]): Unit =
    val words: scala.collection.immutable.ArraySeq[String] =
      scala.collection.immutable.ArraySeq.unsafeWrapArray(arguments)

    def argument(index: Int): Text = words.lift(index).map(_.tt).getOrElse(t"unknown")
    val tool: Text = argument(0)
    val version: Text = argument(1)

    supervise:
      Swarm.hub(pyrocosm.version, starter = t"$tool $version") match
        case hub: Hub =>
          async(transcribe())

          java.lang.System.err.nn.println
            ( s"pyrocosm: hub started by ${tool.s} ${version.s}, pid ${hub.node.pid}" )

          // The web origin: on its port, or on one of its own while that is taken. Whichever
          // portal serves is the one stopped at the end: a listener left open is never done
          // accepting, and the hub, which waits for it, would never end.
          // The passages: the tools' daemons link here, so that the origin answers for them.
          val passages: Passageway = Passageway(hub)
          passages.serve()

          // The language server (doc/lsp.md §3): the tools which contribute link to one port,
          // and each editor's bytes come to another, by the daemon of the tool it launched.
          val names: Names = Names.machine
          val front: Front = Front(() => names.issue(Wire.tool), names.release(_))
          val counsels: Counselway = Counselway(hub, front.hearing)
          front.attach(counsels)
          counsels.serve()
          val editors: Editorway = Editorway(hub, front)
          editors.serve()

          val preferred: Portal = Portal(hub, port, passages = passages)

          val proxy: Portal = if preferred.serve().present then preferred else
            java.lang.System.err.nn.println(s"pyrocosm: port $port is taken")
            val fallback: Portal = Portal(hub, Port[Tcp]().number, passages = passages)
            fallback.serve()
            fallback

          proxy.serving.let: port =>
            hub.web = port
            java.lang.System.err.nn.println(s"pyrocosm: serving http://localhost:$port/")

          linger(hub, () => editors.attended > 0, () => editors.retired)
          editors.stop()
          counsels.stop()
          proxy.stop()
          passages.stop()
          hub.stop()
          java.lang.System.err.nn.println("pyrocosm: hub stopped")

        case _ =>
          java.lang.System.err.nn.println("pyrocosm: another process is the hub")

    java.lang.System.exit(0)

  // Waits while any leaf is linked or an editor is served, and for `grace` after the last
  // has gone; and no longer once the hub has said that it retires, which it looks at each
  // tenth of a second.
  private def linger(hub: Hub, busy: () => Boolean, retired: () => Boolean)(using Monitor)
  :   Unit =

    var quiet: Instant over Unix = now()
    var lingering: Boolean = true
    var looks: Int = 0

    while lingering && !retired() do
      snooze(0.1*Second)
      looks += 1

      if looks%10 == 0 then
        val moment: Instant over Unix = now()

        if !hub.leaves.nil || busy() then quiet = moment
        else if moment - quiet > grace then lingering = false

    if retired() then java.lang.System.err.nn.println("pyrocosm: the hub retires for a newer")

  // Copies the journal to standard output, which is the log file, as it grows; the fine
  // detail — a beat each second each way — is left out, as `log` leaves it out.
  private def transcribe()(using Monitor): Unit =
    var mark: Long = 0L

    while true do
      Journal.daemon.since(mark, Log.Level.Info).each: entry =>
        mark = entry.sequence
        java.lang.System.out.nn.println(Journal.render(entry).s)

      snooze(1.0*Second)
