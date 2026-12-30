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

import soundness.*

import systems.javaBaseSystem

// The names of the things the tools' daemons keep: a session of Flame, a run of fume or Flare,
// a build of Fury. Each is called an animal, and no two on one machine are called the same,
// whichever tools they belong to, because every daemon asks here for a name and none makes up
// its own.
//
// What is held is written in one small file, `names`, beside the hub's record under
// `$XDG_RUNTIME_DIR/pyrocosm/swarm/`, which each daemon reads and writes under a lock,
// `names.lock`, taken for the moment that takes: no process need be running for a name to be
// issued, so a daemon is given one whether or not the machine has a hub. A name is its
// holder's — the process which asked — until that process gives it back or ends; the name of a
// process which has gone is anybody's.
//
// A name is not issued twice while another has never been: one which has never been issued is
// chosen, at random, before one which has been given back, and of those given back the one
// issued longest ago. So what a name meant a moment ago is the last thing it will mean again.
// Should every animal be held at once, an animal with a number after it is issued.
object Names:
  // One name, as the file records it: who holds it or last held it — the tool, and its
  // daemon's process and when that began (`Registry.alive`) — when it was issued, and whether
  // it is held still.
  case class Entry(name: Text, tool: Text, pid: Long, started: Long, issued: Long, held: Boolean):
    def alive: Boolean = _root_.pyrocosm.Registry.alive(pid, started)

  // The few animals there are should the lexicon not be readable.
  private val few: List[Text] =
    List
      ( t"aardvark", t"badger", t"cheetah", t"dolphin", t"eagle", t"ferret", t"gazelle",
        t"heron", t"ibis", t"jaguar", t"koala", t"lemur", t"marmot", t"newt", t"otter",
        t"penguin", t"quokka", t"raccoon", t"salmon", t"tapir", t"urchin", t"vulture",
        t"walrus", t"yak", t"zebra" )

  private def nonempty(line: Text): Boolean = line != t""

  // The animals: those of Nomenclature's lexicon, which has them as a resource.
  lazy val animals: List[Text] =
    val read: List[Text] =
      try
        val stream: java.io.InputStream | Null =
          classOf[Entry].getClassLoader.nn.getResourceAsStream("nomenclature/animals.txt")

        if stream == null then Nil else
          try
            String(stream.readAllBytes(), "UTF-8").tt.cut(t"\n").map(_.trim).filter(nonempty(_))
          finally stream.close()
      catch case _: Exception => Nil

    if read.nil then few else read

  // The machine's names, for the process this is.
  def machine(using Environment): Names = Names(_root_.pyrocosm.Registry.directory)

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var established: Optional[Names] = Unset

  // The machine's names, as the daemon this process is found them when it started
  // (`establish`, which `Tool` calls); for a process which is no tool's daemon, names of its
  // own, which no other process knows of.
  def shared: Names = established.or:
    synchronized:
      established.or:
        val names: Names = Names(Unset)
        established = names
        names

  // Once for a process: a daemon is asked at every invocation, and is one holder throughout.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var found: Boolean = false

  def establish()(using Environment): Unit = synchronized:
    if !found then
      found = true
      established = machine

  private def render(entry: Entry): Text =
    val state: Text = if entry.held then t"held" else t"free"
    val pid: Text = entry.pid.toString.tt
    val started: Text = entry.started.toString.tt
    val issued: Text = entry.issued.toString.tt
    t"${entry.name} ${entry.tool} $pid $started $issued $state"

  private def parse(line: Text): Optional[Entry] =
    line.cut(t" ") match
      case name :: tool :: pid :: started :: issued :: state :: Nil =>
        safely:
          Entry(name, tool, pid.as[Long], started.as[Long], issued.as[Long], state == t"held")

      case _ =>
        Unset

  // What one process holds in memory, where there is no directory to keep the file in.
  private val local: java.util.concurrent.ConcurrentHashMap[String, Entry] =
    java.util.concurrent.ConcurrentHashMap()

// The names kept under `directory`, for the process `pid`, which began at `started`; those two
// are this process's own but in a test, which stands for a process which has gone. `words` are
// what the names are drawn from.
class Names
  ( directory: Optional[Path on Linux],
    words:     List[Text] = Names.animals,
    pid:       Long       = java.lang.ProcessHandle.current.nn.pid,
    started:   Long       = java.lang.System.currentTimeMillis ):

  import Names.Entry

  private type Table = java.util.LinkedHashMap[String, Entry]

  private def file: Optional[Path on Linux] = directory.let: directory => safely(directory / "names")

  // The file's entries, in the order they were written; one whose holder has gone is free.
  private def read(): Table =
    val table: Table = java.util.LinkedHashMap()

    def keep(entry: Entry): Unit =
      val current: Entry = if entry.held && !entry.alive then entry.copy(held = false) else entry
      table.put(current.name.s, current)

    file.lay(Names.local.values.nn.forEach { entry => keep(entry.nn) }): path =>
      Filing.text(path).let: text =>
        text.cut(t"\n").each: line => Names.parse(line).let(keep(_))

    table

  // Writes the entries back: every one which is held, and of those which are not, the words,
  // whose turn to be issued again depends on when they last were.
  private def write(table: Table): Unit =
    val lines: java.util.ArrayList[String] = java.util.ArrayList()
    val known: java.util.HashSet[String] = java.util.HashSet()
    words.each: word => known.add(word.s)

    file.lay(Names.local.clear()): path => ()

    table.values.nn.forEach: entry0 =>
      val entry: Entry = entry0.nn
      if entry.held || known.contains(entry.name.s) then
        if file.absent then Names.local.put(entry.name.s, entry)
        else lines.add(Names.render(entry).s)

    file.let: path => Filing.replace(path, (String.join("\n", lines).nn + "\n").tt)

  // Runs `action` on the entries with nothing else reading or writing them, in this process or
  // another, and writes them back.
  private def within[result](action: Table => result): result = Names.synchronized:
    def run(): result =
      val table: Table = read()
      val result: result = action(table)
      write(table)
      result

    directory.lay(run()): directory =>
      try
        val root: jnf.Path = jnf.Path.of(directory.encode.s).nn
        jnf.Files.createDirectories(root)

        val channel: java.nio.channels.FileChannel =
          java.nio.channels.FileChannel
          . open
              ( root.resolve("names.lock").nn,
                jnf.StandardOpenOption.CREATE,
                jnf.StandardOpenOption.WRITE )
          . nn

        try
          val lock: java.nio.channels.FileLock = channel.lock().nn
          try run() finally lock.release()
        finally channel.close()
      catch case _: java.io.IOException => run()

  private def held(table: Table, name: String): Boolean =
    val entry: Entry | Null = table.get(name)
    entry != null && entry.held

  private def chosen(names: java.util.ArrayList[String]): String =
    names.get(java.util.concurrent.ThreadLocalRandom.current.nn.nextInt(names.size)).nn

  // A name nothing on this machine holds, which is this process's until it gives it back or
  // ends: for a thing of `tool`'s.
  def issue(tool: Text): Text = within: table =>
    val unused: java.util.ArrayList[String] = java.util.ArrayList()
    words.each: word => if !table.containsKey(word.s) then unused.add(word.s)

    val known: java.util.HashSet[String] = java.util.HashSet()
    words.each: word => known.add(word.s)

    // The word given back longest ago.
    def oldest(): Optional[String] =
      var found: Optional[Entry] = Unset

      table.values.nn.forEach: entry0 =>
        val entry: Entry = entry0.nn
        if !entry.held && known.contains(entry.name.s)
            && found.lay(true)(entry.issued < _.issued)
        then found = entry

      found.let(_.name.s)

    // Every word is held: one of them, with the least number after it which makes it free.
    def numbered(): String =
      val all: java.util.ArrayList[String] = java.util.ArrayList()
      words.each: word => all.add(word.s)
      val base: String = if all.isEmpty then "name" else chosen(all)
      var number: Int = 2
      while held(table, base+number) do number += 1
      base+number

    val name: String = if !unused.isEmpty then chosen(unused) else oldest().or(numbered())
    val moment: Long = java.lang.System.currentTimeMillis
    table.remove(name)
    table.put(name, Entry(name.tt, tool, pid, started, moment, true))
    name.tt

  // Takes `name`, which somebody chose, for a thing of `tool`'s, so that it is issued to
  // nothing else: whether it could be, which it can unless another process holds it.
  def claim(name: Text, tool: Text): Boolean = within: table =>
    val entry: Entry | Null = table.get(name.s)
    val others: Boolean = entry != null && entry.held && entry.pid != pid

    if !others && name.s.indexOf(' ') < 0 && name != t"" then
      val moment: Long = java.lang.System.currentTimeMillis
      table.remove(name.s)
      table.put(name.s, Entry(name, tool, pid, started, moment, true))

    !others

  // Gives back `name`, if this process holds it.
  def release(name: Text): Unit = within: table =>
    val entry: Entry | Null = table.get(name.s)
    if entry != null && entry.held && entry.pid == pid then table.put(name.s, entry.copy(held = false))

  // Every name which is held now, by any tool's daemon on this machine, in the order issued.
  def held: List[Entry] = within: table =>
    List.build[Entry]: entries =>
      table.values.nn.forEach: entry0 =>
        val entry: Entry = entry0.nn
        if entry.held then entries.add(entry)
