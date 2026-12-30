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
// a build of Fury. Each is called an adjective and an animal, as `brave-otter`, and no two on
// one machine are called the same, whichever tools they belong to, because every daemon asks
// here for a name and none makes up its own.
//
// What is held is written in one small file, `names`, beside the hub's record under
// `$XDG_RUNTIME_DIR/pyrocosm/swarm/`, which each daemon reads and writes under a lock,
// `names.lock`, taken for the moment that takes: no process need be running for a name to be
// issued, so a daemon is given one whether or not the machine has a hub. A name is its
// holder's — the process which asked — until that process gives it back or ends; the name of a
// process which has gone is anybody's.
//
// The two words are chosen apart, so that names differ in both: each is, of the words which the
// fewest names now held have, one which has never been issued, or else the one issued longest
// ago, at random where several are alike. So no animal is had by two names while another has
// none, and no adjective either; and what a name meant a moment ago is not soon meant again.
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

  // And the few adjectives.
  private val plain: List[Text] =
    List
      ( t"amber", t"brave", t"calm", t"daring", t"eager", t"fancy", t"gentle", t"happy",
        t"icy", t"jolly", t"kind", t"lively", t"merry", t"noble", t"orange", t"proud",
        t"quiet", t"rapid", t"silver", t"tidy", t"urban", t"vivid", t"witty", t"young",
        t"zesty" )

  private def nonempty(line: Text): Boolean = line != t""

  // The animals: those of Nomenclature's lexicon, which has them as a resource.
  lazy val animals: List[Text] =
    val read: List[Text] = lexicon("animals.txt")
    if read.nil then few else read

  // The adjectives, from the same lexicon.
  lazy val adjectives: List[Text] =
    val read: List[Text] = lexicon("adjectives.txt")
    if read.nil then plain else read

  // The words of one of the lexicon's files.
  private def lexicon(file: String): List[Text] =
    try
      val stream: java.io.InputStream | Null =
        classOf[Entry].getClassLoader.nn.getResourceAsStream(s"nomenclature/$file")

      if stream == null then Nil else
        try
          String(stream.readAllBytes(), "UTF-8").tt.cut(t"\n").map(_.trim).filter(nonempty(_))
        finally stream.close()
    catch case _: Exception => Nil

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
// the animals the names are drawn from, and `adjectives` what goes before each; with none, a name
// is an animal alone.
class Names
  ( directory:  Optional[Path on Linux],
    words:      List[Text] = Names.animals,
    pid:        Long       = java.lang.ProcessHandle.current.nn.pid,
    started:    Long       = java.lang.System.currentTimeMillis,
    adjectives: List[Text] = Names.adjectives ):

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

  // How many names which are held no longer are remembered: enough for every word to have been
  // issued among them, so that which was issued longest ago is known of each.
  private lazy val remembered: Int =
    words.count { _ => true }.max(adjectives.count { _ => true })

  // Writes the entries back: every one which is held, and the latest of those which are not.
  private def write(table: Table): Unit =
    val lines: java.util.ArrayList[String] = java.util.ArrayList()
    val free: java.util.ArrayList[Entry] = java.util.ArrayList()

    table.values.nn.forEach: entry0 =>
      val entry: Entry = entry0.nn
      if !entry.held then free.add(entry)

    free.sort { (left, right) => java.lang.Long.compare(right.nn.issued, left.nn.issued) }
    val forgotten: java.util.HashSet[String] = java.util.HashSet()

    var index: Int = remembered

    while index < free.size do
      forgotten.add(free.get(index).nn.name.s)
      index += 1

    file.lay(Names.local.clear()): path => ()

    table.values.nn.forEach: entry0 =>
      val entry: Entry = entry0.nn
      if !forgotten.contains(entry.name.s) then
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

  // The words of `candidates` in the order they are to be chosen in: those the fewest held names
  // have, first; of those, the ones never issued, then those issued longest ago; and those alike
  // in both in no order. `part` is which word of a name is meant.
  private def ranked(candidates: List[Text], table: Table)(part: String => String)
  :   java.util.ArrayList[String] =

    val holding: java.util.HashMap[String, Int] = java.util.HashMap()
    val latest: java.util.HashMap[String, Long] = java.util.HashMap()

    table.values.nn.forEach: entry0 =>
      val entry: Entry = entry0.nn
      val word: String = part(entry.name.s)
      if entry.held then holding.put(word, holding.getOrDefault(word, 0).nn + 1)
      latest.put(word, latest.getOrDefault(word, 0L).nn.max(entry.issued))

    val order: java.util.ArrayList[String] = java.util.ArrayList()
    candidates.each: word => order.add(word.s)
    java.util.Collections.shuffle(order)

    order.sort: (left, right) =>
      val held: Int =
        java.lang.Integer.compare
          ( holding.getOrDefault(left.nn, 0).nn, holding.getOrDefault(right.nn, 0).nn )

      if held != 0 then held else
        java.lang.Long.compare
          ( latest.getOrDefault(left.nn, 0L).nn, latest.getOrDefault(right.nn, 0L).nn )

    order

  // A name nothing on this machine holds, which is this process's until it gives it back or
  // ends: for a thing of `tool`'s.
  def issue(tool: Text): Text = within: table =>
    // The words of a name are Nomenclature's, joined as its own names are, and have no hyphen.
    val animals: java.util.ArrayList[String] = ranked(words, table): name =>
      name.substring(name.lastIndexOf('-') + 1).nn

    val describing: java.util.ArrayList[String] = ranked(adjectives, table): name =>
      name.substring(0, name.lastIndexOf('-').max(0)).nn

    // The first name which is free, of the first animal there is one for.
    def first(): Optional[String] =
      var found: Optional[String] = Unset
      var animal: Int = 0

      while found.absent && animal < animals.size do
        val word: String = animals.get(animal).nn
        if describing.isEmpty && !held(table, word) then found = word
        var adjective: Int = 0

        while found.absent && adjective < describing.size do
          val name: String = describing.get(adjective).nn+"-"+word
          if !held(table, name) then found = name
          adjective += 1

        animal += 1

      found

    // Every name is held: an animal with the least number after it which makes it free.
    def numbered(): String =
      val base: String = if animals.isEmpty then "name" else animals.get(0).nn
      var number: Int = 2
      while held(table, base+number) do number += 1
      base+number

    val name: String = first().or(numbered())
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
