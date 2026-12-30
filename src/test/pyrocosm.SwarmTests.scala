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

import java.util.concurrent as juc

import soundness.{Channel as _, Registry as _, Service as _, Status as _, *}

import Journal.{Event, Party}
import codepages.utf8Codepage
import dysasymptotics.linearSize
import httpBackends.javaNetHttp
import internetAccess.online
import logging.silentLogging
import perihelion.{wsClient, wsSessional}
import perihelion.Websocket.Message
import probates.cancelProbate
import proscenium.List
import strategies.throwUnsafely
import threads.platformThreads
import webserverErrorPages.minimalErrorPage

import Fixtures.subdirectory

// A later build's wire, for the acceptance tests: the same messages and one more, and an advert
// with one more, optional, field. Derived here, in the unchecked test module, as `Wire` is in
// `bus`; each derivation in an object of its own, as together they exceed what one class may
// hold.
object Later:
  import Scalars.given

  enum Wire:
    case Beat(sent: Instant over Unix, load: Optional[Double])
    case Ping(id: Uuid, sent: Instant over Unix, note: Text)
    case Pong(id: Uuid, received: Instant over Unix, from: Text)
    case Request(id: Uuid, command: Text, argument: Text)
    case Reply(id: Uuid, ok: Boolean, text: Text)
    case Snapshot(self: _root_.pyrocosm.Advert, known: List[_root_.pyrocosm.Advert])

    case Advertised
      ( origin: Text,
        sequence: Long,
        sent:     Instant over Unix,
        hops:     Int,
        advert:   _root_.pyrocosm.Advert )

    case Left(origin: Text, sequence: Long, sent: Instant over Unix, hops: Int, node: Node)

    case Updated
      ( origin:   Text,
        sequence: Long,
        sent:     Instant over Unix,
        hops:     Int,
        node:     Node,
        activity: Text )

    case Ended
      ( origin:   Text,
        sequence: Long,
        sent:     Instant over Unix,
        hops:     Int,
        node:     Node,
        activity: Text )

    case Tool
      ( origin:   Text,
        sequence: Long,
        sent:     Instant over Unix,
        hops:     Int,
        tool:     Text,
        kind:     Text,
        payload:  Data )

    case Extra(note: Text)

  import Channel.derivation.throwing

  // What a v2 build reads: its own form first, then this build's.
  lazy val accepting: Tel.Acceptance.Typed[(Wire, _root_.pyrocosm.Wire)] =
    Tel.Acceptance[(Wire, _root_.pyrocosm.Wire)]()

  lazy val acceptance: Tel.Acceptance = accepting.acceptance

  def write(message: Wire, theirs: Tel.Acceptance): Optional[Data] =
    try message.fulfil(theirs).let(_.document) catch case _: Exception => Unset

  def read(data: Data): Optional[Wire | _root_.pyrocosm.Wire] =
    try accepting.read(data) catch case _: Exception => Unset

object Adverts:
  import Scalars.given

  case class Advert
    ( node:         Node,
      services:     List[Service],
      capabilities: List[Text],
      os:           Text,
      arch:         Text,
      cores:        Int,
      load:         Optional[Double],
      gateway:      Boolean,
      region:       Optional[Text] )

  import Channel.derivation.throwing

  lazy val later: Tel.Acceptance.Typed[Tuple1[Advert]] = Tel.Acceptance[Tuple1[Advert]]()

  lazy val current: Tel.Acceptance.Typed[Tuple1[_root_.pyrocosm.Advert]] =
    Tel.Acceptance[Tuple1[_root_.pyrocosm.Advert]]()

  def writeAdvert(advert: _root_.pyrocosm.Advert, theirs: Tel.Acceptance): Optional[Data] =
    try advert.fulfil(theirs).let(_.document) catch case _: Exception => Unset

  def writeAdvertV2(advert: Advert, theirs: Tel.Acceptance): Optional[Data] =
    try advert.fulfil(theirs).let(_.document) catch case _: Exception => Unset

  def readAdvert(data: Data): Optional[_root_.pyrocosm.Advert] =
    try current.read(data) catch case _: Exception => Unset

  def readAdvertV2(data: Data): Optional[Advert] =
    try later.read(data) catch case _: Exception => Unset

// A tool's own events, for the payload tests.
case class Greeting(from: Text, count: Int)
case class Farewell(reason: Text, count: Int, extra: Text)

object SwarmTests extends Suite(m"Pyrocosm swarm tests"):
  private val moment: Instant over Unix = Instant.of[Unix](1791108000000L)
  private val id: Uuid = Uuid(0x3f2a91c000000000L, 0L)

  private val node: Node =
    Node
      ( t"linux-box", t"ab"*32, t"fume", t"0.8.0", 4242L, moment,
        List(t"192.168.1.20", t"linux-box") )

  private val advert: Advert =
    Advert
      ( node, List(Service(t"serve", 8090, t"http://192.168.1.20:8090/")), List(t"linux"),
        t"Linux", t"amd64", 16, 0.5, true )

  private val activity: Activity =
    Activity
      ( t"run-1", Inline.text(t"alpha tests"), Status.Fraction(0.25),
        Inline.Destination.External(t"http://192.168.1.20:8090/open?activity=run-1"),
        List(Inline.Toned(Tone.Success, Inline.text(t"green so far"))) )

  private def envelope(event: Bus.Event): Envelope = Envelope(node.key, 7L, moment, 0, event)

  // Waits, for a few seconds at most, for `condition` to hold.
  private def await(attempts: Int)(condition: => Boolean)(using Monitor): Unit =
    if attempts > 0 && !condition then
      snooze(0.2*Second)
      await(attempts - 1)(condition)

  // What kind of event each entry's message tells of.
  private def kinds(entries: List[Journal.Entry]): scala.List[Text] =
    entries.stdlib.map(_.message.text).map: text =>
      if text.starts(t"→ carry updated") then t"sent-updated"
      else if text.starts(t"← carry updated") then t"received-updated"
      else if text.starts(t"→ carry ended") then t"sent-ended"
      else if text.starts(t"→ beat") then t"sent-beat"
      else if text.starts(t"← beat") then t"received-beat"
      else if text.starts(t"keeping the link") then t"linked"
      else if text.starts(t"lost the link") then t"lost"
      else if text.starts(t"registered") then t"registered"
      else if text.starts(t"this node is the machine's gateway") then t"gateway"
      else if text.starts(t"advertising this machine") then t"advertised"
      else if text.starts(t"no longer advertising") then t"withdrawn"
      else if text.contains(t"is on the swarm") then t"appeared"
      else if text.contains(t"has left the swarm") then t"vanished"
      else t"other"

  // What the two nodes of one machine showed.
  private case class Hubbed
    ( seen:      (Int, Int, Int),
      leaves:    Int,
      linked:    (Boolean, Boolean),
      arrived:   Optional[Activity],
      coalesced: Int,
      ended:     Boolean,
      greeted:   Optional[Greeting],
      oversized: Boolean,
      gateway:   (Boolean, Boolean, Boolean),
      survived:  Boolean,
      orphaned:  Int,
      relinked:  Boolean )

  private case class Served
    ( prefixed: Boolean,
      content:  Boolean,
      listed:   Boolean,
      direct:   Boolean,
      missing:  Int,
      pong:     Optional[Text],
      session:  Boolean,
      tools:    Optional[Text],
      called:   Optional[Text],
      deleted:  Int,
      patched:  Optional[Int],
      beta:     Optional[Text],
      read:     Optional[Text],
      misread:  Int,
      found:    Optional[Text],
      refused:  (Int, Int, Int) )

  // What a tool with no server of its own was seen to do at the hub's origin.
  private case class Passed
    ( mounted: Boolean,
      unbound: Boolean,
      page:    Boolean,
      script:  Int,
      absent:  Int,
      pong:    Optional[Text],
      patched: Optional[Int],
      called:  Optional[Text],
      gone:    Int,
      arrived: (Boolean, Boolean, Boolean) )

  // A tool's own MCP server, as it answers `/mcp` on its front-end or on a port of its own: one
  // tool, `hello`, which says who called it; a resource for any URI which has the tool's name
  // in it, each asking for one counted in `reads`; a session named by the header the protocol
  // uses.
  private def mcpFake(name: Text, reads: juc.atomic.AtomicInteger)(request: Http.Request)
  :   Optional[Http.Response] =

    import codepages.utf8Codepage

    if request.target != t"/mcp" || request.method != Http.Post then Unset else
      val body: Text = request.body().memoize.utf8
      val rpc: Optional[Aggregator.Rpc] = safely(body.read[Json].as[Aggregator.Rpc])

      val json = rpc.let(_.id).or(Unset)
      val id: Text = json.let { value => safely(value.as[Int]).let(_.show) }.or(Unset).or(t"null")

      def answer(result: Text): Http.Response =
        Http.Ok
          ( List
              ( Http.Header(t"content-type", t"application/json"),
                Http.Header(t"mcp-session-id", t"$name-session") ),
            Http.Body.Fixed(t"""{"jsonrpc":"2.0","id":$id,"result":$result}""".in[Data]) )

      def refuse(message: Text): Http.Response =
        val error: Text = t"""{"code":-32602,"message":"$message"}"""

        Http.Ok
          ( List(Http.Header(t"content-type", t"application/json")),
            Http.Body.Fixed(t"""{"jsonrpc":"2.0","id":$id,"error":$error}""".in[Data]) )

      val server: Text = t"""{"name":"$name","version":"0"}"""

      val initialized: Text =
        t"""{"protocolVersion":"2025-06-18","capabilities":{},"serverInfo":$server}"""

      val tools: Text = t"""{"tools":[{"name":"hello","inputSchema":{"type":"object"}}]}"""

      rpc.let(_.method).or(t"") match
        case t"initialize" => answer(initialized)
        case t"tools/list" => answer(tools)

        case t"tools/call" =>
          val params = rpc.let(_.params).or(Unset)

          val named = params.let: value => safely(value.as[Aggregator.Named]).let(_.name)
          val called: Text = named.or(Unset).or(t"?")

          answer(t"""{"content":[{"type":"text","text":"hello from $name: $called"}]}""")

        case t"resources/read" =>
          reads.incrementAndGet()
          val params = rpc.let(_.params).or(Unset)
          val addressed = params.let: value => safely(value.as[Aggregator.Addressed]).let(_.uri)
          val uri: Text = addressed.or(Unset).or(t"")

          if !uri.contains(name) then refuse(t"no such resource") else
            answer(t"""{"contents":[{"uri":"$uri","text":"the notes of $name"}]}""")

        case method if method.starts(t"notifications/") => Http.Response(Http.Accepted)()
        case _                                          => answer(t"{}")

  private case class Relayed
    ( seen:      (Int, Int, Int, Int),
      distinct:  Boolean,
      hops:      (List[Int], List[Int], List[Int]),
      forgotten: (Int, Int) )

  // What the invitation showed.
  private case class Invited
    ( words:      Int,
    read:         Boolean,
    advertised:   Boolean,
    nearby:       List[Text],
    stranger:     List[Text],
    joined:       Boolean,
    again:        Boolean,
    declared:     Boolean,
    admitted:     Boolean,
    fumeAdmits:   Boolean,
    withdrawn:    Boolean,
    revoked:      Int )

  def run(): Unit =
    suite(m"The wire"):
      test(m"a beat survives being written and read"):
        Wire.write(Wire.Beat(moment, 1.25), Wire.acceptance).let(Wire.read(_))

      . assert(_ == Wire.Beat(moment, 1.25))

      test(m"a ping and a pong survive being written and read"):
        val ping: Wire = Wire.Ping(id, moment, t"hello there")
        val pong: Wire = Wire.Pong(id, moment, node.key)

        ( Wire.write(ping, Wire.acceptance).let(Wire.read(_)),
          Wire.write(pong, Wire.acceptance).let(Wire.read(_)) )

      . assert(_ == (Wire.Ping(id, moment, t"hello there"), Wire.Pong(id, moment, node.key)))

      test(m"a snapshot carries an advert whole"):
        Wire.write(Wire.Snapshot(advert, List(advert)), Wire.acceptance).let(Wire.read(_))

      . assert(_ == Wire.Snapshot(advert, List(advert)))

      test(m"an updated activity, with its inlines, status and destination, survives"):
        val carry: Wire = Wire.carry(envelope(Bus.Event.Updated(node, Bus.encode(activity))))

        val event =
          Wire.write(carry, Wire.acceptance).let(Wire.read(_)).let(Wire.envelope(_)).let(_.event)

        event match
          case Bus.Event.Updated(_, text) => Bus.decode(text)
          case _                          => Unset

      . assert(_ == activity)

      test(m"an activity's internal destination is dropped before it travels"):
        val internal: Activity =
          activity.copy(destination = Inline.Destination.Internal(Action(t"open")))

        Bus.decode(Bus.encode(internal)).let(_.destination)

      . assert(_ == Unset)

      test(m"every other kind of event survives"):
        val events: List[Bus.Event] =
          List
            ( Bus.Event.Advertised(advert), Bus.Event.Left(node), Bus.Event.Ended(node, t"run-1"),
              Bus.Event.Tool(t"fume", t"greeting", Bus.payload(Greeting(t"fume", 3))) )

        events.map: event =>
          Wire.write(Wire.carry(envelope(event)), Wire.acceptance).let(Wire.read(_))

      . assert: read =>
          val expected: List[Bus.Event] =
            List
              ( Bus.Event.Advertised(advert),
                Bus.Event.Left(node),
                Bus.Event.Ended(node, t"run-1") )

          val pairs = read.stdlib.zip(expected.stdlib)

          pairs.forall { (read, event) => read == Wire.carry(envelope(event)) } &&
            read.stdlib.last.present

      test(m"an acceptance names the protocol's one form, and survives being sent"):
        ( Wire.acceptance.alternatives.stdlib.length,
          Wire.offered(Wire.offer).let: (offered: Tel.Acceptance) =>
            summon[Tel.Acceptance is Discernible].equal(offered, Wire.acceptance) )

      . assert(_ == (1, true))

      test(m"a message is not an acceptance, and is not taken for one"):
        Wire.write(Wire.Beat(moment, Unset), Wire.acceptance).let(Wire.offered(_)).absent

      . assert(_ == true)

      test(m"the schema has a stable signature"):
        Wire.signature.length

      . assert(_ == 32)

    suite(m"Evolution"):
      test(m"a later build reads what this one writes"):
        Wire.write(Wire.Beat(moment, 0.5), Later.acceptance).let(Later.read(_)).present

      . assert(_ == true)

      // A message more is a base of its own: the later build must downgrade to this one's
      // form to be read here, as `pyrocosm.Wire.write` of the message it has in common does.
      test(m"a later build with a message more cannot write to this one without downgrading"):
        Later.write(Later.Wire.Beat(moment, 0.5), Wire.acceptance).absent

      . assert(_ == true)

      test(m"a message this build does not know is not written to it"):
        Later.write(Later.Wire.Extra(t"new"), Wire.acceptance).absent

      . assert(_ == true)

      test(m"a later build with an optional field more reads this build's advert, field unset"):
        Adverts.writeAdvert(advert, Adverts.later.acceptance)
        . let(Adverts.readAdvertV2(_))
        . let(_.region)

      . assert(_ == Unset)

      test(m"this build reads a later advert, dropping the field it does not know"):
        val later =
          Adverts.Advert
            ( node, advert.services, advert.capabilities, t"Linux", t"amd64", 16, 0.5, true,
              t"eu-west" )

        Adverts.writeAdvertV2(later, Adverts.current.acceptance).let(Adverts.readAdvert(_))

      . assert(_ == advert)

    suite(m"Activities on the bus"):
      val step: Step = Step(Inline.text(t"compile"), Standing.Succeeded, Inline.text(t"done"))

      val statuses: List[Status] =
        List
          ( Status.Fraction(0.5), Status.Indeterminate(), Status.Reckoning(3, 10),
            Status.Reckoning(3, Unset), Status.Standing(Standing.Running), Status.Elapsed(1.5),
            Status.Remaining(2.5), Status.Steps(List(step)) )

      test(m"an activity of every status survives the bus"):
        statuses.map: status => Bus.decode(Bus.encode(activity.copy(status = status))).let(_.status)

      . assert(_ == statuses)

      test(m"an activity says when its job started and who asked for it, across the bus"):
        val job: Activity = activity.copy(started = moment, invoker = t"claude")
        Bus.decode(Bus.encode(job)).let { activity => (activity.started, activity.invoker) }

      . assert(_ == (moment, t"claude"))

      // What an earlier build writes has neither field, and what a later one writes may have
      // a field this build has never heard of: both are read.
      test(m"an activity of an earlier build's, with neither, is read with both unset"):
        val text: Text = Bus.encode(activity)

        ( text.cut(t"\n").exists { line => line.starts(t"started") || line.starts(t"invoker") },
          Bus.decode(text) )

      . assert(_ == (false, activity))

      test(m"an activity with a field this build does not know is read without it"):
        val text: Text = Bus.encode(activity.copy(started = moment, invoker = t"claude"))

        ( Bus.decode(t"$text\nregion eu-west\n"), Bus.decode(t"region eu-west\n$text") )

      . assert: read =>
          val expected: Activity = activity.copy(started = moment, invoker = t"claude")
          read == (expected, expected)

    suite(m"Payloads"):
      test(m"a tool's own event round-trips"):
        Bus.parse[Greeting](Bus.payload(Greeting(t"fume", 3)))

      . assert(_ == Greeting(t"fume", 3))

      test(m"a payload of another type is not read as this one"):
        Bus.parse[Greeting](Bus.payload(Farewell(t"bye", 1, t"more"))).absent

      . assert(_ == true)

    suite(m"Filters"):
      val remote: Node = node.copy(identity = t"cd"*32)
      val self: Node = node.copy(tool = t"fury")

      test(m"a filter admits by tool, kind and origin"):
        val greeting = envelope(Bus.Event.Tool(t"fume", t"greeting", Data()))

        ( Swarm.Filter(tools = Set[Text](t"fume")).admits(node, greeting, self),
          Swarm.Filter(tools = Set[Text](t"flame")).admits(node, greeting, self),
          Swarm.Filter(kinds = Set[Text](t"greeting")).admits(node, greeting, self),
          Swarm.Filter(kinds = Set[Text](t"updated")).admits(node, greeting, self),
          Swarm.Filter(origins = Set[Text](node.key)).admits(node, greeting, self) )

      . assert(_ == (true, false, true, false, true))

      test(m"a filter tells this machine's nodes from others'"):
        val updated = envelope(Bus.Event.Updated(node, Bus.encode(activity)))

        ( Swarm.Filter(remote = false).admits(node, updated, self),
          Swarm.Filter(local = false).admits(node, updated, self),
          Swarm.Filter(local = false).admits(remote, updated, self) )

      . assert(_ == (true, false, true))

    suite(m"The registry"):
      // The hub's record, in a registry of the test's own, so that the machine's is untouched.
      Filing.temporary: scratch =>
        // Each test here is a `check`, which runs inline, not an `assert`, which a runner with
        // workers may defer until after this loan has deleted its directory.
        val runtime: Text = subdirectory(scratch, t"registry")

        given Environment = name =>
          if name == t"XDG_RUNTIME_DIR" then runtime
          else Optional(java.lang.System.getenv(name.s)).let(_.tt)

        val registry: Registry = Registry(Registry.directory)
        val own: Long = java.lang.ProcessHandle.current.nn.pid
        val begun: Long = (now() - 1.0*Second).long

        test(m"a live hub's record is read back whole, gateway port included"):
          registry.registerHub
            ( Registry.Record(t"pyrocosm", t"0.2.0", own, begun, 40003, t"cd"*32, 8093) )

          registry.hub().let: record =>
            (record.tool, record.version, record.port, record.gateway, record.identity)

        . check(_ == (t"pyrocosm", t"0.2.0", 40003, 8093, t"cd"*32))

        // What started the hub is the record's alone: a node says only its own tool and version.
        test(m"a record names the tool which started the hub, and one of an older hub names none"):
          registry.registerHub
            ( Registry.Record
                ( t"pyrocosm", t"0.3.0", own, begun, 40003, t"cd"*32, Unset, t"fume 0.21.0" ) )

          val named: Optional[Text] = registry.hub().let(_.starter)

          registry.registerHub
            ( Registry.Record(t"pyrocosm", t"0.2.0", own, begun, 40003, t"cd"*32, 8093) )

          (named, registry.hub().let(_.starter), registry.hub().let(_.gateway))

        . check(_ == (t"fume 0.21.0", Unset, 8093))

        test(m"a record is replaced by the next, and removed"):
          registry.registerHub
            ( Registry.Record(t"pyrocosm", t"0.2.0", own, begun, 40004, t"cd"*32, Unset) )

          val replaced: Optional[(Int, Optional[Int])] =
            registry.hub().let: record => (record.port, record.gateway)

          registry.unregisterHub()
          (replaced, registry.hub().present)

        . check(_ == ((40004, Unset), false))

        test(m"a dead hub's record is dropped, and deleted"):
          registry.registerHub
            ( Registry.Record(t"pyrocosm", t"0.1.0", 2147483646L, begun, 40002, t"ab"*32, 8093) )

          val found: Boolean = registry.hub().present
          val hub = java.nio.file.Path.of(runtime.s, "pyrocosm", "swarm", "hub.tel")
          val remaining: Boolean = java.nio.file.Files.exists(hub)
          (found, remaining)

        . check(_ == (false, false))

        test(m"a hub which was stopped on purpose is marked so, until it is wanted again"):
          registry.rest()
          val rested: Boolean = registry.resting
          registry.rouse()
          (rested, registry.resting)

        . check(_ == (true, false))

        test(m"a daemon which finds a hub stopped on purpose starts none"):
          registry.rest()
          val found: Boolean = pyrocosm.ensure(t"demo", t"1.0.0")
          val still: Boolean = registry.resting
          registry.rouse()
          (found, still, registry.hub().present)

        . check(_ == (false, true, false))

        test(m"stopping a hub which is not running stops nothing, and marks nothing"):
          (pyrocosm.stop().present, registry.resting)

        . check(_ == (false, false))

        test(m"the hub's lock is held by one process at a time"):
          val first: Optional[java.nio.channels.FileLock] = registry.lockHub()
          val second: Optional[java.nio.channels.FileLock] = registry.lockHub()
          first.let(_.release())
          val third: Optional[java.nio.channels.FileLock] = registry.lockHub()
          third.let(_.release())
          (first.present, second.present, third.present)

        . check(_ == (true, false, true))

    suite(m"The machine's names"):
      // The names, in directories of the test's own, so that the machine's are untouched.
      Filing.temporary: scratch =>
        // Each test here is a `check`, which runs inline, as the registry's are.
        val words: List[Text] = List(t"otter", t"heron", t"lemur")
        val adjectives: List[Text] = List(t"brave", t"calm", t"eager", t"proud")

        val own: Long = java.lang.ProcessHandle.current.nn.pid
        val moment: Long = java.lang.System.currentTimeMillis

        // The names of `words` alone, with no adjectives, kept in the directory `name`.
        def bare(name: Text): Names =
          Names(safely(scratch / name), words, own, moment, Nil)

        def adjective(name: Text): Text = name.s.split("-").nn.head.nn.tt
        def animal(name: Text): Text = name.s.split("-").nn.last.nn.tt

        // Another process which is running, to stand for another tool's daemon: this one's
        // parent, or, should it have none, this one again.
        val other: Long =
          val parent = java.lang.ProcessHandle.current.nn.parent.nn
          if parent.isPresent then parent.get.nn.pid else own

        test(m"a name is an adjective and an animal, and no two have a word in common"):
          val names: Names = Names(safely(scratch / "first"), words, own, moment, adjectives)
          val beside: Names = Names(safely(scratch / "first"), words, other, moment, adjectives)

          val issued: List[Text] =
            List(names.issue(t"flame"), beside.issue(t"fume"), names.issue(t"fury"))

          ( words.all(issued.map(animal(_)).has(_)), issued.map(adjective(_)).to[Set].size,
            issued.all { name => adjectives.has(adjective(name)) } )

        . check(_ == (true, 3, true))

        test(m"with every animal held, each is had by a second name before any by a third"):
          val names: Names = Names(safely(scratch / "second"), words, own, moment, adjectives)
          val issued: List[Text] = List.range(0, 6).map { _ => names.issue(t"fume") }
          def twice(word: Text): Boolean = issued.map(animal(_)).count(_ == word) == 2
          def shared(word: Text): Int = issued.map(adjective(_)).count(_ == word)

          ( words.all(twice(_)), adjectives.all { word => shared(word) >= 1 && shared(word) <= 2 },
            issued.to[Set].size )

        . check(_ == (true, true, 6))

        test(m"every name there is can be held at once, and one more has a number after it"):
          val names: Names = Names(safely(scratch / "all"), words, own, moment, adjectives)
          val issued: List[Text] = List.range(0, 12).map { _ => names.issue(t"fume") }
          val extra: Text = names.issue(t"fume")
          (issued.to[Set].size, issued.has(extra), extra.ends(t"2"))

        . check(_ == (12, false, true))

        test(m"both words of the machine's names are varied, whether names are held or given back"):
          val names: Names = Names(safely(scratch / "varied"))

          def varied(issued: List[Text]): (Int, Int) =
            (issued.map(adjective(_)).to[Set].size, issued.map(animal(_)).to[Set].size)

          val kept: List[Text] = List.range(0, 100).map { _ => names.issue(t"fume") }

          val returned: List[Text] = List.range(0, 100).map: _ =>
            val name: Text = names.issue(t"flare")
            names.release(name)
            name

          varied(kept + returned)

        . check(_ == (200, 200))

        test(m"a name given back is not issued again while another has never been"):
          val names: Names = bare(t"third")
          val first: Text = names.issue(t"flare")
          names.release(first)
          val second: Text = names.issue(t"flare")
          val third: Text = names.issue(t"flare")
          (second != first, third != first, names.issue(t"flare") == first)

        . check(_ == (true, true, true))

        test(m"of the names given back, the one issued longest ago is issued next"):
          val names: Names = bare(t"fourth")
          val first: Text = names.issue(t"fury")
          Thread.sleep(5L)
          val second: Text = names.issue(t"fury")
          Thread.sleep(5L)
          names.issue(t"fury")
          names.release(second)
          names.release(first)
          (names.issue(t"fury") == first, names.issue(t"fury") == second)

        . check(_ == (true, true))

        test(m"the names of a process which has gone are anybody's"):
          val gone: Names = Names(safely(scratch / "fifth"), words, 2147483646L, moment, Nil)
          words.each: word => gone.issue(t"fume")
          val names: Names = bare(t"fifth")
          (names.held.nil, words.has(names.issue(t"flame")), names.held.map(_.tool))

        . check(_ == (true, true, List(t"flame")))

        test(m"a name somebody chose is taken once, and is issued to nothing else"):
          val names: Names = bare(t"sixth")
          val beside: Names = Names(safely(scratch / "sixth"), words, other, moment, Nil)
          val taken: Boolean = names.claim(t"otter", t"flame")
          val again: Boolean = names.claim(t"otter", t"flame")
          val refused: Boolean = other != own && beside.claim(t"otter", t"fury")
          val issued: List[Text] = List(beside.issue(t"fury"), beside.issue(t"fury"))
          (taken, again, refused, issued.has(t"otter"))

        . check(_ == (true, true, false, false))

        test(m"only the process which holds a name gives it back"):
          val names: Names = Names(safely(scratch / "seventh"), words)
          val beside: Names = Names(safely(scratch / "seventh"), words, other, moment)
          val name: Text = names.issue(t"flame")
          if other != own then beside.release(name)
          val kept: Boolean = names.held.map(_.name).has(name)
          names.release(name)
          (kept, names.held.nil)

        . check(_ == (true, true))

        test(m"a process with nowhere to keep the names still issues each once"):
          val names: Names = Names(Unset, words, own, moment, Nil)
          val issued: List[Text] = List(names.issue(t"a"), names.issue(t"a"), names.issue(t"a"))
          issued.each(names.release(_))
          words.all(issued.has(_))

        . check(_ == true)

        test(m"the animals and adjectives are Nomenclature's, in lower case, and many"):
          def plain(words: List[Text]): Boolean = words.all: word =>
            word.s.forall { char => char >= 'a' && char <= 'z' }

          ( Names.animals.count { _ => true } > 100, plain(Names.animals),
            Names.animals.has(t"aardvark"), Names.adjectives.count { _ => true } > 100,
            plain(Names.adjectives) )

        . check(_ == (true, true, true, true, true))

    suite(m"Starting the hub"):
      // A launcher such as Burdock's loads a tool's libraries through a URL class loader of its
      // own, from a cache, and leaves only itself on `java.class.path`; the hub must be started
      // from the libraries, which only that loader knows.
      Filing.temporary: scratch =>
        // Each test here is a `check`, which runs inline, not an `assert`, which a runner with
        // workers may defer until after this loan has deleted its directory.
        val directory: java.nio.file.Path = java.nio.file.Path.of(scratch.encode.s).nn

        val jar: java.nio.file.Path = directory.resolve("library.jar").nn
        java.nio.file.Files.write(jar, scala.Array[Byte]())

        val loader: java.net.URLClassLoader =
          java.net.URLClassLoader
            ( scala.Array(jar.toUri.nn.toURL.nn, directory.toUri.nn.toURL.nn),
              ClassLoader.getPlatformClassLoader )

        test(m"the hub's classpath leads with the jars a URL class loader loads, each once"):
          val entries: List[Text] = pyrocosm.classpath(loader)
          (entries.keep(2), entries.count(_ == jar.toString.tt))

        . check(_ == (List(jar.toString.tt, directory.toString.tt), 1))

        test(m"the hub's classpath ends with the JVM's own, made absolute"):
          val path: String = java.lang.System.getProperty("java.class.path").nn

          val parts = path.split(java.io.File.pathSeparator).nn

          val entries: scala.List[Text] =
            scala.collection.immutable.ArraySeq.unsafeWrapArray(parts).toList.map: entry =>
              java.io.File(entry.nn).getAbsolutePath.nn.tt

          val system: List[Text] = List(entries*)

          system.all(pyrocosm.classpath(loader).has(_))

        . check(_ == true)

        test(m"the hub's classpath holds the jar the hub's own class came from"):
          // The JVM's own loader names the jar by its canonical path, and `java.class.path` as
          // it was written, so the two are different texts for one file where a directory above
          // the jar is a symbolic link (as a temporary directory's is on macOS): they are
          // compared as files.
          def real(path: java.nio.file.Path): java.nio.file.Path =
            try path.toRealPath().nn catch case _: java.io.IOException => path

          val uri = classOf[Hub].getProtectionDomain.nn.getCodeSource.nn.getLocation.nn.toURI
          val location: java.nio.file.Path = real(java.nio.file.Path.of(uri).nn)

          pyrocosm.classpath().exists: entry =>
            real(java.nio.file.Path.of(entry.s).nn) == location

        . check(_ == true)

    suite(m"A hub and two leaves"):
      // A hub and two leaves in this JVM, as the `pyrocosm` process and two tools' daemons
      // would be on one machine, with a registry of the test's own, so that the machine's is
      // untouched; the identity is the machine's real one, as it must be for them to admit
      // each other. Each leaf links to the hub alone, and knows the other through it.
      val hubbed: Hubbed = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"hub")

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val start: Long = Journal.daemon.latest
          def logged: scala.List[Text] = kinds(Journal.daemon.since(start))

          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))

          val alpha: Swarm =
            Swarm.start(t"alpha", t"0.1.0", () => List(Service(t"serve", 8081)), Nil, port)

          val beta: Swarm = Swarm.start(t"beta", t"0.1.0", () => Nil, Nil, port)

          await(50)(alpha.nodes().size == 3 && beta.nodes().size == 3 && hub.nodes().size == 3)
          val seen: (Int, Int, Int) = (alpha.nodes().size, beta.nodes().size, hub.nodes().size)
          await(25)(hub.leaves.size == 2)
          val leaves: Int = hub.leaves.size
          val linked: (Boolean, Boolean) = (alpha.hub.present, beta.hub.present)

          // A hundred updates in a hundred milliseconds reach beta, through the hub, as the
          // last of them.
          val live: Live[Sequence[Activity]] = Live(Sequence())
          alpha.expose(live)

          (1 to 100).foreach: index =>
            live() = Sequence(activity.copy(status = Status.Fraction(index/100.0)))
            Thread.sleep(1)

          await(25)(beta.activities().exists(_(1).status == Status.Fraction(1.0)))
          val arrived: Optional[Activity] = beta.activities().head.let(_(1))
          val coalesced: Int = logged.count(_ == t"sent-updated")

          live() = Sequence()
          await(25)(beta.activities().nil)
          val ended: Boolean = beta.activities().nil

          // A tool's own event reaches a subscriber on the other leaf, and an oversized one
          // is refused.
          val promise: Promise[Greeting] = Promise()

          val greetings: Swarm.Filter = Swarm.Filter(kinds = Set[Text](t"greeting"))

          val subscription = beta.subscribe(greetings): (_, envelope) =>
            envelope.event match
              case Bus.Event.Tool(_, _, payload) =>
                Bus.parse[Greeting](payload).let(promise.offer(_))

              case _ =>
                ()

          alpha.publish(t"greeting", Bus.payload(Greeting(t"alpha", 1)))
          val greeted: Optional[Greeting] = safely(promise.await(3.0*Second))
          subscription.cancel()
          val oversized: Boolean = !alpha.publish(t"big", Data.fill(20000) { i => (i%7).toByte })

          // A leaf asking for the gateway makes the hub the gateway, which every node of the
          // machine then reports; the leaf which asked going does not give it up.
          alpha.wantGateway(port, Unset)
          await(25)(alpha.listening.present)

          val gateway: (Boolean, Boolean, Boolean) =
            (alpha.listening.present, beta.listening.present, hub.listening.present)

          Swarm.stop(t"alpha")
          await(25)(beta.nodes().size == 2)
          val survived: Boolean = hub.listening.present && beta.nodes().size == 2

          // The hub going takes every other node with it, and a hub started again is found.
          hub.stop()
          await(25)(beta.nodes().size == 1)
          val orphaned: Int = beta.nodes().size

          val again: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          await(50)(beta.hub.present && beta.nodes().size == 2)
          val relinked: Boolean = beta.hub.present && beta.nodes().size == 2

          again.stop()
          Swarm.stop(t"beta")

          Hubbed
            ( seen, leaves, linked, arrived, coalesced, ended, greeted, oversized, gateway,
              survived, orphaned, relinked )

      test(m"each leaf sees the hub and the other leaf, linked to the hub alone"):
        (hubbed.seen, hubbed.leaves, hubbed.linked)

      . assert(_ == ((3, 3, 3), 2, (true, true)))

      test(m"an activity's updates arrive, coalesced to a few"):
        (hubbed.arrived.let(_.status), hubbed.coalesced <= 5)

      . assert(_ == (Status.Fraction(1.0), true))

      test(m"an activity removed is ended on the other leaf"):
        hubbed.ended

      . assert(_ == true)

      test(m"a tool's own event reaches a subscriber, and an oversized one is refused"):
        (hubbed.greeted, hubbed.oversized)

      . assert(_ == (Greeting(t"alpha", 1), true))

      test(m"the hub is the gateway a leaf asks for, and keeps it when that leaf goes"):
        (hubbed.gateway, hubbed.survived)

      . assert(_ == ((true, true, true), true))

      test(m"a leaf forgets every node with its hub, and finds a hub started again"):
        (hubbed.orphaned, hubbed.relinked)

      . assert(_ == (1, true))

    suite(m"Three machines"):
      // Three machines in this JVM, each with an identity of its own — `Peer.identity` makes a
      // certificate under whichever state home a node's environment names — and a registry and
      // a hub of its own. Machine A has two leaves, and its hub is its gateway; machines B and
      // C each have one leaf, and their hubs keep a link to A's, which relays between its own
      // machine and each of them, and between the two of them, as the hub of its spokes.
      val relayed: Relayed = Filing.temporary: scratch =>
        supervise:
          def temporary(name: Text): Text = subdirectory(scratch, name)

          val config: Text = temporary(t"relay-config")

          def environment(state: Text, runtime: Text): Environment = name =>
            if name == t"XDG_STATE_HOME" then state
            else if name == t"XDG_RUNTIME_DIR" then runtime
            else if name == t"XDG_CONFIG_HOME" then config
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val envA: Environment =
            environment(temporary(t"a-state"), temporary(t"a-runtime"))

          val envB: Environment =
            environment(temporary(t"b-state"), temporary(t"b-runtime"))

          val envC: Environment =
            environment(temporary(t"c-state"), temporary(t"c-runtime"))

          val port: Int = Port[Tcp]().number

          def hub(environment: Environment): Hub =
            Swarm.hub(t"0.1.0", Nil, port)(using Swarm.discovery)
              ( using summon[Monitor], summon[Probate], environment )

            . or(panic(m"another process is the hub"))

          val hubA: Hub = hub(envA)
          val hubB: Hub = hub(envB)
          val hubC: Hub = hub(envC)

          def leaf(name: Text, environment: Environment): Swarm =
            Swarm.start(name, t"0.1.0", () => Nil, Nil, port)
              ( using summon[Monitor], summon[Probate], environment )

          val alpha: Swarm = leaf(t"alpha3", envA)
          val beta: Swarm = leaf(t"beta3", envA)
          val gamma: Swarm = leaf(t"gamma3", envB)
          val delta: Swarm = leaf(t"delta3", envC)

          await(50):
            alpha.nodes().size == 3 && beta.nodes().size == 3 && gamma.nodes().size == 2 &&
              delta.nodes().size == 2

          alpha.wantGateway(port, Unset)
          await(25)(hubA.listening.present)

          // The token every machine shares here, and A's fingerprint, make the declaration B
          // and C link by; each leaf asks its hub for the link.
          val token: Text = Peer.token(using envA).or(t"")
          val fingerprint: Optional[Data] = Peer.parseFingerprint(hubA.node.identity)
          val a: Machine = Machine(t"a", List(t"127.0.0.1"), port, fingerprint, token, Nil)

          gamma.connect(a)
          await(50)(gamma.connected(t"a"))
          delta.connect(a)
          await(50)(delta.connected(t"a"))

          // Seven nodes across three hubs take the longest of anything here to agree, and longer
          // than ten seconds on a slow CI runner; the wait ends as soon as they do.
          await(150):
            alpha.nodes().size == 7 && beta.nodes().size == 7 && gamma.nodes().size == 7 &&
              delta.nodes().size == 7

          val seen: (Int, Int, Int, Int) =
            (alpha.nodes().size, beta.nodes().size, gamma.nodes().size, delta.nodes().size)

          val distinct: Boolean =
            Set(alpha.node.identity, gamma.node.identity, delta.node.identity).size == 3

          // An event of A's leaf reaches B's leaf relayed by two hubs; one of B's leaf reaches
          // A's other leaf by two, and C's leaf by three — each once.
          val atGamma = java.util.concurrent.ConcurrentLinkedQueue[Int]()
          val atBeta = java.util.concurrent.ConcurrentLinkedQueue[Int]()
          val atDelta = java.util.concurrent.ConcurrentLinkedQueue[Int]()

          def hopsOf(queue: java.util.concurrent.ConcurrentLinkedQueue[Int]): List[Int] =
            queue.to[List]

          val fromA: Swarm.Filter = Swarm.Filter(kinds = Set[Text](t"from-a"))
          val fromB: Swarm.Filter = Swarm.Filter(kinds = Set[Text](t"from-b"))

          val subscriptions =
            List
              ( gamma.subscribe(fromA) { (_, envelope) => atGamma.add(envelope.hops) },
                beta.subscribe(fromB) { (_, envelope) => atBeta.add(envelope.hops) },
                delta.subscribe(fromB) { (_, envelope) => atDelta.add(envelope.hops) } )

          alpha.publish(t"from-a", Bus.payload(Greeting(t"alpha", 1)))
          gamma.publish(t"from-b", Bus.payload(Greeting(t"gamma", 2)))
          await(25)(!atGamma.isEmpty && !atBeta.isEmpty && !atDelta.isEmpty)
          snooze(1.0*Second)

          val hops: (List[Int], List[Int], List[Int]) =
            (hopsOf(atGamma), hopsOf(atBeta), hopsOf(atDelta))

          subscriptions.each(_.cancel())

          // B hangs up: A's nodes, and C's, forget it.
          gamma.disconnect(t"a")
          await(50)(beta.nodes().size == 5 && delta.nodes().size == 5)
          val forgotten: (Int, Int) = (beta.nodes().size, delta.nodes().size)

          Swarm.stop(t"delta3")
          Swarm.stop(t"gamma3")
          Swarm.stop(t"beta3")
          Swarm.stop(t"alpha3")
          hubC.stop()
          hubB.stop()
          hubA.stop()

          Relayed(seen, distinct, hops, forgotten)

      test(m"every node of three machines sees every other, through the hubs"):
        (relayed.seen, relayed.distinct)

      . assert(_ == ((7, 7, 7, 7), true))

      test(m"an event crosses to a linked leaf by two hubs, and to the next by three, once each"):
        relayed.hops

      . assert(_ == (List(2), List(2), List(3)))

      test(m"a machine which hangs up is forgotten on every other"):
        relayed.forgotten

      . assert(_ == (5, 5))

    suite(m"Invitations"):
      // A hub in this JVM is the gateway, its leaf invites, and this JVM joins: the invitation
      // is accepted once, the machine is declared, and once revoked it is refused. The
      // declaration and the granted token are written to a configuration directory of the
      // test's own, so that the user's `machines.tel` is untouched; the hub advertises the
      // machine, as the leaf asks, and the joiner looks for it, over an in-memory mDNS bus, so
      // that nothing is multicast on the network.
      val invited: Invited = Filing.temporary: scratch =>
        supervise:
          val start: Long = Journal.daemon.latest
          def logged: scala.List[Text] = kinds(Journal.daemon.since(start))

          val bus: Mdns.Transport.Bus = Mdns.Transport.Bus()

          val inviter: Discovery.Backend =
            Mdns.Responder: () => bus.join(dns"inviter.local", List(ip"127.0.0.1"))

          val joiner: Discovery.Backend =
            Mdns.Responder: () => bus.join(dns"joiner.local", List(ip"127.0.0.2"))

          val config: Text = subdirectory(scratch, t"config")
          val runtime: Text = subdirectory(scratch, t"invite")

          given Environment = name =>
            if name == t"XDG_CONFIG_HOME" then config
            else if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number

          val hub: Hub =
            Swarm.hub(t"0.1.0", Nil, port)(using inviter).or(panic(m"another process is the hub"))

          val gamma: Swarm = Swarm.start(t"gamma", t"0.1.0", () => Nil, Nil, port)
          await(50)(gamma.hub.present)
          gamma.wantGateway(port, Unset)
          await(25)(gamma.listening.present)

          val made: Invitation = unsafely(gamma.invite(port, 60.0*Second)(using inviter))
          val word: Text = Invitation.encode(made)
          val read: Optional[Invitation] = safely(Invitation.parse(word))

          await(25)(logged.contains(t"advertised"))
          val advertised: Boolean = gamma.advertised.present

          val nearby: List[Text] = read.let(Swarm.locate(_)(using joiner)).or(Nil)
          val other: Data = Peer.parseFingerprint(t"00"*32).or(Data())

          val stranger: List[Text] =
            read.let(_.copy(identity = other)).let(Swarm.locate(_)(using joiner)).or(Nil)

          val local: Optional[Invitation] = read.let(_.copy(hosts = List(t"127.0.0.1")))

          def join(name: Text): Optional[Machine] =
            local.let: invitation => safely(gamma.join(invitation, name))

          val joined: Optional[Machine] = join(t"inviter")
          val again: Optional[Machine] = join(t"again")

          val declared: Boolean =
            Machine.shared.let(Machine.parse(_).stdlib.exists(_.name == t"inviter")).or(false)

          val admitted: Boolean = gamma.peers.stdlib.contains(Machine.Identity.local.hostname)

          // The token granted to the joiner admits it to any tool, fume's worker among them.

          val fumeAdmits: Boolean =
            def granted(file: Path on Linux): Optional[Text] =
              try java.nio.file.Files.readString(java.nio.file.Path.of(file.encode.s)).nn.tt.trim
              catch case _: Exception => Unset

            Peer.tokenFile(t"inviter").let(granted(_)).lay(false): granted =>
              Admissions().admit(granted, t"not-the-machine-token", t"fume", t"joiner") match
                case Admission.Peer(_) => true
                case _                 => false

          await(25)(logged.contains(t"withdrawn"))
          val withdrawn: Boolean = gamma.advertised.absent

          val revoked: Int = gamma.revoke(Machine.Identity.local.hostname)
          Swarm.stop(t"gamma")
          hub.stop()

          Invited
            ( word.cut(t" ").stdlib.length, read.present, advertised, nearby, stranger,
              joined.present, again.absent, declared, admitted, fumeAdmits, withdrawn, revoked )

      test(m"an invitation is one word, and reads back"):
        (invited.words, invited.read)

      . assert(_ == (1, true))

      test(m"the inviter is advertised while the invitation is open, and found by its fingerprint"):
        (invited.advertised, invited.nearby, invited.stranger)

      . assert(_ == (true, List(t"inviter.local", t"127.0.0.1"), Nil))

      test(m"the hosts found nearby are tried before those the invitation lists"):
        val listed: List[Text] = List(t"192.168.1.20", t"linux-box.local")

        val invitation: Invitation =
          Invitation(t"linux-box", listed, 8093, Data(), t"token", moment, t"pyrocosm")

        Swarm.nearer(invitation, List(t"linux-box.local", t"10.0.0.5")).hosts

      . assert(_ == List(t"linux-box.local", t"10.0.0.5", t"192.168.1.20"))

      test(m"an invitation is accepted once, and the machine joined is declared"):
        (invited.joined, invited.again, invited.declared, invited.admitted)

      . assert(_ == (true, true, true, true))

      test(m"a token granted to the swarm admits its bearer to any tool"):
        invited.fumeAdmits

      . assert(_ == true)

      test(m"the advert is withdrawn once the invitation is used, and a machine can be revoked"):
        (invited.withdrawn, invited.revoked >= 1)

      . assert(_ == (true, true))

    suite(m"The web origin"):
      // The hub's advert says where its origin is, and a tool names that port, not the usual.
      test(m"the origin's port is the one the machine's hub advertises, and none without it"):
        def hub(identity: Text, port: Int): Advert =
          advert.copy
            ( node     = node.copy(tool = Wire.tool, identity = identity),
              services = List(Service(t"serve", port)) )

        val other: Advert = hub(t"cd"*32, 8090)
        val silent: Advert = hub(node.identity, 8090).copy(services = Nil)

        ( Presences.hub(Sequence(advert, other, hub(node.identity, 49152)), node),
          Presences.hub(Sequence(advert, other), node),
          Presences.hub(Sequence(advert, silent), node) )

      . assert(_ == (49152, Unset, Unset))

      // A hub in this JVM serves the machine's origin on a port of its own; a tool's front-end,
      // on a free port behind it, is reached at `/<tool>/` — its page, and its socket, through
      // the hub — and directly, as the same page; a tool nobody runs is not found; and the
      // origin's own page lists the tool.
      val served: Served = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"origin")

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          val portal: Portal = Portal(hub, Port[Tcp]().number)
          val origin: Int = portal.serve().or(panic(m"the origin could not be bound"))
          hub.web = origin

          val content: Live[Sequence[Block]] = Live(Sequence(Block.paragraph(t"Alpha's page")))

          val interface: Interface =
            Interface
              ( Inline.text(t"Alpha"),
                List
                  ( Panel
                      ( Panel.Id(t"main"), Panel.Role.Primary, Unset, content,
                        Panel.Priority.Essential ) ) )

          val presence: Presence = Presence()

          val alphaReads: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)
          val betaReads: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)

          val frontend: WebFrontend =
            WebFrontend
              ( 0, fallback = mcpFake(t"alpha", alphaReads)(_), presence = presence,
                prefix = t"/alpha" )

          async(frontend.run(interface) { _ => () })
          await(25)(presence.web().present)
          val webPort: Int = presence.web().or(0)

          val alpha: Swarm =
            Swarm.start(t"alpha", t"0.1.0", () => List(Service(t"serve", webPort)), Nil, port)

          await(50)(hub.nodes().exists(_.node.tool == t"alpha"))

          // A second tool, which serves no front-end: its MCP server is on a port of its own,
          // which its node advertises as its `mcp` service.
          val betaPort: Int = Port[Tcp]().number

          val betaServer =
            SocketServer(betaPort).handle:
              mcpFake(t"beta", betaReads)(summon[Http.Request])
              . or(Http.Response(Http.NotFound)(t"Not found"))

          val beta: Swarm =
            Swarm.start(t"beta", t"0.1.0", () => List(Service(t"mcp", betaPort)), Nil, port)

          await(50)(hub.nodes().exists(_.node.tool == t"beta"))

          def fetch(base: Int, path: Text): Http.Response =
            t"http://127.0.0.1:${base.show}$path".as[HttpUrl].fetch()

          val page: Text = fetch(origin, t"/alpha/").receive[Text]
          val landing: Text = fetch(origin, t"/").receive[Text]
          val direct: Text = fetch(webPort, t"/").receive[Text]
          val missing: Int = fetch(origin, t"/beta/").status.code

          // A ping over the browser's socket, tunnelled to the tool's, is answered with a pong.
          val reply: Promise[Text] = Promise()
          val url: Websocket.Url = t"ws://127.0.0.1:${origin.show}/alpha/socket".as[Websocket.Url]

          val ping: Text =
            t"""{"kind":"ping","id":"","text":"","caret":0,"index":0,"version":0,"label":""}"""

          def answer(message: Message): coaxial.Control[Unit] =
            message match
              case Message.Binary(data) => reply.offer(data.utf8)
              case Message.Text(text)   => reply.offer(text)

            coaxial.Control.Terminate

          async:
            url.exchange(())[Message](answer(_)): transmitter =>
              transmitter.send(Message.Text(ping))

          val pong: Optional[Text] = safely(reply.await(5.0*Second))

          // A patch longer than one buffer window — a page of substance — comes through the
          // tunnel whole: the browser's end reads one message, not a window of it at a time.
          val whole: Promise[Int] = Promise()

          async:
            safely:
              url.session: connection ?=>
                val input = connection.messages
                val demand = Credit(Websocket.Frame.maxPayload)
                var reading: Boolean = true

                while reading do input.refill(demand) match
                  case count: Int =>
                    if count > 0 then
                      val data: Data =
                        input.lend: region => range => region.materialize(range.capped(count))

                      input.skip(count)
                      val text: Text = data.utf8

                      if text.contains(t"replace") then
                        whole.offer(text.length)
                        reading = false

                  case _ => reading = false

          snooze(1.0*Second)
          content() = Sequence(Block.paragraph(Text("x".repeat(9000).nn)))
          val patched: Optional[Int] = safely(whole.await(5.0*Second))

          // Over MCP at the origin: a session, the tool listed under alpha's name, called by it,
          // and the session ended.
          def mcp(method: Http.Method, session: Optional[Text], body: Text): Http.Response =
            val json: Http.Header = Http.Header(t"content-type", t"application/json")
            val accept: Http.Header = Http.Header(t"accept", t"application/json, text/event-stream")

            val sessional: List[Http.Header] =
              session.lay(Nil: List[Http.Header]): id => List(Http.Header(t"mcp-session-id", id))

            val headers: List[Http.Header] = List(json, accept) + sessional
            val data: Data = body.in[Data]

            val request =
              Http.Request(method, 1.1, Loopback.loopback, t"/mcp", headers, Loopback.spring(data))

            Loopback.exchange(origin, request).or(panic(m"the origin did not answer"))

          val client: Text = t"""{"name":"test","version":"0"}"""

          val params: Text =
            t"""{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":$client}"""

          val initialize: Text =
            t"""{"jsonrpc":"2.0","id":1,"method":"initialize","params":$params}"""

          val initialized: Optional[Http.Response] = safely(mcp(Http.Post, Unset, initialize))

          val session: Optional[Text] =
            initialized
            . let(_.textHeaders.seek(_.key.lower == t"mcp-session-id").let(_.value))
            . or(Unset)

          val listing: Text = t"""{"jsonrpc":"2.0","id":2,"method":"tools/list"}"""
          val tools: Optional[Text] = safely(mcp(Http.Post, session, listing).receive[Text])
          val hello: Text = t"""{"name":"alpha_hello","arguments":{}}"""
          val call: Text = t"""{"jsonrpc":"2.0","id":3,"method":"tools/call","params":$hello}"""
          val called: Optional[Text] = safely(mcp(Http.Post, session, call).receive[Text])

          // The tool with no front-end is called by its name too.
          val hi: Text = t"""{"name":"beta_hello","arguments":{}}"""
          val greet: Text = t"""{"jsonrpc":"2.0","id":4,"method":"tools/call","params":$hi}"""
          val greeted: Optional[Text] = safely(mcp(Http.Post, session, greet).receive[Text])

          // A resource is read from the tool its URI's scheme names, and no other is asked; one
          // whose scheme names no tool is read from whichever tool has it.
          def reading(id: Int, uri: Text): Text =
            t"""{"jsonrpc":"2.0","id":$id,"method":"resources/read","params":{"uri":"$uri"}}"""

          val read: Optional[Text] =
            safely(mcp(Http.Post, session, reading(5, t"beta://notes")).receive[Text])

          val misread: Int = alphaReads.get

          val found: Optional[Text] =
            safely(mcp(Http.Post, session, reading(6, t"doc://alpha/notes")).receive[Text])

          // A listing is refused without a session, under one the hub never opened, and under
          // one which has ended.
          val sessionless: Int = safely(mcp(Http.Post, Unset, listing).status.code).or(0)
          val unknown: Int = safely(mcp(Http.Post, t"nobody", listing).status.code).or(0)
          val deleted: Int = safely(mcp(Http.Delete, session, t"").status.code).or(0)
          val ended: Int = safely(mcp(Http.Post, session, listing).status.code).or(0)

          Swarm.stop(t"beta")
          betaServer.cancel()
          Swarm.stop(t"alpha")
          frontend.stop()
          portal.stop()
          hub.stop()

          val meta: Text = t"""<meta name="pyro-prefix" content="/alpha">"""

          Served
            ( page.contains(meta), page.contains(t"Alpha's page"),
              landing.contains(t"""href="/alpha/""""), direct.contains(meta), missing, pong,
              session.present, tools, called, deleted, patched, greeted, read, misread, found,
              (sessionless, unknown, ended) )

      test(m"a tool's page is served under its path on the origin, and is the same page directly"):
        (served.prefixed, served.content, served.direct)

      . assert(_ == (true, true, true))

      test(m"the origin's own page lists the tool, and a tool nobody runs is not found"):
        (served.listed, served.missing)

      . assert(_ == (true, 404))

      test(m"a socket through the origin reaches the tool, and its answer comes back"):
        served.pong.let(_.contains(t"pong"))

      . assert(_ == true)

      test(m"a patch longer than a buffer window comes through the origin as one message"):
        served.patched.let(_ > 8192)

      . assert(_ == true)

      test(m"an MCP session at the origin lists the tool's tools by name, calls one, and ends"):
        ( served.session,
          served.tools.let(_.contains(t""""alpha_hello"""")),
          served.called.let(_.contains(t"hello from alpha: hello")),
          served.deleted )

      . assert(_ == (true, true, true, 204))

      test(m"a tool with no front-end is found by its MCP service, listed and called"):
        ( served.tools.let(_.contains(t""""beta_hello"""")),
          served.beta.let(_.contains(t"hello from beta: hello")) )

      . assert(_ == (true, true))

      test(m"a resource is read from the tool its scheme names, and no other is asked"):
        (served.read.let(_.contains(t"the notes of beta")), served.misread)

      . assert(_ == (true, 0))

      test(m"a resource whose scheme names no tool is read from whichever tool has it"):
        served.found.let(_.contains(t"the notes of alpha"))

      . assert(_ == true)

      test(m"a listing is refused with no session, an unknown session and an ended one"):
        served.refused

      . assert(_ == (400, 404, 404))

    suite(m"The machine's one HTTP server"):
      // A hub in this JVM which answers for its tools: a tool's front-end on port 0 binds no
      // port, and is reached at `/<tool>/` on the origin all the same — its page, its socket
      // and its MCP server — over the daemon's passage to the hub.
      val passed: Passed = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"passage")

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          val passages: Passageway = Passageway(hub)
          passages.serve()
          val portal: Portal = Portal(hub, Port[Tcp]().number, passages = passages)
          val origin: Int = portal.serve().or(panic(m"the origin could not be bound"))
          hub.web = origin

          val content: Live[Sequence[Block]] = Live(Sequence(Block.paragraph(t"Gamma's page")))

          val interface: Interface =
            Interface
              ( Inline.text(t"Gamma"),
                List
                  ( Panel
                      ( Panel.Id(t"main"), Panel.Role.Primary, Unset, content,
                        Panel.Priority.Essential ) ) )

          val presence: Presence = Presence()
          presence.prefix() = t"/gamma"
          val reads: juc.atomic.AtomicInteger = juc.atomic.AtomicInteger(0)

          val frontend: WebFrontend =
            WebFrontend(0, fallback = mcpFake(t"gamma", reads)(_), presence = presence)

          async(frontend.run(interface) { _ => () })
          val gamma: Swarm = Swarm.start(t"gamma", t"0.1.0", () => Nil, Nil, port)
          Passages.attend(gamma, presence)
          await(50)(passages.mounted(t"gamma", Mount.served))
          val mounted: Boolean = passages.mounted(t"gamma", Mount.served)

          def fetch(path: Text): Http.Response =
            t"http://127.0.0.1:${origin.show}$path".as[HttpUrl].fetch()

          val page: Text = safely(fetch(t"/gamma/").receive[Text]).or(t"")
          val script: Int = safely(fetch(t"/gamma/pyrocosm.js").receive[Text].length).or(0)
          val absent: Int = safely(fetch(t"/gamma/favicon.ico").status.code).or(0)

          val reply: Promise[Text] = Promise()
          val url: Websocket.Url = t"ws://127.0.0.1:${origin.show}/gamma/socket".as[Websocket.Url]

          val ping: Text =
            t"""{"kind":"ping","id":"","text":"","caret":0,"index":0,"version":0,"label":""}"""

          def answer(message: Message): coaxial.Control[Unit] =
            message match
              case Message.Binary(data) => reply.offer(data.utf8)
              case Message.Text(text)   => reply.offer(text)

            coaxial.Control.Terminate

          async:
            url.exchange(())[Message](answer(_)): transmitter =>
              transmitter.send(Message.Text(ping))

          val pong: Optional[Text] = safely(reply.await(5.0*Second))

          // A patch of substance, pushed by the tool, reaches a browser's socket whole.
          val whole: Promise[Int] = Promise()

          async:
            safely:
              url.session: connection ?=>
                val input = connection.messages
                val demand = Credit(Websocket.Frame.maxPayload)
                var reading: Boolean = true

                while reading do input.refill(demand) match
                  case count: Int =>
                    if count > 0 then
                      val data: Data =
                        input.lend: region => range => region.materialize(range.capped(count))

                      input.skip(count)
                      val text: Text = data.utf8

                      if text.contains(t"replace") then
                        whole.offer(text.length)
                        reading = false

                  case _ => reading = false

          snooze(1.0*Second)
          content() = Sequence(Block.paragraph(Text("x".repeat(9000).nn)))
          val patched: Optional[Int] = safely(whole.await(5.0*Second))

          def mcp(session: Optional[Text], body: Text): Http.Response =
            val json: Http.Header = Http.Header(t"content-type", t"application/json")
            val accept: Http.Header = Http.Header(t"accept", t"application/json, text/event-stream")

            val sessional: List[Http.Header] =
              session.lay(Nil: List[Http.Header]): id => List(Http.Header(t"mcp-session-id", id))

            val request =
              Http.Request
                ( Http.Post, 1.1, Loopback.loopback, t"/mcp", List(json, accept) + sessional,
                  Loopback.spring(body.in[Data]) )

            Loopback.exchange(origin, request).or(panic(m"the origin did not answer"))

          val client: Text = t"""{"name":"test","version":"0"}"""

          val params: Text =
            t"""{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":$client}"""

          val initialize: Text =
            t"""{"jsonrpc":"2.0","id":1,"method":"initialize","params":$params}"""

          val session: Optional[Text] =
            safely(mcp(Unset, initialize))
            . let(_.textHeaders.seek(_.key.lower == t"mcp-session-id").let(_.value))
            . or(Unset)

          val hello: Text = t"""{"name":"gamma_hello","arguments":{}}"""
          val call: Text = t"""{"jsonrpc":"2.0","id":3,"method":"tools/call","params":$hello}"""
          val called: Optional[Text] = safely(mcp(session, call).receive[Text])
          val unbound: Boolean = presence.web().absent

          // The front-end stopping takes its mount away, and the origin no longer has its path.
          frontend.stop()
          await(25)(!passages.mounted(t"gamma", Mount.served))
          val gone: Int = safely(fetch(t"/gamma/").status.code).or(0)

          // A tool which says it serves something before its passage is made is waited for;
          // one which says nothing is not.
          val late: Presence = Presence()
          late.mount(Mount.mcp, (request: Mount.Request) => Mount.Response(200, Nil, Data()))
          val offered: List[Service] = List(Service(Mount.mcp, 0))
          val delta: Swarm = Swarm.start(t"delta", t"0.1.0", () => offered, Nil, port)
          await(50)(hub.nodes().exists(_.node.tool == t"delta"))
          val early: Boolean = passages.mounted(t"delta", Mount.mcp)

          val asking = async(passages.arrived(t"delta", Mount.mcp))
          snooze(0.3*Second)
          Passages.attend(delta, late)

          val arrived: (Boolean, Boolean, Boolean) =
            ( early,
              safely(asking.await(5.0*Second)).or(false),
              passages.arrived(t"nobody", Mount.mcp) )

          Swarm.stop(t"delta")
          Swarm.stop(t"gamma")
          portal.stop()
          passages.stop()
          hub.stop()

          val meta: Text = t"""<meta name="pyro-prefix" content="/gamma">"""

          Passed
            ( mounted, unbound, page.contains(meta) && page.contains(t"Gamma's page"), script,
              absent, pong, patched, called, gone, arrived )

      test(m"a front-end on port 0 is mounted at the hub, and binds no port of its own"):
        (passed.mounted, passed.unbound)

      . assert(_ == (true, true))

      test(m"its page and its script are served by the hub, under its path"):
        (passed.page, passed.script > 1000)

      . assert(_ == (true, true))

      test(m"what it does not have is not found, as the tool says"):
        passed.absent

      . assert(_ == 404)

      test(m"a browser's socket at the hub reaches the tool, and its answer comes back"):
        passed.pong.let(_.contains(t"pong"))

      . assert(_ == true)

      test(m"a patch the tool pushes reaches the browser as one message"):
        passed.patched.let(_ > 8192)

      . assert(_ == true)

      test(m"the tool's MCP server is called at the origin, over the same passage"):
        passed.called.let(_.contains(t"hello from gamma: hello"))

      . assert(_ == true)

      test(m"a tool which has said it is mounted is waited for, until its passage is made"):
        passed.arrived

      . assert(_ == (false, true, false))

      test(m"a front-end which stops is no longer at the origin"):
        passed.gone

      . assert(_ == 404)

      // A hub of an earlier build names no passage: the front-end is told, and serves on a port
      // of its own, which is how such a hub finds it.
      val fallen: (Boolean, Boolean) = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"earlier")

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          val presence: Presence = Presence()
          presence.prefix() = t"/delta"
          val interface: Interface = Interface(Inline.text(t"Delta"), Nil)
          val frontend: WebFrontend = WebFrontend(0, presence = presence)
          async(frontend.run(interface) { _ => () })
          val before: Boolean = presence.web().absent
          val delta: Swarm = Swarm.start(t"delta", t"0.1.0", () => Nil, Nil, port)
          Passages.attend(delta, presence)
          await(50)(presence.web().present)
          val after: Boolean = presence.web().present
          frontend.stop()
          Swarm.stop(t"delta")
          hub.stop()
          (before, after)

      test(m"under a hub with no passage, a front-end takes a port of its own"):
        fallen

      . assert(_ == (true, true))

    suite(m"The journal"):
      test(m"entries are returned oldest first, after the one asked for"):
        val journal: Journal = Journal(10)
        journal.record(Log.Level.Info, moment, m"one")
        journal.record(Log.Level.Info, moment, m"two")
        journal.record(Log.Level.Info, moment, m"three")
        (journal.latest, journal.since(1L).stdlib.map(_.message.text))

      . assert(_ == (3L, scala.List(t"two", t"three")))

      test(m"only the newest entries are kept, and their numbers are not reused"):
        val journal: Journal = Journal(5)
        (1 to 12).foreach: index => journal.record(Log.Level.Info, moment, m"entry $index")
        val held = journal.since(0L).stdlib
        (held.map(_.sequence), held.head.message.text)

      . assert(_ == (scala.List(8L, 9L, 10L, 11L, 12L), t"entry 8"))

      test(m"entries below a level are left out"):
        val journal: Journal = Journal(10)
        journal.record(Log.Level.Fine, moment, m"detail")
        journal.record(Log.Level.Warn, moment, m"trouble")
        journal.record(Log.Level.Info, moment, m"news")
        journal.since(0L, Log.Level.Info).stdlib.map(_.message.text)

      . assert(_ == scala.List(t"trouble", t"news"))

      test(m"an instant is shown as the time of day, to the millisecond"):
        Journal.time(Instant.of[Unix](1791108067215L), tz"UTC")

      . assert(_ == t"10:01:07.215")

      test(m"a beat and a carried event are fine detail, and a lost link a warning"):
        val laptop: Party = Party.Caller(t"laptop")
        val beat: Event = Event.Sent(Wire.Beat(moment, Unset), laptop)
        val carry: Event = Event.Received(Wire.carry(envelope(Bus.Event.Left(node))), laptop)
        (beat.level, carry.level, Event.Lost(laptop, 3.0*Second).level, Event.Appeared(node).level)

      . assert(_ == (Log.Level.Fine, Log.Level.Fine, Log.Level.Warn, Log.Level.Info))

      test(m"a carried event is told by its kind and number"):
        val ended: Wire = Wire.carry(envelope(Bus.Event.Ended(node, t"run-1")))
        val sent: Event = Event.Sent(ended, Party.Local(t"fury", 7L))
        sent.communicate.text

      . assert(_ == t"→ carry ended fume's run-1 #7 to fury (pid 7)")

      test(m"the pause before a link is made again doubles, to half a minute at most"):
        scala.List(0, 1, 2, 3, 4, 5, 9).map(Swarm.delay(_).value.toInt)

      . assert(_ == scala.List(1, 2, 4, 8, 16, 30, 30))
