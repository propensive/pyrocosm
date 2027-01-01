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

import soundness.*

import Fixtures.subdirectory
import probates.cancelProbate
import proscenium.List
import strategies.throwUnsafely
import threads.platformThreads

// A tool's part in the language server, and the hub's port for tools (doc/lsp.md §3.4, §3.5):
// a tool's service against a front which is scripted, over a link in memory; and a hub in
// this JVM which a tool's node links to, as a daemon's does.
object LspTests extends Suite(m"Pyrocosm language server tests"):
  private val method: Text = t"textDocument/documentSymbol"
  private val publishing: Text = t"textDocument/publishDiagnostics"
  private val path: Text = t"/work/example/src/core/example.One.scala"
  private val source: Text = t"package example\n\nobject One\n"
  private val symbols: Interest = Interest(method, t"primary", List(t"scala"), Nil, false, 200)
  private val both: Interest = symbols.copy(kinds = List(t"scala", t"tel"))
  private val linting: Interest = Interest(publishing, t"publisher", List(t"scala"), Nil, true, 0)

  private val slice: Findings =
    Findings(List(Finding(Gravity.Warning, t"an unused import", start = 16, end = 22)))

  private val configured: Counsel =
    Counsel.Configured
      ( session   = t"otter",
        path      = path,
        build     = t"/work/example",
        module    = t"example/core",
        universe  = t"main",
        compiler  = t"3.11.0",
        release   = t"21",
        options   = Nil,
        classpath = Nil,
        sources   = List(path),
        output    = Unset,
        ready     = true,
        stamp     = t"5f2a" )

  private val registering: Counsel =
    Counsel.Register(t"gamma", t"1.2.3", List(t"gamma", t"daemon"), List(symbols, linting))

  private val sequence: List[Text] =
    List
      ( t"opened otter scala 1 ${source.length.toString.tt}", t"changed 2 2", t"saved 2 5f2a",
        t"configured example/core", t"closed otter" )

  private val worked: List[Counsel] =
    List(Counsel.Progress(t"5", 500, t"typing"), Counsel.Answer(t"5", 4, Unset, Unset))

  private val publication: Counsel =
    Counsel.Publish(t"otter", path, Grade.Lint, 2, Unset, Counsels.payload(slice).length)

  private val forgotten: List[Counsel] =
    List(Counsel.Failed(t"1", t"unavailable", t"expired"), Counsel.Answer(t"2", 4, Unset, Unset))

  private val kept: Counselway.Registration =
    Counselway.Registration(t"gamma", t"1.2.3", List(t"gamma", t"daemon"), List(linting), Nil)

  private val scalaOnly: Interest = symbols.copy(kinds = List(t"scala"))
  private val telOnly: Interest = symbols.copy(kinds = List(t"tel"))

  private val numbers: Array[Int] =
    Array.gather[Int]: numbers => List(0, 7, 0, 0, 8, 7, 9, 1).each(numbers.add(_))

  private def ask(id: Text, method: Text, budget: Int = 200): Counsel =
    Counsel.Ask(id, method, t"otter", path, 4, Unset, budget, Unset)

  private def eventually(condition: => Boolean): Boolean =
    var waits: Int = 0

    while !condition && waits < 100 do
      Thread.sleep(50L)
      waits += 1

    condition

  // A tool which says what it was told, and answers by the method's name: `echo` with the
  // payload it was given; `crash` by failing; `slow` once it is no longer wanted; `later`
  // from another thread, when the test has it answer; `working` after saying how far it has
  // got; and nothing else at all.
  private class Scripted
    ( name: Text, wanted: List[Interest] = List(symbols, linting), patience: Long = 10000L )
  extends LspService(name, t"1.2.3"):

    private val events: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    @volatile
    var held: Optional[LspService.Request] = Unset

    @volatile
    var late: Optional[Boolean] = Unset

    def launcher: List[Text] = List(name, t"daemon")
    def interests: List[Interest] = wanted
    override def grace: Long = patience

    // What the tool was told next, within five seconds.
    def event(): Optional[Text] = Optional(events.poll(5L, juc.TimeUnit.SECONDS))

    override def joined(): Unit = events.put(t"joined")
    override def parted(): Unit = events.put(t"parted")

    override def opened(session: Text, path: Text, kind: Text, version: Int, text: Text): Unit =
      if path == t"/bad" then throw java.lang.IllegalStateException("a bad path")
      events.put(t"opened $session $kind ${version.toString.tt} ${text.length.toString.tt}")

    override def changed(session: Text, path: Text, version: Int, edits: List[Edit]): Unit =
      events.put(t"changed ${version.toString.tt} ${edits.stdlib.length.toString.tt}")

    override def saved(session: Text, path: Text, version: Int, digest: Text): Unit =
      events.put(t"saved ${version.toString.tt} $digest")

    override def closed(session: Text, path: Text): Unit = events.put(t"closed $session")

    override def configured(configuration: Counsel.Configured): Unit =
      events.put(t"configured ${configuration.module}")

    override def cancel(request: LspService.Request): Unit = events.put(t"cancel ${request.id}")

    override def ask(request: LspService.Request): Unit =
      if request.method == t"echo" then
        request.answer(request.payload).unit
      else if request.method == t"crash" then
        throw java.lang.IllegalStateException("boom")
      else if request.method == t"slow" then
        events.put(t"slow")
        while !request.cancelled do Thread.sleep(10L)
        late = request.answer()
      else if request.method == t"later" then
        held = request
        events.put(t"later ${request.id}")
      else if request.method == t"working" then
        request.progress(500, t"typing")
        request.answer().unit
      else if request.method == t"tokens" then
        refresh(t"tokens", request.session, request.path)
        request.answer(Counsels.payload(Tokens(t"a81d", 2)), bulk = Counsels.bulk(numbers)).unit
      else
        super.ask(request)

  // What a tool's service was seen to do, against a scripted front.
  private case class Told
    ( unlinked:   Boolean,
      first:      Optional[Counsel],
      joined:     Optional[Text],
      events:     List[Optional[Text]],
      echoed:     Optional[Liaison.Parcel],
      unknown:    Optional[Counsel],
      crashed:    Optional[Counsel],
      awaited:    Int,
      cancelled:  Optional[Text],
      late:       Optional[Boolean],
      working:    List[Optional[Counsel]],
      noticed:    Boolean,
      later:      (Optional[Boolean], Optional[Counsel], Optional[Boolean]),
      published:  (Optional[Counsel], Optional[Findings]),
      written:    (Optional[Counsel], Optional[Findings]),
      reopened:   Optional[Counsel],
      level:      Optional[Counsel],
      again:      Optional[Counsel],
      settled:    Int,
      parting:    List[Optional[Text]],
      attached:   (Boolean, Boolean),
      expired:    List[Optional[Counsel]],
      tokens:     (Optional[Counsel], Optional[Tokens], Optional[Int]) )

  // What a hub's port for tools was seen to do.
  private case class Linked
    ( advertised: Boolean,
      registered: Optional[Counselway.Registration],
      heard:      List[Optional[Text]],
      opened:     List[Optional[Text]],
      nobody:     Boolean,
      alpha:      Optional[Counselway.Registration],
      beta:       Optional[Counselway.Registration],
      primaries:  List[Text],
      publishers: List[Text],
      freed:      Optional[Counselway.Registration],
      replaced:   (Boolean, Boolean),
      parted:     List[Text],
      stopped:    (Boolean, Boolean) )

  // A front which records what the tools say.
  private class Recording extends Counselway.Front:
    private val events: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()
    val partings: juc.ConcurrentLinkedQueue[Text] = juc.ConcurrentLinkedQueue()

    def event(): Optional[Text] = Optional(events.poll(5L, juc.TimeUnit.SECONDS))

    override def registered(registration: Counselway.Registration): Unit =
      events.put(t"registered ${registration.tool}")

    override def parted(tool: Text): Unit = partings.add(tool).unit

    override def heard(tool: Text, parcel: Liaison.Parcel): Unit =
      val count: Int =
        parcel.payload.let(Counsels.findings(_)).lay(0)(_.findings.stdlib.length)

      val what: Text = parcel.message.toString.tt.cut(t"(").head
      events.put(t"heard $tool $what ${count.toString.tt}")

  def run(): Unit =
    suite(m"A tool's service"):
      val told: Told = supervise:
        val service: Scripted = Scripted(t"gamma")
        val unlinked: Boolean = service.notice(t"info", t"nobody hears this")
        val (near, far) = Liaison.pair()
        val front: Hearing = Hearing(far)
        val conversing = async(service.converse(near))
        val first: Optional[Counsel] = front.message()
        val joined: Optional[Text] = service.event()

        far.post(Counsel.Opened(t"otter", path, t"scala", 1, Unset), Counsels.payload(source))
        far.post(Counsel.Changed(t"otter", path, 2, List(Edit(0, 0, t"x"), Edit(4, 5, t""))))
        far.post(Counsel.Saved(t"otter", path, 2, t"5f2a"))
        far.post(configured)
        far.post(Counsel.Closed(t"otter", path))

        val events: List[Optional[Text]] =
          List(service.event(), service.event(), service.event(), service.event(), service.event())

        far.post(ask(t"1", t"echo"), Counsels.payload(source))
        val echoed: Optional[Liaison.Parcel] = front.next()
        far.post(ask(t"2", t"textDocument/hover"))
        val unknown: Optional[Counsel] = front.message()
        far.post(ask(t"3", t"crash"))
        val crashed: Optional[Counsel] = front.message()

        // A request which is no longer wanted: the tool is told, and what it then answers is
        // not said, so the next thing the front hears is of the request after.
        far.post(ask(t"4", t"slow"))
        service.event()
        val awaited: Int = service.awaited
        far.post(Counsel.Cancel(t"4"))
        val cancelled: Optional[Text] = service.event()
        eventually(service.late.present)
        far.post(ask(t"5", t"working"))
        val working: List[Optional[Counsel]] = List(front.message(), front.message())

        // A handler which fails: the front is told, and the link stands.
        far.post(Counsel.Opened(t"otter", t"/bad", t"scala", 1, Unset), Counsels.payload(source))

        val noticed: Boolean = front.message() match
          case Counsel.Notice(importance, message, _) =>
            importance == t"error" && message.contains(t"a bad path")

          case _ =>
            false

        // A request settled later, from another thread, and settled once.
        far.post(ask(t"6", t"later"))
        service.event()
        val answered: Optional[Boolean] = service.held.let(_.answer(version = 3))
        val answer: Optional[Counsel] = front.message()
        val twice: Optional[Boolean] = service.held.let(_.fail(LspService.stale))

        service.publish(t"otter", path, Grade.Lint, 2, Unset, slice)
        val published: Optional[Liaison.Parcel] = front.next()
        service.publish(t"otter", path, Grade.Lint, 2, Unset, Counsels.payload(slice))
        val written: Optional[Liaison.Parcel] = front.next()
        service.reopen(t"otter", path)
        val reopened: Optional[Counsel] = front.message()
        service.level(t"otter", path, Grade.Parse, 2)
        val level: Optional[Counsel] = front.message()
        service.register()
        val again: Optional[Counsel] = front.message()
        val settled: Int = service.awaited

        // An answer with a second frame, after a refresh.
        far.post(ask(t"8", t"tokens"))
        val refreshed: Optional[Counsel] = front.message()
        val counted: Optional[Liaison.Parcel] = front.next()

        val tokens: (Optional[Counsel], Optional[Tokens], Optional[Int]) =
          ( refreshed, counted.let(_.payload).let(Counsels.tokens(_)),
            counted.let(_.bulk).let(Counsels.numbers(_)).let(_.length) )

        // The link is lost: what was asked and not settled is cancelled, and the tool told.
        far.post(ask(t"7", t"later"))
        service.event()
        val linked: Boolean = service.attached
        far.close()
        val parting: List[Optional[Text]] = List(service.event(), service.event())
        safely(conversing.await(5.0*Second))

        // A request nobody settles, and which the front forgets to cancel, is given up.
        val forgetful: Scripted = Scripted(t"delta", patience = 0L)
        val (close, distant) = Liaison.pair()
        val other: Hearing = Hearing(distant)
        val second = async(forgetful.converse(close))
        other.message()
        distant.post(ask(t"1", t"later", 0))
        forgetful.event()
        forgetful.event()
        Thread.sleep(20L)
        distant.post(ask(t"2", t"echo"))
        val expired: List[Optional[Counsel]] = List(other.message(), other.message())
        distant.close()
        safely(second.await(5.0*Second))

        Told
          ( unlinked, first, joined, events, echoed, unknown, crashed, awaited, cancelled,
            service.late, working, noticed, (answered, answer, twice),
            (published.let(_.message), published.let(_.payload).let(Counsels.findings(_))),
            (written.let(_.message), written.let(_.payload).let(Counsels.findings(_))), reopened,
            level, again, settled, parting, (linked, service.attached), expired, tokens )

      test(m"nothing is said where there is no front to say it to"):
        told.unlinked

      . assert(_ == false)

      test(m"the tool speaks first: what it is, the command which starts it, and its interests"):
        told.first

      . assert(_ == registering)

      test(m"the tool is told that it has a front, once it has registered"):
        told.joined

      . assert(_ == t"joined")

      test(m"a document's events are heard in the order they were said, the text with them"):
        told.events

      . assert(_ == sequence)

      test(m"a request is answered, with its payload, for the basis it was asked about"):
        (told.echoed.let(_.message), told.echoed.let(_.payload).let(Counsels.text(_)))

      . assert(_ == (Counsel.Answer(t"1", 4, Unset, Counsels.payload(source).length), source))

      test(m"a method the tool does not know fails as unknown"):
        told.unknown

      . assert(_ == Counsel.Failed(t"2", t"unknown", t""))

      test(m"a request whose handler fails is failed, and says why"):
        told.crashed match
          case Counsel.Failed(id, reason, detail) => (id, reason, detail.contains(t"boom"))
          case _                                  => (t"", t"", false)

      . assert(_ == (t"3", t"crashed", true))

      test(m"a request which is being worked on is awaited"):
        told.awaited

      . assert(_ == 1)

      test(m"the tool is told when a request is no longer wanted, and its answer is not said"):
        (told.cancelled, told.late)

      . assert(_ == (t"cancel 4", false))

      test(m"a request says how far it has got, and is then answered"):
        told.working

      . assert(_ == worked)

      test(m"a handler which fails is reported to the front, and the link stands"):
        told.noticed

      . assert(_ == true)

      test(m"a request is settled from any thread, for the version it was answered for, once"):
        told.later

      . assert(_ == (true, Counsel.Answer(t"6", 3, Unset, Unset), false))

      test(m"a slice is published as a payload, whose length its message says"):
        told.published

      . assert(_ == (publication, slice))

      test(m"a slice which is written already is published as it is"):
        told.written

      . assert(_ == (publication, slice))

      test(m"a tool whose copy of a text has parted from the editor's asks for it again"):
        told.reopened

      . assert(_ == Counsel.Reopen(t"otter", path))

      test(m"the level a document has reached is said"):
        told.level

      . assert(_ == Counsel.Level(t"otter", path, Grade.Parse, 2))

      test(m"the tool registers again when its interests change"):
        told.again

      . assert(_ == registering)

      test(m"nothing settled is still awaited"):
        told.settled

      . assert(_ == 0)

      test(m"when the link is lost what was asked is cancelled, and the tool told it has parted"):
        told.parting

      . assert(_ == List(t"cancel 7", t"parted"))

      test(m"a tool is attached for as long as its link lasts"):
        told.attached

      . assert(_ == (true, false))

      test(m"the tool says what should be asked for again, and answers with a second frame"):
        told.tokens

      . assert(_ == (Counsel.Refresh(t"tokens", t"otter", path), Tokens(t"a81d", 2), 8))

      test(m"a request nobody settles in the time it could be wanted is given up"):
        told.expired

      . assert(_ == forgotten)

    suite(m"The hub's port for tools"):
      val linked: Linked = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"counsel")

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          val front: Recording = Recording()
          val counsels: Counselway = Counselway(hub, front)
          counsels.serve()

          // A tool's node, whose service finds the hub's port in its advert and links to it.
          val service: Scripted = Scripted(t"gamma", List(linting))
          val gamma: Swarm = Swarm.start(t"gamma", t"0.1.0", () => Nil, Nil, port)
          val attending = async(service.attend(gamma))
          eventually(counsels.registration(t"gamma").present)
          val advertised: Boolean = hub.self.services.exists(_.name == Counsels.service)
          val registered: Optional[Counselway.Registration] = counsels.registration(t"gamma")
          val joined: Optional[Text] = service.event()

          val opening: Counsel = Counsel.Opened(t"otter", path, t"scala", 1, Unset)
          counsels.tell(t"gamma", opening, Counsels.payload(source))

          val opened: List[Optional[Text]] = List(joined, service.event())
          service.publish(t"otter", path, Grade.Lint, 1, Unset, slice)
          val heard: List[Optional[Text]] = List(front.event(), front.event())
          val nobody: Boolean = counsels.tell(t"nobody", Counsel.Closed(t"otter", path))

          // Two tools which would each be the primary for one method: the first is, for the
          // kind of document it named, and the second for whatever is left. Each end of a
          // link is read, as a tool's is: an end nobody reads hears nothing, and gives it up.
          def register(name: Text, interest: Interest): Counsel =
            Counsel.Register(name, t"0.1.0", List(name), List(interest))

          val (alphaNear, alphaFar) = Liaison.pair()
          Hearing(alphaNear)
          async(counsels.attend(alphaFar))
          alphaNear.post(register(t"alpha", symbols))
          eventually(counsels.registration(t"alpha").present)
          val (betaNear, betaFar) = Liaison.pair()
          Hearing(betaNear)
          async(counsels.attend(betaFar))
          betaNear.post(register(t"beta", both))
          eventually(counsels.registration(t"beta").present)
          val alpha: Optional[Counselway.Registration] = counsels.registration(t"alpha")
          val beta: Optional[Counselway.Registration] = counsels.registration(t"beta")

          val primaries: List[Text] =
            List(t"scala", t"tel").bind(counsels.interested(method, t"primary", _).map(_(0)))

          val publishers: List[Text] =
            counsels.interested(publishing, t"publisher", t"scala").map(_(0))

          // The first goes, and the second, registering again, is the primary for both.
          alphaNear.close()
          eventually(counsels.registration(t"alpha").absent)
          betaNear.post(register(t"beta", both))
          eventually(counsels.registration(t"beta").lay(false)(_.refused.nil))
          val freed: Optional[Counselway.Registration] = counsels.registration(t"beta")

          // A newer link of a tool takes the place of its older, which is hung up on, and
          // the tool has not parted.
          val (newerNear, newerFar) = Liaison.pair()
          Hearing(newerNear)
          async(counsels.attend(newerFar))
          newerNear.post(register(t"beta", symbols))
          eventually(!betaNear.open)

          val replaced: (Boolean, Boolean) =
            (betaNear.open, counsels.registration(t"beta").lay(false)(_.interests == List(symbols)))

          Thread.sleep(200L)
          val parted: List[Text] = List(front.partings.toArray.nn.map(_.toString.tt)*)

          // The tool's service stops: its link goes, and its registration with it.
          service.stop()
          eventually(counsels.registration(t"gamma").absent)

          val stopped: (Boolean, Boolean) =
            (counsels.registration(t"gamma").absent, service.attached)

          safely(attending.await(5.0*Second))
          newerNear.close()
          Swarm.stop(t"gamma")
          counsels.stop()
          hub.stop()

          Linked
            ( advertised, registered, heard, opened, nobody, alpha, beta, primaries, publishers,
              freed, replaced, parted, stopped )

      test(m"the hub advertises the port its tools link to"):
        linked.advertised

      . assert(_ == true)

      test(m"a tool's node links to it, and its registration is kept"):
        linked.registered

      . assert(_ == kept)

      test(m"what the hub says to a tool by name, the tool hears, with its payload"):
        linked.opened

      . assert(_ == List(t"joined", t"opened otter scala 1 ${source.length.toString.tt}"))

      test(m"the front is told of a registration, and of what a tool says, with its payload"):
        linked.heard

      . assert(_ == List(t"registered gamma", t"heard gamma Publish 1"))

      test(m"nothing is said to a tool which is not linked"):
        linked.nobody

      . assert(_ == false)

      test(m"the first tool to register as a method's primary for a kind of document is it"):
        linked.alpha.let: registration => (registration.interests, registration.refused)

      . assert(_ == (List(symbols), Nil))

      test(m"a second is refused that kind, and is the primary for the rest it named"):
        linked.beta.let: registration => (registration.interests, registration.refused)

      . assert(_ == (List(telOnly), List(scalaOnly)))

      test(m"who is interested is found by method, role and kind of document"):
        (linked.primaries, linked.publishers)

      . assert(_ == (List(t"alpha", t"beta"), List(t"gamma")))

      test(m"a tool whose link ends has parted, and what it held another may then register"):
        (linked.parted.has(t"alpha"), linked.freed.let(_.interests), linked.freed.let(_.refused))

      . assert(_ == (true, List(both), Nil))

      test(m"a newer link of a tool takes the place of its older, and the tool has not parted"):
        (linked.replaced, linked.parted.has(t"beta"))

      . assert(_ == ((false, true), false))

      test(m"a service which stops is unlinked, and its registration goes"):
        linked.stopped

      . assert(_ == (true, false))
