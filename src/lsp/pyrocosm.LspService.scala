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
import java.util.concurrent.atomic as juca

// Excluded from the umbrella: `Service` (urticose's), which would outrank this package's own,
// since a wildcard import beats a package member declared in another file.
import soundness.{Service as _, *}

// A tool's part in the language server, as a service of its daemon (doc/lsp.md §3.4, §3.5):
// what the tool is asked and told, and what it says. The daemon makes a link to the port the
// machine's hub advertises as `counsel`, and keeps it for as long as it lives; the tool speaks
// first, with its registration, and from then on the front, in the hub, tells it of documents
// and asks, and the tool answers and publishes. A hub which advertises no such port fronts no
// language server, and the tool waits for one which does. A tool asks the front for one thing,
// a document's text again when its own copy has parted from it (`reopen`), and never calls
// another tool.
//
// A tool extends this, says what it is interested in (`interests`) and the command which
// starts it (`launcher`), and overrides what it handles. A document's events are heard on the
// link's reader, in the order they were said, so a handler of one must return at once: it
// records, and wakes whatever works. A request is heard on a task of its own, and is settled
// by its `answer` or its `fail`, from any thread, then or later.
object LspService:
  // The reasons a request is not answered (§4.5).
  val unknown: Text = t"unknown"
  val stale: Text = t"stale"
  val unavailable: Text = t"unavailable"
  val cancelled: Text = t"cancelled"
  val crashed: Text = t"crashed"

  // How long after it was asked a request which nobody has settled is given up, beyond four
  // times its budget, in milliseconds: the front cancels what it no longer waits for, and
  // this is for the request it did not.
  val grace: Long = 10000L

  // One request of the tool: what was asked, with the method's own payload, and how it is
  // settled. It is settled once: by an answer, by a failure, or by the front's no longer
  // wanting it, after which nothing more is said of it.
  class Request private[pyrocosm]
    ( val ask:                   Counsel.Ask,
      val payload:               Optional[Data],
      link:                      Link,
      private[pyrocosm] val expiry: Long ):

    private val settled: juca.AtomicBoolean = juca.AtomicBoolean(false)
    private val unwanted: juca.AtomicBoolean = juca.AtomicBoolean(false)

    def id: Text = ask.id
    def method: Text = ask.method
    def session: Text = ask.session
    def path: Text = ask.path

    // Whether the front no longer wants this: whatever is working on it should stop.
    def cancelled: Boolean = unwanted.get

    private def settle(): Boolean =
      val first: Boolean = !settled.getAndSet(true)
      if first then link.forget(this)
      first

    private[pyrocosm] def drop(): Boolean =
      unwanted.set(true)
      settle()

    // The answer, with the basis it is true of, which is the request's unless it was
    // answered for another. False if the request was settled already, and nothing was said.
    def answer
      ( payload: Optional[Data] = Unset,
        version: Optional[Int]  = ask.version,
        digest:  Optional[Text] = ask.digest,
        bulk:    Optional[Data] = Unset )
    :   Boolean =

      settle() && link.liaison.post(Counsel.Answer(id, version, digest, Unset), payload, bulk)

    def fail(reason: Text, detail: Text = t""): Boolean =
      settle() && link.liaison.post(Counsel.Failed(id, reason, detail))

    // How far the request has got, for one which takes long: a request which says so is not
    // taken for one whose tool has stopped (§3.9).
    def progress(permille: Int, stage: Text): Boolean =
      !settled.get && link.liaison.post(Counsel.Progress(id, permille, stage))

  // One link to the front, and what has been asked over it and is not yet settled.
  private[pyrocosm] class Link(val liaison: Liaison):
    private val pending: juc.ConcurrentHashMap[Text, Request] = juc.ConcurrentHashMap()

    def awaited: Int = pending.size
    def keep(request: Request): Unit = pending.put(request.id, request)
    def find(id: Text): Optional[Request] = Optional(pending.get(id))
    def forget(request: Request): Unit = pending.remove(request.id, request)

    // The requests nobody settled in the time they could have been wanted.
    def expired(): List[Request] =
      val instant: Long = java.lang.System.nanoTime
      var late: List[Request] = Nil
      pending.values.nn.forEach: request => if request.nn.expiry < instant then late ::= request.nn
      late

    def all(): List[Request] =
      var every: List[Request] = Nil
      pending.values.nn.forEach: request => every ::= request.nn
      every

abstract class LspService(val tool: Text, val release: Text) extends Tool.Service:
  import LspService.{Link, Request}

  // The service has no port: its link is one it makes. It is run by every daemon of the
  // tool, from its start.
  def keyword: Text = Counsels.service
  def portKeyword: Text = t"counselPort"
  def port: Int = 0
  override def always: Boolean = true

  // ── what the tool declares ───────────────────────────────────────────────────────────────

  // The command which starts the tool's daemon, by which the front starts it again (§3.9);
  // and what it wants to be asked and told (§3.5), read each time it registers.
  def launcher: List[Text]
  def interests: List[Interest]

  // ── what the tool is told ────────────────────────────────────────────────────────────────

  // A link to a front has been made, and the registration said: whatever the tool has
  // published is unknown to this front, and is published again. And the link has been lost:
  // every request asked over it has been cancelled.
  def joined(): Unit = ()
  def parted(): Unit = ()

  // A document's events, on the link's reader: each returns at once.
  def opened(session: Text, path: Text, kind: Text, version: Int, text: Text): Unit = ()
  def changed(session: Text, path: Text, version: Int, edits: List[Edit]): Unit = ()
  def saved(session: Text, path: Text, version: Int, digest: Text): Unit = ()
  def closed(session: Text, path: Text): Unit = ()
  def configured(configuration: Counsel.Configured): Unit = ()

  // A request, on a task of its own; and that a request is no longer wanted, on the link's
  // reader, so that whatever works on it elsewhere is stopped. A method the tool does not
  // know is one it should not have been asked.
  def ask(request: Request): Unit = request.fail(LspService.unknown).unit
  def cancel(request: Request): Unit = ()

  // How long beyond four times its budget a request nobody has settled is kept.
  def grace: Long = LspService.grace

  // ── what the tool says ───────────────────────────────────────────────────────────────────

  @volatile
  private var current: Optional[Link] = Unset

  private val halted: juca.AtomicBoolean = juca.AtomicBoolean(false)

  private def say(message: Counsel, payload: Optional[Data] = Unset): Boolean =
    current.lay(false)(_.liaison.post(message, payload))

  // Whether there is a front to say anything to; and how many of its requests are unsettled.
  def attached: Boolean = current.lay(false)(_.liaison.open)
  def awaited: Int = current.lay(0)(_.awaited)

  // Each is false, and nothing is said, if there is no link: what matters of it is said again
  // when one is made (`joined`).
  def register(): Boolean = say(Counsel.Register(tool, release, launcher, interests))

  def level(session: Text, path: Text, grade: Grade, version: Int): Boolean =
    say(Counsel.Level(session, path, grade, version))

  // A slice of diagnostics: every finding the tool has for the document at this grade, for a
  // version of a session's buffer, or for the saved text of that digest, for every session.
  def publish
    ( session:  Optional[Text],
      path:     Text,
      grade:    Grade,
      version:  Optional[Int],
      digest:   Optional[Text],
      findings: Findings )
  :   Boolean =

    publish(session, path, grade, version, digest, Counsels.payload(findings))

  // The same, of a slice which is written already: a tool whose findings are made where its
  // service cannot read them, as Fever's are, sends their bytes on as they are.
  def publish
    ( session: Optional[Text],
      path:    Text,
      grade:   Grade,
      version: Optional[Int],
      digest:  Optional[Text],
      payload: Data )
  :   Boolean =

    say(Counsel.Publish(session, path, grade, version, digest, Unset), payload)

  // The tool's copy of a document's text is not the editor's: the front is to open the
  // document to it again, and until then the tool knows nothing of it.
  def reopen(session: Text, path: Text): Boolean = say(Counsel.Reopen(session, path))

  def activity(token: Text, title: Text, permille: Optional[Int], stage: Text, done: Boolean)
  :   Boolean =

    say(Counsel.Activity(token, title, permille, stage, done))

  def notice(importance: Text, message: Text, show: Boolean = false): Boolean =
    say(Counsel.Notice(importance, message, show))

  // What a document is compiled with (§3.6), from the tool which is asked for it: said when
  // it is asked for, before the request is answered, and whenever it is otherwise than it
  // was said to be. A tool which cannot say which documents that is of says instead that
  // configurations should be asked for again (`refresh`, of `Counsels.configuration`).
  def configure(configuration: Counsel.Configured): Boolean = say(configuration)

  // What an editor was given of `aspect` has changed, and should be asked for again: for
  // one document of a session, or for all.
  def refresh(aspect: Text, session: Optional[Text] = Unset, path: Optional[Text] = Unset)
  :   Boolean =

    say(Counsel.Refresh(aspect, session, path))

  // ── one link ─────────────────────────────────────────────────────────────────────────────

  // A handler which fails does not take the link with it: the front is told, for its log.
  private def guarded(what: Text)(handler: => Unit): Unit =
    try handler catch case error: Exception =>
      notice(t"error", t"${tool}: $what failed: ${error.toString.tt}").unit

  // Serves one link until it ends: the registration first, then whatever the front says.
  def converse(liaison: Liaison)(using Monitor, Probate): Unit =
    val link: Link = Link(liaison)
    current = link

    try
      register()
      guarded(t"joined")(joined())
      var reading: Boolean = true

      while reading do liaison.receive() match
        case Liaison.Parcel(message, payload, _) => hear(link, message, payload)
        case _                                   => reading = false

    finally
      current.let: latest => if latest eq link then current = Unset
      liaison.close()

      link.all().each: request => if request.drop() then guarded(t"cancel")(cancel(request))

      guarded(t"parted")(parted())

  private def hear(link: Link, message: Counsel, payload: Optional[Data])
    ( using Monitor, Probate )
  :   Unit =

    message match
      case Counsel.Opened(session, path, kind, version, _) =>
        val text: Text = payload.lay(t"")(Counsels.text(_))
        guarded(t"opened")(opened(session, path, kind, version, text))

      case Counsel.Changed(session, path, version, edits) =>
        guarded(t"changed")(changed(session, path, version, edits))

      case Counsel.Saved(session, path, version, digest) =>
        guarded(t"saved")(saved(session, path, version, digest))

      case Counsel.Closed(session, path) =>
        guarded(t"closed")(closed(session, path))

      case configuration: Counsel.Configured =>
        guarded(t"configured")(configured(configuration))

      case asked: Counsel.Ask =>
        link.expired().each: request => request.fail(LspService.unavailable, t"expired")
        val wanted: Long = (asked.budget.toLong*4L + grace)*1000000L
        val request: Request = Request(asked, payload, link, java.lang.System.nanoTime + wanted)
        link.keep(request)

        // The service is vouched pure for the task, as it is for as long as it is served: it
        // outlives every link, and so every request.
        val service: LspService = scala.caps.unsafe.unsafeAssumePure(this)

        async:
          try service.ask(request) catch case error: Exception =>
            request.fail(LspService.crashed, error.toString.tt).unit

        ()

      case Counsel.Cancel(id) =>
        link.find(id).let: request => if request.drop() then guarded(t"cancel")(cancel(request))

      case _ =>
        // What a tool says is not said to one.
        ()

  // ── the daemon's link ────────────────────────────────────────────────────────────────────

  // Keeps `swarm`'s process linked to the hub's port for tools until the node stops or the
  // service is stopped: the port is the one the hub's advert names, and is looked for again
  // whenever a link ends or cannot be made.
  def attend(swarm: Swarm)(using Monitor, Probate, Environment): Unit =
    val identity: Optional[Peer.Identity] = safely(Peer.identity)
    val token: Optional[Text] = Peer.token
    var failures: Int = 0
    def running: Boolean = swarm.live && !halted.get

    // The hub's advert, once the hub is linked and has said what it is.
    def hub: Optional[Advert] =
      swarm.hub.let { hub => swarm.nodes().seek(_.node.key == hub.key) }.or(Unset)

    // The link of the moment is closed when the node stops, or the service: its reader
    // would otherwise wait on the hub for as long as the hub lived.
    async:
      while running do snooze(0.25*Second)
      current.let(_.liaison.close())

    def dial(port: Int): Boolean =
      val machine: Machine =
        Machine(Swarm.hubName, List(t"127.0.0.1"), port, identity.let(_.fingerprint), token, Nil)

      val made: scala.Either[Peer.Error.Reason, Boolean] =
        Peer.exchange[Data, Boolean](machine, Wire.tool, swarm.version, Liaison.codec, port):
          session =>
            Liaison.over(session).lay(false): liaison =>
              if running then converse(liaison) else liaison.close()
              true

      made.getOrElse(false)

    while running do
      val pause: Duration = hub.lay(0.5*Second): advert =>
        advert.services.seek(_.name == Counsels.service).let(_.port).lay(2.0*Second): port =>
          failures = if dial(port) then 0 else failures + 1
          Swarm.delay(failures)

      if running then snooze(pause)

  // As a service of the daemon: the link of the tool's node, once it has one.
  def serve(port: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit =
    import environments.javaBaseEnvironment
    halted.set(false)
    var node: Optional[Swarm] = Unset

    while !halted.get && node.absent do
      node = Swarm.of(tool).or(Swarm.current)
      if node.absent then snooze(0.5*Second)

    node.let(attend(_))

  def stop(): Unit =
    halted.set(true)
    current.let(_.liaison.close())
