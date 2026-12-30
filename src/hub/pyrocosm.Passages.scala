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

// Excluded from the umbrella: `Channel` (anticipation's, of a colour) and `Service` (urticose's),
// which would outrank this package's own, since a wildcard import beats a package member
// declared in another file.
import soundness.{Channel as _, Service as _, *}

import codepages.utf8Codepage

// The passages between the machine's hub and its tools' daemons, by which the hub — the
// machine's one HTTP server — answers for every tool (`Passage`). The hub's end is a
// `Passageway`: it listens, on a port its advert names, for each daemon's link, knows what each
// has mounted, and asks. A daemon's end is `Passages.attend`: it keeps a link to the hub's
// passage port for as long as the daemon lives, says what the process has mounted
// (`Presence#mounts`), and has each mount answer what it is asked.
object Passages:
  // How long the hub waits for a tool's answer, and for a socket to be admitted.
  val patience: Duration = 300.0*Second
  val admission: Duration = 5.0*Second

  // How long the hub waits for the passage of a tool which has said it has something mounted.
  val arrival: Duration = 3.0*Second

  private val plain: List[(Text, Text)] = List((t"content-type", t"text/plain; charset=utf-8"))
  private val missing: Mount.Response = Mount.Response(404, plain, t"Not found".in[Data])
  private val failed: Mount.Response = Mount.Response(500, plain, t"Failed".in[Data])

  // What one end sends down a link, written by a thread of its own, in the order it was posted.
  // Whoever has something to say — a tab's pump, a request's task, the link's own reader — only
  // posts it: a thread which is interrupted while it writes to a socket closes the socket, and
  // a tab's pump is interrupted when its tab goes, which must not take the link, and every
  // other tab and request on it, with it. A message which bears a body is followed by it.
  // What a queue here holds: something to pass on, or the word that nothing more will come.
  // An absent value is `null`, which a queue does not hold.
  private enum Parcel:
    case Post(message: Passage, body: Optional[Data])
    case Heard(text: Text)
    case Last

  private[pyrocosm] class Outbox(session: Peer.Session[Passage]):
    private val queue: juc.LinkedBlockingQueue[Parcel] = juc.LinkedBlockingQueue(4096)

    private val thread: Thread = Thread(new Runnable:
      def run(): Unit =
        var writing: Boolean = true

        while writing do queue.take().nn match
          case Parcel.Post(message, body) =>
            val written: Optional[Unit] = safely:
              body.lay(session.send(message)) { data => session.send(message, data) }

            if written.absent then writing = false

          case _ =>
            writing = false)

    thread.setDaemon(true)
    thread.start()

    def post(message: Passage, body: Optional[Data] = Unset): Unit =
      queue.put(Parcel.Post(message, body))

    def close(): Unit = queue.offer(Parcel.Last)

  // What follows a message which bears a body: its bytes, as the next frame.
  private[pyrocosm] def body(session: Peer.Session[Passage]): Optional[Data] =
    session.receive() match
      case Channel.Frame.Raw(data) => data
      case _                       => Unset

  // ── a daemon's end ───────────────────────────────────────────────────────────────────────

  // Keeps `swarm`'s process linked to the hub's passage port, in the background, for as long
  // as the node lives. A hub which names no such port is one of an earlier build, which
  // reaches a front-end by its own port: the presence is told (`Presence#direct`), and
  // whatever is mounted serves on a port as well. So is a hub which refuses the link.
  def attend(swarm: Swarm, presence: Presence = Presence.shared)
    ( using Monitor, Probate, Environment )
  :   Unit =

    if attended.putIfAbsent(swarm.node.key, true) == null then async(keep(swarm, presence))
    ()

  // The nodes of this process whose passage is being kept: a daemon asks at every invocation.
  private val attended: juc.ConcurrentHashMap[Text, Boolean] = juc.ConcurrentHashMap()

  private def keep(swarm: Swarm, presence: Presence)(using Monitor, Probate, Environment): Unit =
    val identity: Optional[Peer.Identity] = safely(Peer.identity)
    val token: Optional[Text] = Peer.token
    var failures: Int = 0

    // The hub's advert, once the hub is linked and has said what it is.
    def hub: Optional[Advert] =
      swarm.hub.let { hub => swarm.nodes().seek(_.node.key == hub.key) }.or(Unset)

    // The link of the moment, which the node's stopping closes: its reader would otherwise
    // wait on the hub for ever.
    @volatile var current: Optional[Peer.Session[Passage]] = Unset

    async:
      while swarm.live do snooze(0.5*Second)
      current.let: session => safely(session.close())

    def dial(port: Int): Boolean =
      val machine: Machine =
        Machine(Swarm.hubName, List(t"127.0.0.1"), port, identity.let(_.fingerprint), token, Nil)

      Peer.exchange[Passage, Unit](machine, Wire.tool, swarm.version, Passage.codec, port):
        session =>
          current = session
          try if swarm.live then answer(session, swarm.node.tool, presence)
          finally current = Unset

      . isRight

    while swarm.live do
      val pause: Duration = hub.lay(0.5*Second): advert =>
        advert.services.seek(_.name == Passage.service).let(_.port).lay(2.0*Second): port =>
          failures = if dial(port) then 0 else failures + 1
          Swarm.delay(failures)

      // No passage where the hub names none, or will not have this one.
      val passable: Boolean = hub.lay(true)(_.services.exists(_.name == Passage.service))
      if !passable || failures >= 3 then presence.direct() = true

      if swarm.live then snooze(pause)

    attended.remove(swarm.node.key)

  // One link to the hub: what is mounted is said, and said again as it changes; then each
  // request is answered by the mount it names, on a task of its own, and each socket's
  // messages are passed to its listener in the order they came.
  private def answer(session: Peer.Session[Passage], tool: Text, presence: Presence)
    ( using Monitor, Probate )
  :   Unit =

    val listeners: juc.ConcurrentHashMap[Long, Hearer] = juc.ConcurrentHashMap()
    val outbox: Outbox = Outbox(session)
    val announce: () => Unit = () => outbox.post(Passage.Mounted(tool, presence.mounts()))

    presence.mounts.bindWake(announce)
    announce()

    try
      var reading: Boolean = true

      while reading do session.receive() match
        case Channel.Frame.Message(Passage.Asked(id, name, method, target, fields)) =>
          val whole: Boolean = body(session).lay(false): data =>
            val request: Mount.Request =
              Mount.Request(method, target, Passage.headers(fields), data)

            async:
              val response: Mount.Response =
                presence.mounted(name).lay(missing): mount =>
                  safely(mount.answer(request)).or(failed)

              outbox.post
                ( Passage.Answered(id, response.status, Passage.fields(response.headers)),
                  response.body )

            true

          if !whole then reading = false

        case Channel.Frame.Message(Passage.Opened(id, name, target, fields)) =>
          val request: Mount.Request =
            Mount.Request(t"GET", target, Passage.headers(fields), Data())

          val socket: Mount.Socket = new Mount.Socket:
            def send(text: Text): Unit = outbox.post(Passage.Said(id, text))
            def close(): Unit = outbox.post(Passage.Shut(id))

          // Only a mount which has sockets is asked; any other refuses by having none.
          val opened: Optional[Mount.Listener] = presence.mounted(name) match
            case mount: Mount.Socketed => safely(mount.open(request, socket)).or(Unset)
            case _                     => Unset

          opened match
            case listener: Mount.Listener =>
              listeners.put(id, Hearer(listener))
              outbox.post(Passage.Admitted(id))

            case _ =>
              outbox.post(Passage.Refused(id))

        case Channel.Frame.Message(Passage.Said(id, text)) =>
          Optional(listeners.get(id)).let(_.hear(text))

        case Channel.Frame.Message(Passage.Shut(id)) =>
          Optional(listeners.remove(id)).let(_.end())

        case Channel.Frame.Closed =>
          reading = false

        case _ =>
          ()

    finally
      presence.mounts.unbindWake(announce)
      outbox.close()
      listeners.values.nn.forEach: hearer => hearer.nn.end()
      listeners.clear()

  // A socket's listener, heard on a thread of its own, so that what one tab's message sets
  // going delays neither the link nor another tab; its messages are still heard in order.
  private class Hearer(listener: Mount.Listener):
    private val queue: juc.LinkedBlockingQueue[Parcel] = juc.LinkedBlockingQueue()

    private val thread: Thread = Thread(new Runnable:
      def run(): Unit =
        var hearing: Boolean = true

        while hearing do queue.take().nn match
          case Parcel.Heard(text) => safely(listener.receive(text))
          case _                  => hearing = false

        safely(listener.closed()))

    thread.setDaemon(true)
    thread.start()

    def hear(text: Text): Unit = queue.put(Parcel.Heard(text))
    def end(): Unit = queue.put(Parcel.Last)

// The hub's end of the passages: see `Passages`.
class Passageway(hub: Hub)(using monitor: Monitor, probate: Probate, environment: Environment):
  private val counter: juca.AtomicLong = juca.AtomicLong(0L)
  private val links: juc.ConcurrentHashMap[Text, Link] = juc.ConcurrentHashMap()
  private val stopping: juca.AtomicBoolean = juca.AtomicBoolean(false)

  @volatile
  private var listener: Optional[Peer.Listener[Passage]] = Unset

  // One daemon's link: what it has mounted, the answers awaited of it, and the browsers'
  // sockets it has been asked to open.
  private class Link(val session: Peer.Session[Passage]):
    val outbox: Passages.Outbox = Passages.Outbox(session)

    @volatile
    var names: List[Text] = Nil

    val answers: juc.ConcurrentHashMap[Long, Promise[Optional[Mount.Response]]] =
      juc.ConcurrentHashMap()

    val admissions: juc.ConcurrentHashMap[Long, Promise[Boolean]] = juc.ConcurrentHashMap()
    val sockets: juc.ConcurrentHashMap[Long, Mount.Socket] = juc.ConcurrentHashMap()

    // The link has ended: nothing awaited of it will come, and its browsers are let go.
    def end(): Unit =
      outbox.close()
      answers.values.nn.forEach: promise => promise.nn.offer(Unset)
      admissions.values.nn.forEach: promise => promise.nn.offer(false)
      sockets.values.nn.forEach: socket => safely(socket.nn.close())
      answers.clear()
      admissions.clear()
      sockets.clear()

  // Listens for the daemons' links on an unused port, in the background, which the hub's
  // advert names for as long as it is served; a port which stops being served is replaced.
  def serve(): Unit =
    (safely(Peer.identity), Peer.token) match
      case (identity: Peer.Identity, token: Text) =>
        async:
          while !stopping.get do
            val port: Int = Port[Tcp]().number
            val gate: () => Optional[Text] = () => Unset

            val listening: Peer.Listener[Passage] =
              Peer.Listener[Passage]
                ( Wire.tool, hub.version, Passage.codec, token, identity, Nil, gate ):
                session => attend(session)

            listener = listening
            hub.offer(Service(Passage.service, port))
            listening.serve(port)
            hub.withdraw(Passage.service)
            if !stopping.get then snooze(1.0*Second)

        ()

      case _ =>
        ()

  // Stops listening, and hangs up on every daemon linked.
  def stop(): Unit =
    stopping.set(true)
    listener.let(_.stop())
    links.values.nn.forEach: link => safely(link.nn.session.close())

  // One daemon's link, read until it ends.
  private def attend(session: Peer.Session[Passage]): Unit =
    val link: Link = Link(session)
    var tool: Optional[Text] = Unset

    try
      var reading: Boolean = true

      while reading do session.receive() match
        case Channel.Frame.Message(Passage.Mounted(name, names)) =>
          link.names = names
          tool = name
          Optional(links.put(name, link)).let: before => if before ne link then before.end()

        case Channel.Frame.Message(Passage.Answered(id, status, fields)) =>
          val whole: Boolean = Passages.body(session).lay(false): data =>
            Optional(link.answers.remove(id)).let:
              _.offer(Mount.Response(status, Passage.headers(fields), data))

            true

          if !whole then reading = false

        case Channel.Frame.Message(Passage.Admitted(id)) =>
          Optional(link.admissions.remove(id)).let(_.offer(true))

        case Channel.Frame.Message(Passage.Refused(id)) =>
          Optional(link.admissions.remove(id)).let(_.offer(false))

        case Channel.Frame.Message(Passage.Said(id, text)) =>
          Optional(link.sockets.get(id)).let: socket => safely(socket.send(text))

        case Channel.Frame.Message(Passage.Shut(id)) =>
          Optional(link.sockets.remove(id)).let: socket => safely(socket.close())

        case Channel.Frame.Closed =>
          reading = false

        case _ =>
          ()

    finally
      tool.let: name => links.remove(name, link)
      link.end()

  private def link(tool: Text, name: Text): Optional[Link] =
    Optional(links.get(tool)).let: link => if link.names.has(name) then link else Unset

  // Whether the daemon of `tool` is linked, and has this mounted.
  def mounted(tool: Text, name: Text): Boolean = link(tool, name).present

  // Whether it has, waiting a little where the tool's node says so and its passage does not
  // yet: a daemon which has just started tells the swarm what it serves before its passage is
  // made, and is asked for it at once by whoever read the address it printed.
  def arrived(tool: Text, name: Text)(using Monitor): Boolean =
    def advertised: Boolean = hub.nodes().exists: advert =>
      advert.node.tool == tool && advert.node.shares(hub.node) &&
        advert.services.exists { service => service.name == name && service.port == 0 }

    def wait(attempts: Int): Boolean =
      if mounted(tool, name) then true
      else if attempts == 0 || !advertised then false
      else
        snooze(0.05*Second)
        wait(attempts - 1)

    wait((Passages.arrival/(0.05*Second)).toInt)

  // The tools whose daemons are linked, each with what it has mounted.
  def tools: List[(Text, List[Text])] =
    val found: scala.collection.mutable.ListBuffer[(Text, List[Text])] =
      scala.collection.mutable.ListBuffer()

    links.forEach: (tool, link) => found += ((tool.nn, link.nn.names))
    List(found.toList*)

  // A request, asked of `tool`'s mount, and its answer; nothing if the tool is not linked, has
  // no such mount, or does not answer.
  def ask(tool: Text, name: Text, request: Mount.Request): Optional[Mount.Response] =
    link(tool, name).let: link =>
      val id: Long = counter.incrementAndGet()
      val answer: Promise[Optional[Mount.Response]] = Promise()
      link.answers.put(id, answer)

      link.outbox.post
        ( Passage.Asked(id, name, request.method, request.target, Passage.fields(request.headers)),
          request.body )

      try safely(answer.await(Passages.patience)).or(Unset)
      finally link.answers.remove(id)

  // A browser's socket, opened at `tool`'s mount: what the browser's messages and its going
  // are told to, once the tool has admitted it; nothing if it refuses. What the tool says to
  // the browser goes to `socket`.
  def open(tool: Text, name: Text, request: Mount.Request, socket: Mount.Socket)
  :   Optional[Mount.Listener] =

    link(tool, name).let: link =>
      val id: Long = counter.incrementAndGet()
      val admitted: Promise[Boolean] = Promise()
      link.admissions.put(id, admitted)
      link.sockets.put(id, socket)

      link.outbox.post
        ( Passage.Opened(id, name, request.target, Passage.fields(request.headers)) )

      val accepted: Boolean =
        try safely(admitted.await(Passages.admission)).or(false)
        finally link.admissions.remove(id)

      if !accepted then
        link.sockets.remove(id)
        Unset
      else
        new Mount.Listener:
          def receive(text: Text): Unit = link.outbox.post(Passage.Said(id, text))

          def closed(): Unit =
            link.sockets.remove(id)
            link.outbox.post(Passage.Shut(id))
