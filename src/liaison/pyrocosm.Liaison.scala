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

// Excluded from the umbrella: `Channel` (anticipation's, of a colour), which would outrank this
// package's own, since a wildcard import beats a package member declared in another file.
import soundness.{Channel as _, *}

// One end of a link between the front of the language server, in the hub, and a tool which
// contributes to it (doc/lsp.md §3.4): the messages of `Counsel` either way, each followed by
// the payload it announces. Both ends are this, and do the same things with it.
//
// What is said is only posted, and is written by a thread of the link's own, in the order it
// was posted: so whoever has something to say (the link's reader, a request's task, a tool's
// own thread) never waits on the socket, and a thread interrupted while it is saying
// something cannot close the socket under everyone else. That thread also says, each second
// it has nothing else to say, that this end is alive, and gives the link up for lost when
// the other end has been silent too long.
//
// What is heard is read by whoever calls `receive`, one thread at a time: the link has no
// reader of its own, since what is done with a message is the caller's. An end must be read
// for as long as it is open: one which nobody reads hears nothing, the other end's beats
// included, and so gives the link up as it would one whose other end had gone.
object Liaison:
  // How often an end with nothing to say says that it is there, and how long an end which
  // hears nothing waits before it takes the link for lost, in milliseconds (§3.9).
  val interval: Long = 1000L
  val patience: Long = 3000L

  // The most that may wait to be written: whoever posts more than a link can carry waits.
  val backlog: Int = 4096

  // The codec of the links, which carry documents already written, as the bus's does: the
  // channel is given the acceptance schema, which never differs, so that it is the
  // acceptances exchanged over a link, and not that comparison, which decide what its two
  // ends can say.
  lazy val codec: Channel.Codec[Data] =
    Channel.Codec(t"pyrocosm-counsel", Tels.Axiom.acceptance, data => data, data => data)

  // What a link is made over: documents, each of which may be followed by raw bytes, both
  // ways. A `Peer` session is one; a pair of queues is another, by which a tool is tried
  // against a front which is scripted, with no hub and no editor.
  trait Carrier:
    def send(document: Data): Unit
    def send(document: Data, raw: Data): Unit
    def more(raw: Data): Unit
    def receive(): Frame
    def close(): Unit

  enum Frame:
    case Document(data: Data)
    case Raw(data: Data)
    case Closed

  // What is heard: a message, the payload which followed it if it announced one, and the
  // second raw frame after that if it announced that too.
  case class Parcel
    ( message: Counsel, payload: Optional[Data] = Unset, bulk: Optional[Data] = Unset )

  // What waits to be written: something to say, or the word that nothing more will be.
  private enum Post:
    case Say(message: Counsel, payload: Optional[Data], bulk: Optional[Data])
    case Last

  private class Wired(session: Peer.Session[Data]) extends Carrier:
    def send(document: Data): Unit = session.send(document)
    def send(document: Data, raw: Data): Unit = session.send(document, raw)
    def more(raw: Data): Unit = session.sendRaw(raw)
    def close(): Unit = safely(session.close()).unit

    def receive(): Frame =
      var frame: Optional[Frame] = Unset

      while frame.absent do
        frame =
          try session.receive() match
            case Channel.Frame.Message(document) => Frame.Document(document)
            case Channel.Frame.Raw(data)         => Frame.Raw(data)
            case Channel.Frame.Closed            => Frame.Closed
            case _                               => Unset
          catch case _: Exception => Frame.Closed

      frame.or(Frame.Closed)

  // One end of a pair of queues. Closing either end closes both: each is left the word that
  // the link has closed, which is read again by every `receive` after it.
  private class Piped
    ( incoming: juc.LinkedBlockingQueue[Frame], outgoing: juc.LinkedBlockingQueue[Frame] )
  extends Carrier:

    private val shut: juca.AtomicBoolean = juca.AtomicBoolean(false)

    def send(document: Data): Unit = if !shut.get then outgoing.put(Frame.Document(document))

    def send(document: Data, raw: Data): Unit =
      if !shut.get then
        outgoing.put(Frame.Document(document))
        outgoing.put(Frame.Raw(raw))

    def more(raw: Data): Unit = if !shut.get then outgoing.put(Frame.Raw(raw))

    def receive(): Frame =
      val frame: Frame = incoming.take().nn

      if frame == Frame.Closed then
        shut.set(true)
        incoming.put(Frame.Closed)

      frame

    def close(): Unit =
      if !shut.getAndSet(true) then
        outgoing.put(Frame.Closed)
        incoming.put(Frame.Closed)

  // A link over a session of `Peer`'s, once each end has said what it can read: absent, and
  // the session closed, if the other end said nothing this build understands, or accepts no
  // form of the channel this build can write.
  def over(session: Peer.Session[Data]): Optional[Liaison] = make(Wired(session))

  def make(carrier: Carrier, patience: Long = patience): Optional[Liaison] =
    if safely(carrier.send(Counsels.offer)).absent then refuse(carrier)
    else admit(carrier, patience)

  // The two ends of a link within one process, over nothing but memory. Each end's
  // acceptance is exchanged, and every message written and read, as over a socket.
  def pair(patience: Long = patience): (Liaison, Liaison) =
    val one: juc.LinkedBlockingQueue[Frame] = juc.LinkedBlockingQueue()
    val other: juc.LinkedBlockingQueue[Frame] = juc.LinkedBlockingQueue()
    val near: Carrier = Piped(one, other)
    val far: Carrier = Piped(other, one)
    near.send(Counsels.offer)
    far.send(Counsels.offer)

    def end(carrier: Carrier): Liaison =
      admit(carrier, patience).or(panic(m"a link in memory could not be made"))

    (end(near), end(far))

  private def admit(carrier: Carrier, patience: Long): Optional[Liaison] =
    carrier.receive() match
      case Frame.Document(data) =>
        Counsels.offered(data).lay(refuse(carrier)): theirs =>
          val readable: Boolean = Counsels.write(Counsel.Beat(0L), theirs).present
          if readable then Liaison(carrier, theirs, patience) else refuse(carrier)

      case _ =>
        refuse(carrier)

  private def refuse(carrier: Carrier): Optional[Liaison] =
    safely(carrier.close())
    Unset

class Liaison private[pyrocosm]
  ( carrier: Liaison.Carrier, theirs: Tel.Acceptance, patience: Long ):

  import Liaison.{Frame, Parcel, Post}

  private val queue: juc.LinkedBlockingQueue[Post] = juc.LinkedBlockingQueue(Liaison.backlog)
  private val live: juca.AtomicBoolean = juca.AtomicBoolean(true)
  private val heard: juca.AtomicLong = juca.AtomicLong(java.lang.System.nanoTime)
  private val dropped: juca.AtomicLong = juca.AtomicLong(0L)

  private val writer: Thread = Thread(new Runnable:
    def run(): Unit =
      while live.get do
        queue.poll(Liaison.interval, juc.TimeUnit.MILLISECONDS) match
          case Post.Say(message, payload, bulk) => write(message, payload, bulk)
          case Post.Last                        => live.set(false)
          case _                                => write(Counsel.Beat(clock()), Unset, Unset)

        if live.get && silence > patience then close())

  writer.setDaemon(true)
  writer.setName("pyrocosm-counsel")
  writer.start()

  private def clock(): Long = java.lang.System.currentTimeMillis

  // Written as the other end said it can read it. A message it cannot read is not said, and
  // is counted; a link which cannot be written to is closed.
  private def write(message: Counsel, payload: Optional[Data], bulk: Optional[Data]): Unit =
    Counsels.write(message, theirs).lay(dropped.incrementAndGet().unit): document =>
      val written: Optional[Unit] = safely:
        payload.lay(carrier.send(document))(carrier.send(document, _))
        bulk.let(carrier.more(_))
        ()

      if written.absent then close()

  // Whether the link is still open, how long it is since anything was heard on it, in
  // milliseconds, and how many messages were not said or not understood.
  def open: Boolean = live.get
  def silence: Long = (java.lang.System.nanoTime - heard.get)/1000000L
  def unsaid: Long = dropped.get

  // Says `message`, with the payload it bears if it bears one, and the second raw frame
  // after it if it bears that: the message is made to announce the length of each. False if
  // the link has closed, and nothing was said.
  def post(message: Counsel, payload: Optional[Data] = Unset, bulk: Optional[Data] = Unset)
  :   Boolean =

    // Only a message which can announce a payload, or a second frame, bears one.
    val bears: Boolean = Counsels.sized(message, 0) != Counsels.sized(message, Unset)
    val bulky: Boolean = Counsels.bulked(message, 0) != Counsels.bulked(message, Unset)
    val bearing: Optional[Data] = if bears then payload else Unset
    val heavy: Optional[Data] = if bulky then bulk else Unset
    val sized: Counsel = Counsels.sized(message, bearing.let(_.length))
    val post: Post = Post.Say(Counsels.bulked(sized, heavy.let(_.length)), bearing, heavy)
    var posted: Boolean = false

    while live.get && !posted do
      posted = try queue.offer(post, 100L, juc.TimeUnit.MILLISECONDS) catch
        case _: InterruptedException =>
          Thread.currentThread.nn.interrupt()
          live.get && queue.offer(post)

    posted

  // The next message heard, with its payload, once it has come: absent when the link has
  // closed. A beat is heard here and not passed on, and so is whatever cannot be read.
  def receive(): Optional[Parcel] =
    var parcel: Optional[Parcel] = Unset
    var reading: Boolean = true

    while reading do carrier.receive() match
      case Frame.Document(data) =>
        heard.set(java.lang.System.nanoTime)

        Counsels.read(data) match
          case _: Counsel.Beat =>
            ()

          case message: Counsel =>
            // Each frame a message announces must follow it, or the link is of no use.
            def raw(announced: Optional[Int]): Optional[Data] = announced.let: _ =>
              carrier.receive() match
                case Frame.Raw(data) => data

                case _ =>
                  close()
                  Unset

            val payload: Optional[Data] = raw(Counsels.size(message))
            val bulk: Optional[Data] = if open then raw(Counsels.bulk(message)) else Unset
            if open then parcel = Parcel(message, payload, bulk)
            reading = false

          case _ =>
            dropped.incrementAndGet()

      case Frame.Raw(_) =>
        // The payload of a message which could not be read.
        heard.set(java.lang.System.nanoTime)

      case Frame.Closed =>
        close()
        reading = false

    parcel

  // Closes the link, at both ends: whoever is reading it, at either, reads that it has.
  def close(): Unit =
    if live.getAndSet(false) then
      queue.clear()
      queue.offer(Post.Last)
      safely(carrier.close())
      ()
