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
import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import soundness.{Channel as _, Service as _, *}

// The hub's door for editors (doc/lsp.md §3.2). An editor starts `<tool> lsp` and speaks to
// its standard streams, which Ethereal carries to the tool's daemon; the daemon connects
// here, over loopback and as a leaf does, and copies bytes each way as the session's raw
// frames (`bridge`). Here each connection is an editor: its frames are the two streams the
// language server is served over (`Editors.attend`), on the task the listener gives it.
//
// The port is the one the hub's advert names as `lsp`, for as long as it is served.
//
// A second door, `retire`, is for a daemon whose Pyrocosm is newer than the hub's
// (`Succession`): whoever connects to it is told whether the hub retires, which it does
// only while it attends no editor, and having said so it attends no more and ends.
object Editorway:
  val service: Text = t"lsp"
  val retirement: Text = t"retire"

  // What the door for retiring says: that the hub is retiring, or that it has editors.
  val retiring: Text = t"retiring"
  val attending: Text = t"attending"

  // How long a daemon waits for a hub to name its door for retiring, in tenths of a second;
  // and how long for a hub which said it is retiring to be gone, in milliseconds.
  val asks: Int = 30
  val leaving: Long = 10000L

  // Who a door attends, and whether it has closed for good: one decision at a time, so
  // that a door which retires has nobody, and one which has somebody does not retire.
  final class Attendance[visitor]:
    private val attended: juc.ConcurrentHashMap[visitor, Text] = juc.ConcurrentHashMap()
    private val closed: juca.AtomicBoolean = juca.AtomicBoolean(false)

    def admit(visitor: visitor): Boolean = synchronized:
      if closed.get then false else
        attended.put(visitor, t"")
        true

    def leave(visitor: visitor): Unit = attended.remove(visitor).unit

    // Closes the door for good, if nobody is attended; whether it has.
    def retire(): Boolean = synchronized:
      if attended.isEmpty then closed.set(true)
      closed.get

    def retired: Boolean = closed.get
    def size: Int = attended.size

    def each(action: visitor => Unit): Unit =
      attended.keySet.nn.forEach: visitor => action(visitor.nn)

  // How long a daemon waits for a hub which names the door, in tenths of a second.
  val waits: Int = 100

  // The most of an editor's bytes carried in one frame.
  val frame: Int = 65536

  // The codec of a connection, which carries no documents: every frame is raw.
  lazy val codec: Channel.Codec[Data] =
    Channel.Codec(t"pyrocosm-lsp", Tels.Axiom.acceptance, data => data, data => data)

  // What the other end wrote, as a stream of its raw frames, which ends when the session
  // does.
  final class Inbound(session: Peer.Session[Data]) extends ji.InputStream:
    private var held: scala.Array[Byte] = new scala.Array[Byte](0)
    private var next: Int = 0
    private var ended: Boolean = false

    private def filled(): Boolean =
      while !ended && next >= held.length do
        try session.receive() match
          case Channel.Frame.Raw(data) =>
            held = Array.unsafeJvm(data)
            next = 0

          case Channel.Frame.Closed =>
            ended = true

          case _ =>
            ()
        catch case _: Exception => ended = true

      !ended

    override def read(): Int =
      if !filled() then -1 else
        val byte: Int = held(next) & 0xff
        next += 1
        byte

    override def read(target: scala.Array[Byte] | Null, offset: Int, length: Int): Int =
      if length == 0 then 0 else if !filled() then -1 else
        val count: Int = length.min(held.length - next)
        java.lang.System.arraycopy(held, next, target.nn, offset, count)
        next += count
        count

    override def close(): Unit = ended = true

  // What is written to the other end: kept until it is flushed, and then one raw frame.
  // What cannot be sent is lost, as it is to a stream nobody reads.
  final class Outbound(session: Peer.Session[Data]) extends ji.OutputStream:
    private val pending: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()

    override def write(byte: Int): Unit = synchronized(pending.write(byte))

    override def write(source: scala.Array[Byte] | Null, offset: Int, length: Int): Unit =
      synchronized(pending.write(source.nn, offset, length))

    override def flush(): Unit = synchronized:
      if pending.size > 0 then
        val bytes: scala.Array[Byte] = pending.toByteArray.nn
        pending.reset()
        try session.sendRaw(Array.unsafeFrozen(bytes)) catch case _: Exception => ()

    override def close(): Unit = flush()

  // The port of a door which the hub `swarm` is linked to names in its advert.
  private def door(swarm: Swarm, name: Text): Optional[Int] =
    val advert: Optional[Advert] =
      swarm.hub.let { hub => swarm.nodes().seek(_.node.key == hub.key) }.or(Unset)

    advert.let(_.services.seek(_.name == name)).let(_.port)

  // In a tool's daemon: asks the hub `swarm` is linked to, which is the process `pid`, to
  // retire. Whether it said that it is retiring: not if it has editors, and not if it names
  // no door to be asked at, as a hub from before there was one does not. `before` is done
  // once there is a door, before anything is asked at it.
  def retire(swarm: Swarm, pid: Long, before: () => Unit)(using Monitor, Probate, Environment)
  :   Boolean =

    def asked: Optional[Int] =
      if swarm.hub.lay(false)(_.pid == pid) then door(swarm, retirement) else Unset

    var found: Optional[Int] = asked
    var waited: Int = 0

    while found.absent && waited < asks && swarm.live do
      snooze(0.1*Second)
      waited += 1
      found = asked

    found.lay(false): port =>
      before()

      val machine: Machine =
        Machine
          ( Swarm.hubName, List(t"127.0.0.1"), port, safely(Peer.identity).let(_.fingerprint),
            Peer.token, Nil )

      val made: scala.Either[Peer.Error.Reason, Boolean] =
        Peer.exchange[Data, Boolean](machine, Wire.tool, swarm.version, codec, port): session =>
          val agreed: Boolean = session.receive() match
            case Channel.Frame.Raw(data) => String(Array.unsafeJvm(data), "UTF-8").tt == retiring
            case _                       => false

          safely(session.close())
          agreed

      made.getOrElse(false)

  // In a tool's daemon: carries an editor's bytes, read from `input`, to the door of the hub
  // `swarm` is linked to, and what the hub writes back to `output`, until either end closes.
  // False if no hub named a door in time, or the door could not be reached.
  def bridge(swarm: Swarm, input: ji.InputStream, output: ji.OutputStream)
    ( using Monitor, Probate, Environment )
  :   Boolean =

    val identity: Optional[Peer.Identity] = safely(Peer.identity)
    val token: Optional[Text] = Peer.token
    var found: Optional[Int] = door(swarm, service)
    var waited: Int = 0

    while found.absent && waited < waits && swarm.live do
      snooze(0.1*Second)
      waited += 1
      found = door(swarm, service)

    found.lay(false): port =>
      val machine: Machine =
        Machine(Swarm.hubName, List(t"127.0.0.1"), port, identity.let(_.fingerprint), token, Nil)

      val made: scala.Either[Peer.Error.Reason, Boolean] =
        Peer.exchange[Data, Boolean](machine, Wire.tool, swarm.version, codec, port): session =>
          carry(session, input, output)
          true

      made.getOrElse(false)

  // What `<tool> lsp` does, in the tool's daemon: the invocation's standard streams are the
  // editor's, and are carried to the hub its node is linked to; which, if it is of an older
  // Pyrocosm than the daemon's, first gives way to one of the daemon's (`Succession`).
  def launch(tool: Text)
    ( using stdio: Stdio, monitor: Monitor, probate: Probate, environment: Environment )
  :   Boolean =

    Swarm.of(tool).or(Swarm.current).lay(false): swarm =>
      pyrocosm.succeed(swarm)
      bridge(swarm, stdio.in, stdio.out)

  // The editor's bytes go up on a thread of their own, since reading them waits on the
  // editor; the hub's come down on this one.
  private def carry(session: Peer.Session[Data], input: ji.InputStream, output: ji.OutputStream)
  :   Unit =

    val upward: Thread = Thread(new Runnable:
      def run(): Unit =
        val buffer: scala.Array[Byte] = new scala.Array[Byte](frame)
        var reading: Boolean = true

        while reading do
          val count: Int = try input.read(buffer) catch case _: Exception => -1

          if count < 0 then reading = false else if count > 0 then
            val bytes: Data = Array.unsafeFrozen(java.util.Arrays.copyOf(buffer, count).nn)
            try session.sendRaw(bytes) catch case _: Exception => reading = false

        safely(session.close()).unit)

    upward.setDaemon(true)
    upward.start()
    var writing: Boolean = true

    while writing do
      try session.receive() match
        case Channel.Frame.Raw(data) =>
          output.write(Array.unsafeJvm(data))
          output.flush()

        case Channel.Frame.Closed =>
          writing = false

        case _ =>
          ()
      catch case _: Exception => writing = false

    safely(session.close()).unit

class Editorway(hub: Hub, front: Front)
  ( using monitor: Monitor, probate: Probate, environment: Environment ):

  private val stopping: juca.AtomicBoolean = juca.AtomicBoolean(false)
  private val sessions: Editorway.Attendance[Peer.Session[Data]] = Editorway.Attendance()

  @volatile
  private var listener: Optional[Peer.Listener[Data]] = Unset

  @volatile
  private var retirer: Optional[Peer.Listener[Data]] = Unset

  // Listens on an unused port, in the background, which the hub's advert names as `name`
  // for as long as it is served; a port which stops being served is replaced.
  private def door
    ( name: Text, token: Text, identity: Peer.Identity, keep: Peer.Listener[Data] => Unit )
    ( attend: Peer.Session[Data] => Unit )
  :   Unit =

    async:
      while !stopping.get do
        val port: Int = Port[Tcp]().number
        val gate: () => Optional[Text] = () => Unset

        val listening: Peer.Listener[Data] =
          Peer.Listener[Data]
            ( Wire.tool, hub.version, Editorway.codec, token, identity, Nil, gate ):
            session => attend(session)

        keep(listening)
        hub.offer(Service(name, port))
        listening.serve(port)
        hub.withdraw(name)
        if !stopping.get then snooze(1.0*Second)

    ()

  // Listens for editors, and for whoever would have the hub retire.
  def serve(): Unit =
    (safely(Peer.identity), Peer.token) match
      case (identity: Peer.Identity, token: Text) =>
        door(Editorway.service, token, identity, listener = _)(attend(_))
        door(Editorway.retirement, token, identity, retirer = _)(retire(_))

      case _ =>
        ()

  // Serves one editor over a connection, until it leaves or the connection ends. A hub
  // which is retiring serves none.
  def attend(session: Peer.Session[Data]): Unit =
    if !sessions.admit(session) then safely(session.close()).unit else
      try
        Editors.attend
          ( front, Editorway.Inbound(session), Editorway.Outbound(session), hub.version )
      finally
        sessions.leave(session)
        safely(session.close()).unit

  // Tells whoever asked whether the hub retires, which it does if it attends no editor.
  private def retire(session: Peer.Session[Data]): Unit =
    val answer: Text = if sessions.retire() then Editorway.retiring else Editorway.attending

    try session.sendRaw(Array.unsafeFrozen(answer.s.getBytes("UTF-8").nn))
    catch case _: Exception => ()

    safely(session.close()).unit

  // How many editors are being served.
  def attended: Int = sessions.size

  // Whether the hub has said that it retires: it is then to end.
  def retired: Boolean = sessions.retired

  // Stops listening, and hangs up on every editor.
  def stop(): Unit =
    stopping.set(true)
    listener.let(_.stop())
    retirer.let(_.stop())
    sessions.each: session => safely(session.close()).unit
