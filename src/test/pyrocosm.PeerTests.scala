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

import soundness.{Channel as _, Service as _, *}

import dysasymptotics.linearSize
import probates.cancelProbate
import proscenium.List
import strategies.throwUnsafely
import threads.platformThreads

import Fixtures.subdirectory

// What two daemons of one tool say to each other in these tests: the supply of blobs every
// such tool has, and one message of the tool's own.
enum Parcel derives Discernible:
  case Need(digests: List[Text])
  case Blob(digest: Text, offset: Int, last: Boolean)
  case Start
  case Said(text: Text)

// What every tool's listener for other machines is made with, and the jars its blobs travel
// as: each tool's call to these is a line, so the behaviour is fixed here.
object PeerTests extends Suite(m"Pyrocosm peer service tests"):
  private lazy val codec: Channel.Codec[Parcel] =
    import Channel.derivation.throwing
    val schema: Tels = Tels.tels[Parcel](t"parcel")

    Channel.Codec
      ( t"parcel",
        schema,
        { message => Channel.encode(message, schema) },
        { data => Channel.decode[Parcel](data) } )

  private def ascii(text: Text): Data = Array.unsafeFrozen(text.s.getBytes("US-ASCII").nn)

  // The two ends of one connection, as sessions, with nothing of a network between them.
  private def sessions(): (Peer.Session[Parcel], Peer.Session[Parcel]) =
    val (left, right) = Duplex.pair()
    val info: Peer.Info = Peer.Info(t"parcel", t"1.0", Machine.Identity.local, Nil)
    (Peer.Session(Channel(codec, left), info), Peer.Session(Channel(codec, right), info))

  private val Taking: Tool.PortSetting =
    Tool.port(t"parcelPort", 1, t"the port parcels are taken on")

  private val Secret: Setting of Text =
    Setting[Text](t"parcelToken", t"the token a caller presents")

  // What the listener showed, over loopback.
  private case class Listened
    ( said:       Optional[Text],
      welcomed:   List[Text],
      refused:    Optional[Text],
      unpinned:   Optional[Text],
      hooks:      (Int, Int),
      stopped:    Boolean )

  def run(): Unit =
    suite(m"Packing"):
      val files: List[(Text, Data)] =
        List(t"b/Two.class" -> ascii(t"two"), t"a/One.class" -> ascii(t"one"), t"top" -> ascii(t""))

      test(m"the same files are the same jar in whatever order they are given"):
        Blobs.digest(Blobs.pack(files)) == Blobs.digest(Blobs.pack(files.reverse))

      . assert(_ == true)

      test(m"a jar's entries are in the order of their names"):
        unsafely(Zipfile.read(Blobs.pack(files.reverse))).entries.map: entry =>
          entry.ref.encode.s.stripPrefix("/").tt

      . assert(_ == List(t"a/One.class", t"b/Two.class", t"top"))

      test(m"of two files of one name the later is kept"):
        val twice: Data = Blobs.pack(List(t"a" -> ascii(t"first"), t"a" -> ascii(t"second")))
        Blobs.digest(twice) == Blobs.digest(Blobs.pack(List(t"a" -> ascii(t"second"))))

      . assert(_ == true)

      Filing.temporary: scratch =>
        // Each test here is a `check`, which runs inline, while the scratch directory is there.
        val root: Text = subdirectory(scratch, t"packing")
        def path(relative: Text): Path on Linux = unsafely(t"$root/$relative".as[Path on Linux])
        def read(relative: Text): Optional[Text] = Filing.text(path(relative))

        test(m"a directory's bundle is the jar its files pack to"):
          Filing.replace(path(t"classes/a/One.class"), ascii(t"one"))
          Filing.replace(path(t"classes/b/Two.class"), ascii(t"two"))
          Filing.replace(path(t"classes/top"), ascii(t""))
          Blobs.digest(unsafely(Blobs.bundle(path(t"classes")))) == Blobs.digest(Blobs.pack(files))

        . check(_ == true)

        test(m"a jar unpacks to the files it was packed from"):
          val sound: Boolean = Blobs.unpack(Blobs.pack(files), path(t"out"))
          (sound, read(t"out/a/One.class"), read(t"out/b/Two.class"), read(t"out/top"))

        . check(_ == (true, t"one", t"two", t""))

        test(m"what is not a jar unpacks to nothing"):
          Blobs.unpack(ascii(t"not a jar"), path(t"none"))

        . check(_ == false)

        // A jar with an entry named for somewhere above the directory, which nothing of
        // Soundness will write: made by the JDK, as whoever means harm would make one.
        test(m"a jar with an entry named for elsewhere is refused, and nothing of it written"):
          val bytes: java.io.ByteArrayOutputStream = java.io.ByteArrayOutputStream()
          val out: java.util.zip.ZipOutputStream = java.util.zip.ZipOutputStream(bytes)

          List("fine.txt", "../escaped.txt").each: name =>
            out.putNextEntry(java.util.zip.ZipEntry(name))
            out.write("x".getBytes("US-ASCII").nn)
            out.closeEntry()

          out.close()
          val hostile: Data = Array.unsafeFrozen(bytes.toByteArray.nn)
          val sound: Boolean = Blobs.unpack(hostile, path(t"inner/target"))
          (sound, read(t"inner/target/fine.txt"), read(t"inner/escaped.txt"))

        . check(_ == (false, Unset, Unset))

    suite(m"Blobs over a session"):
      Filing.temporary: scratch =>
        val root: Text = subdirectory(scratch, t"store")
        val store: ObjectStore = ObjectStore(unsafely(root.as[Path on Linux]), t".jar")
        val large: Data = Data.fill(Blobs.chunk + 100): index => (index%13).toByte
        val small: Data = ascii(t"small")

        def announced(parcel: Parcel): Optional[(Text, Boolean)] = parcel match
          case Parcel.Blob(digest, _, last) => (digest, last)
          case _                            => Unset

        test(m"blobs supplied in chunks are gathered and stored, until the supply's end"):
          val (asker, worker) = sessions()

          List(large, small).each: data =>
            Blobs.supply(asker, Blobs.digest(data), data)(Parcel.Blob(_, _, _))

          asker.send(Parcel.Start)

          val gathered: Blobs.Gathered =
            Blobs.gather(worker, Blobs.Assembly(store))(announced(_))(_ == Parcel.Start)

          (gathered, store.missing(List(Blobs.digest(large), Blobs.digest(small))))

        . check(_ == (Blobs.Gathered.Complete, Nil))

        test(m"bytes which are not their digest's end the gathering, and are not stored"):
          val (asker, worker) = sessions()
          val lie: Text = t"0"*64
          Blobs.supply(asker, lie, small)(Parcel.Blob(_, _, _))
          asker.send(Parcel.Start)

          val gathered: Blobs.Gathered =
            Blobs.gather(worker, Blobs.Assembly(store))(announced(_))(_ == Parcel.Start)

          (gathered, store.has(lie))

        . check(_ == (Blobs.Gathered.Corrupt(t"0"*64), false))

        test(m"a session which ends, or says something else, loses the supply"):
          val (asker, worker) = sessions()
          val (other, listener) = sessions()
          asker.send(Parcel.Said(t"something else"))
          other.close()

          ( Blobs.gather(worker, Blobs.Assembly(store))(announced(_))(_ == Parcel.Start),
            Blobs.gather(listener, Blobs.Assembly(store))(announced(_))(_ == Parcel.Start) )

        . check(_ == (Blobs.Gathered.Lost, Blobs.Gathered.Lost))

    suite(m"A peer service"):
      // A machine with an identity and a token of its own, under a scratch directory, so that
      // nothing of the machine the suite runs on is read or made; and a listener on a free
      // port of the loopback address, which is stopped before the suite ends.
      val listened: Listened = Filing.temporary: scratch =>
        val state: Text = subdirectory(scratch, t"state")
        val config: Text = subdirectory(scratch, t"config")

        val scratched: Environment = name =>
          if name == t"XDG_STATE_HOME" then state
          else if name == t"XDG_CONFIG_HOME" then config
          else Unset

        val starts: java.util.concurrent.atomic.AtomicInteger =
          java.util.concurrent.atomic.AtomicInteger(0)

        val stops: java.util.concurrent.atomic.AtomicInteger =
          java.util.concurrent.atomic.AtomicInteger(0)

        val service: PeerService[Parcel] = new PeerService[Parcel](t"parcel", t"take", Taking):
          def version: Text = t"1.0"
          def codec: Channel.Codec[Parcel] = PeerTests.codec
          override def token: Optional[Setting of Text] = Secret
          override protected def environment: Environment = scratched
          override def started(port: Int)(using Monitor, Probate): Unit = starts.incrementAndGet()
          override def stopped(): Unit = stops.incrementAndGet()

          def handle(session: Peer.Session[Parcel])(using Monitor): Unit =
            session.receive() match
              case Channel.Frame.Message(Parcel.Said(text)) => session.send(Parcel.Said(t"$text!"))
              case _                                        => ()

        def settings(name: Text): Optional[Text] =
          if name == t"parcelToken" then t"a-secret-of-the-test"
          else if name == t"capability" then t"quiet:fast"
          else Unset

        supervise:
          val port: Int = Port[Tcp]().number
          val task = async(service.serve(port, settings(_)))

          // Until the listener has bound its port, as the tests of `Peer` wait.
          def bound(attempts: Int): Unit =
            val accepted: Boolean =
              try
                val socket = java.net.Socket("127.0.0.1", port)
                socket.close()
                true
              catch case _: Exception => false

            if !accepted && attempts > 0 then
              Thread.sleep(100)
              bound(attempts - 1)

          bound(100)

          val fingerprint: Data = unsafely(Peer.identity(using scratched)).fingerprint

          def machine(identity: Optional[Data], token: Text): Machine =
            Machine(t"taker", List(t"127.0.0.1"), port, identity, token, Nil)

          def reason(outcome: scala.Either[Peer.Error.Reason, Any]): Optional[Text] =
            outcome match
              case scala.Left(Peer.Error.Reason.Refused(reason)) => reason
              case scala.Left(other)                             => other.toString.tt
              case _                                             => Unset

          try
            val welcomed =
              service.exchange(machine(fingerprint, t"a-secret-of-the-test")): session =>
                session.send(Parcel.Said(t"hello"))

                val said: Optional[Text] = session.receive() match
                  case Channel.Frame.Message(Parcel.Said(text)) => text
                  case _                                        => Unset

                (said, session.peer.capabilities)

            val refused = service.exchange(machine(fingerprint, t"another-secret")) { _ => () }
            val unpinned = service.exchange(machine(Unset, t"a-secret-of-the-test")) { _ => () }
            service.stop()
            safely(task.await())

            Listened
              ( welcomed.toOption.map(_(0)).getOrElse(Unset),
                welcomed.toOption.map(_(1)).getOrElse(Nil),
                reason(refused),
                reason(unpinned),
                (starts.get, stops.get),
                reason(service.exchange(machine(fingerprint, t"a-secret-of-the-test")) { _ => () })
                . present )

          finally
            service.stop()
            safely(task.await())

      test(m"a caller with the token its setting names is welcomed, and handled"):
        listened.said

      . assert(_ == t"hello!")

      test(m"the words of `capability` are said in the welcome"):
        listened.welcomed

      . assert(_ == List(t"quiet", t"fast"))

      test(m"a caller with another token is refused, and one which pins nothing is not tried"):
        (listened.refused, listened.unpinned.let(_.contains(t"NoIdentity")))

      . assert(_ == (Peer.Refusal.token, true))

      test(m"the hooks are each called once, and a stopped service takes nobody"):
        (listened.hooks, listened.stopped)

      . assert(_ == ((1, 1), true))

      test(m"a listener for other machines is never one the daemon always runs"):
        val service: PeerService[Parcel] = new PeerService[Parcel](t"parcel", t"take", Taking):
          def version: Text = t"1.0"
          def codec: Channel.Codec[Parcel] = PeerTests.codec
          def handle(session: Peer.Session[Parcel])(using Monitor): Unit = ()

        (service.always, service.portKeyword, service.port, service.declared.map(_.name))

      . assert(_ == (false, t"parcelPort", 1, List(t"parcelPort", t"capability")))

      test(m"with no node on the swarm, the service is offered by the declared machines alone"):
        val declared: Machine = Machine(t"far", List(t"far.example.org"), 9, Unset, Unset, Nil)
        PeerService.offers(t"parcel", t"take", List(declared))(Unset).map(_.advert.present)

      . assert(_ == List(false))

    suite(m"A service offered on another machine"):
      // The tool's daemon on machine B advertises the service, with its port and the words
      // which describe the machine; machine A, which declares B by its identity under a name
      // and a token of its own, and declares a machine which is not on the swarm, asks where
      // the service is offered.
      val offered: Offered = Filing.temporary: scratch =>
        supervise:
          val taking: Int = Port[Tcp]().number
          val services: List[Service] = List(Service(t"take", taking))

          TwoMachines(scratch, t"asker2", t"parcel2", services, List(t"quiet", t"fast")):
            (asker, taker) =>
              val identity: Optional[Data] = Peer.parseFingerprint(taker.node.identity)
              val declared: Machine = Machine(t"declared", Nil, Unset, identity, t"its-token", Nil)

              val absent: Machine =
                Machine(t"absent", List(t"absent.example.org"), 9, Unset, Unset, Nil)

              val named: List[PeerService.Offer] =
                PeerService.offers(t"parcel2", t"take", List(declared, absent))(asker)

              val unnamed: List[PeerService.Offer] =
                PeerService.offers(t"parcel2", t"take", Nil)(asker)

              Offered
                ( named.map(_.machine.name),
                  named.map(_.machine.port),
                  named.map(_.machine.token),
                  named.map(_.machine.capabilities),
                  named.map(_.advert.present),
                  named.head.let(_.machine.hosts) == taker.node.hosts,
                  unnamed.map { offer => (offer.machine.name, offer.machine.token) }
                    == List((taker.node.machine, Unset)),
                  PeerService.offers(t"parcel2", t"give", Nil)(asker).size,
                  taking )

      test(m"a machine on the swarm is offered by what it advertises, under its declared name"):
        (offered.names, offered.ports == List(offered.taking, 9), offered.adverts, offered.hosts)

      . assert(_ == (List(t"declared", t"absent"), true, List(true, false), true))

      test(m"it has its declaration's token, and the words its node advertises"):
        (offered.tokens, offered.capabilities)

      . assert(_ == (List(t"its-token", Unset), List(List(t"quiet", t"fast"), Nil)))

      test(m"one which is not declared is named as it names itself, and has no token"):
        (offered.unnamed, offered.others)

      . assert(_ == (true, 0))

  // What machine A was offered.
  private case class Offered
    ( names:        List[Text],
      ports:        List[Optional[Int]],
      tokens:       List[Optional[Text]],
      capabilities: List[List[Text]],
      adverts:      List[Boolean],
      hosts:        Boolean,
      unnamed:      Boolean,
      others:       Int,
      taking:       Int )

// Two machines in this JVM, as the swarm's own tests make three: each with an identity, a
// registry and a hub of its own beneath a scratch directory, and one leaf, a tool's daemon.
// Machine A's hub is its gateway, on a free port of the loopback address, and machine B's
// keeps a link to it. Everything is stopped when `block` has run.
object TwoMachines:
  private def await(attempts: Int)(condition: => Boolean)(using Monitor): Unit =
    if attempts > 0 && !condition then
      snooze(0.2*Second)
      await(attempts - 1)(condition)

  def apply[result]
    ( scratch: Path on Linux, toolA: Text, toolB: Text, services: List[Service],
      capabilities: List[Text] )
    ( block: (Swarm, Swarm) => result )
    ( using Monitor, Probate )
  :   result =

    val config: Text = subdirectory(scratch, t"shared-config")

    def environment(name: Text): Environment =
      val state: Text = subdirectory(scratch, t"$name-state")
      val runtime: Text = subdirectory(scratch, t"$name-runtime")

      variable =>
        if variable == t"XDG_STATE_HOME" then state
        else if variable == t"XDG_RUNTIME_DIR" then runtime
        else if variable == t"XDG_CONFIG_HOME" then config
        else Optional(java.lang.System.getenv(variable.s)).let(_.tt)

    val envA: Environment = environment(t"a")
    val envB: Environment = environment(t"b")
    val port: Int = Port[Tcp]().number

    def hub(environment: Environment): Hub =
      Swarm.hub(t"0.1.0", Nil, port)(using Swarm.discovery)
        ( using summon[Monitor], summon[Probate], environment )

      . or(panic(m"another process is the hub"))

    val hubA: Hub = hub(envA)
    val hubB: Hub = hub(envB)

    val a: Swarm =
      Swarm.start(toolA, t"0.1.0", () => Nil, Nil, port)
        ( using summon[Monitor], summon[Probate], envA )

    val b: Swarm =
      Swarm.start(toolB, t"0.1.0", () => services, capabilities, port)
        ( using summon[Monitor], summon[Probate], envB )

    try
      await(50)(a.nodes().size == 2 && b.nodes().size == 2)
      a.wantGateway(port, Unset)
      await(25)(hubA.listening.present)

      val token: Text = Peer.token(using envA).or(t"")
      val fingerprint: Optional[Data] = Peer.parseFingerprint(hubA.node.identity)
      b.connect(Machine(t"a", List(t"127.0.0.1"), port, fingerprint, token, Nil))
      await(50)(b.connected(t"a"))
      await(150)(a.nodes().size == 4 && b.nodes().size == 4)
      block(a, b)
    finally
      Swarm.stop(toolB)
      Swarm.stop(toolA)
      hubB.stop()
      hubA.stop()
