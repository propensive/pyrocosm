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
import environments.javaBaseEnvironment
import errorDiagnostics.stackTracesDiagnostics
import probates.cancelProbate
import proscenium.List
import strategies.throwUnsafely
import threads.platformThreads
import workingDirectories.javaBaseWorkingDirectory

// A document's configuration (doc/lsp.md §3.6), as the front has it, without an editor's
// protocol: a tool which says what documents are compiled with, and a tool which answers for
// them and takes what the first says, each scripted and linked in memory to the port of a
// hub in this JVM.
object FrontTests extends Suite(m"Pyrocosm language server configuration tests"):
  private val source: Text = t"package example\n\nobject One\n"
  private val symbols: Text = t"textDocument/documentSymbol"

  private val answering: List[Interest] =
    List(Interest(symbols, t"primary", List(t"scala"), List(Counsels.configuration), false, 50))

  private val saying: List[Interest] =
    List(Interest(Counsels.configuration, t"primary", List(t"scala"), Nil, false, 100))

  private object Names:
    val fixed: () => Text = () => t"otter"

  private def eventually(condition: => Boolean): Boolean =
    var waits: Int = 0

    while !condition && waits < 100 do
      Thread.sleep(50L)
      waits += 1

    condition

  private def configuration(session: Text, path: Text, stamp: Text): Counsel.Configured =
    Counsel.Configured
      ( session, path, t"/work/build.tel", t"example/core", t"jvm", t"scala", t"3.11.0",
        List(t"-deprecation"), List(t"/work/lib.jar"), List(path), Unset, true, stamp )

  // A tool which records what it is told, each as a line. Asked for a configuration, it
  // says one of its `stamp`, as whatever says configurations does, before it answers; or,
  // if it does not know the file, that it does not.
  private class Scribe(liaison: Liaison, first: Text):
    private val events: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    @volatile
    var stamp: Text = first

    @volatile
    var knowing: Boolean = true

    def event(): Optional[Text] = Optional(events.poll(5L, juc.TimeUnit.SECONDS))

    // Whether nothing more is told in a while.
    def quiet(): Boolean = Optional(events.poll(400L, juc.TimeUnit.MILLISECONDS)).absent

    private val thread: Thread = Thread(new Runnable:
      def run(): Unit =
        var reading: Boolean = true

        while reading do liaison.receive() match
          case parcel: Liaison.Parcel => parcel.message match
            case Counsel.Opened(session, _, _, version, _) =>
              events.put(t"opened $session ${version.toString.tt}")

            case Counsel.Changed(_, _, version, _) =>
              events.put(t"changed ${version.toString.tt}")

            case Counsel.Closed(session, _) =>
              events.put(t"closed $session")

            case said: Counsel.Configured =>
              events.put(t"configured ${said.session} ${said.module} ${said.stamp}")

            case ask: Counsel.Ask =>
              events.put(t"asked ${ask.method} ${ask.session}")

              if !knowing then liaison.post(Counsel.Failed(ask.id, t"unknown", t"")).unit else
                liaison.post(configuration(ask.session, ask.path, stamp))
                liaison.post(Counsel.Answer(ask.id, ask.version, Unset, Unset)).unit

            case _ =>
              ()

          case _ =>
            reading = false)

    thread.setDaemon(true)
    thread.start()

  // A tool which keeps what it is told of a document, each as a word, and whether it was
  // given the text with its opening.
  private class Hearer(liaison: Liaison):
    private val events: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    def event(): Optional[Text] = Optional(events.poll(5L, juc.TimeUnit.SECONDS))
    def quiet(): Boolean = Optional(events.poll(400L, juc.TimeUnit.MILLISECONDS)).absent

    private val thread: Thread = Thread(new Runnable:
      def run(): Unit =
        var reading: Boolean = true

        while reading do liaison.receive() match
          case parcel: Liaison.Parcel => parcel.message match
            case _: Counsel.Opened =>
              val text: Text = parcel.payload.lay(t"bare")(Counsels.text(_))
              events.put(t"opened $text")

            case _: Counsel.Changed => events.put(t"changed")
            case _: Counsel.Saved   => events.put(t"saved")
            case _: Counsel.Closed  => events.put(t"closed")
            case _                  => ()

          case _ =>
            reading = false)

    thread.setDaemon(true)
    thread.start()

  // An editor's outlet which keeps what it is told of work, each as a line.
  private class Watcher extends Front.Outlet:
    private val told: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    def next(): Optional[Text] = Optional(told.poll(5L, juc.TimeUnit.SECONDS))
    def diagnostics(uri: Text, mirror: Mirror): Unit = ()
    def refresh(aspect: Text): Unit = ()
    def notice(importance: Text, message: Text, show: Boolean): Unit = ()

    def activity(token: Text, title: Text, permille: Optional[Int], stage: Text, done: Boolean)
    :   Unit =

      val far: Text = permille.lay(t"-")(_.toString.tt)
      told.put(t"$token|$title|$far|$stage|${if done then t"done" else t"going"}")

  // An editor's outlet which keeps what it is shown of each file: its name, and each finding
  // as the tool which said it, its message, and where it begins.
  private class Marked extends Front.Outlet:
    private val told: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    def next(): Optional[Text] = Optional(told.poll(5L, juc.TimeUnit.SECONDS))
    def refresh(aspect: Text): Unit = ()
    def notice(importance: Text, message: Text, show: Boolean): Unit = ()

    def activity(token: Text, title: Text, permille: Optional[Int], stage: Text, done: Boolean)
    :   Unit =

      ()

    def diagnostics(uri: Text, mirror: Mirror): Unit =
      val name: Text = uri.s.substring(uri.s.lastIndexOf("/") + 1).nn.tt

      val findings: List[Text] = mirror.diagnostics.map: placed =>
        t"${placed.tool}: ${placed.finding.message} at ${placed.extent.start}"

      told.put(t"$name [${findings.join(t"; ")}]")

  // What an editor would be sent of work, each as a line; its token is made when `make` is
  // called, as an editor answers in its own time, and `willing` is whether it is made.
  private class Sent(willing: Boolean) extends Front.Progress:
    private val lines: juc.ConcurrentLinkedQueue[Text] = juc.ConcurrentLinkedQueue()
    private val waiting: juc.ConcurrentLinkedQueue[() => Unit] = juc.ConcurrentLinkedQueue()

    def sent: List[Text] =
      var all: List[Text] = Nil
      lines.forEach: line => all ::= line.nn
      all.reverse

    def make(): Unit =
      var work: (() => Unit) | Null = waiting.poll()

      while work != null do
        work()
        work = waiting.poll()

    private def far(percentage: Optional[Int]): Text = percentage.lay(t"-")(_.toString.tt)

    protected def create(token: Text): Boolean =
      lines.add(t"create $token")
      willing

    protected def begin
      ( token: Text, title: Text, percentage: Optional[Int], message: Optional[Text] )
    :   Unit =

      lines.add(t"begin $token $title ${far(percentage)} ${message.or(t"-")}").unit

    protected def report(token: Text, percentage: Optional[Int], message: Optional[Text]): Unit =
      lines.add(t"report $token ${far(percentage)} ${message.or(t"-")}").unit

    protected def finish(token: Text): Unit = lines.add(t"end $token").unit
    protected def detached(work: () => Unit): Unit = waiting.add(work).unit

  // What the tools were seen to be told.
  private case class Seen
    ( answering:  (Boolean, Boolean),
      opened:     Optional[Text],
      asked:      Optional[Text],
      told:       Optional[Text],
      changed:    Optional[Text],
      untold:     Boolean,
      same:       Boolean,
      again:      Optional[Text],
      renewed:    Optional[Text],
      unbelieved: (Boolean, Optional[Text]),
      reopened:   Optional[Text],
      retold:     Optional[Text],
      reasked:    Optional[Text],
      third:      Optional[Text],
      unknown:    (Optional[Text], Optional[Text], Boolean, Boolean) )

  def run(): Unit =
    suite(m"A document's configuration"):
      val seen: Seen = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"front")
          val work: Text = subdirectory(scratch, t"work")
          val file: java.nio.file.Path = java.nio.file.Path.of(work.s, "example.One.scala").nn
          val other: java.nio.file.Path = java.nio.file.Path.of(work.s, "example.Two.scala").nn
          val uri: Text = file.toUri.nn.toString.tt
          val path: Text = Front.path(uri)

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          val front: Front = Front(Names.fixed)
          val counsels: Counselway = Counselway(hub, front.hearing)
          front.attach(counsels)

          // A tool is linked, and has registered, under a name.
          def linked(name: Text, interests: List[Interest], stamp: Text = t"stamp-1")
          :   (Liaison, Scribe) =

            val (near, far) = Liaison.pair()
            val before: Optional[Counselway.Registration] = counsels.registration(name)
            val scribe: Scribe = Scribe(near, stamp)
            async(counsels.attend(far))
            near.post(Counsel.Register(name, t"0.1.0", List(name, t"daemon"), interests))
            eventually(counsels.registration(name).lay(false)(_ != before.or(Unset)))
            (near, scribe)

          // An editor is answered once a tool which answers it has registered, which one
          // that only says configurations does not.
          val (says, fury) = linked(t"fury", saying)
          val unanswered: Boolean = front.answering
          val (answers, fever) = linked(t"fever", answering)
          val able: (Boolean, Boolean) = (unanswered, front.answering)
          val session: Front.Session = front.begin()

          // The document is opened to the tool which answers for it, and whoever says
          // configurations is asked for its own, which the first is then given.
          front.opened(session, uri, t"scala", 1, source)
          val opened: Optional[Text] = fever.event()
          val asked: Optional[Text] = fury.event()
          val told: Optional[Text] = fever.event()

          // What is typed is not told to a tool which only says configurations.
          front.changed(session, uri, 2, List(Edit(0, 0, t"// note\n")))
          val changed: Optional[Text] = fever.event()
          val untold: Boolean = fury.quiet()

          // Said again as it was, for every session which has the file, it is not given
          // again; asked for again, and otherwise than it was, it is.
          says.post(configuration(t"", path, t"stamp-1"))
          val same: Boolean = fever.quiet()
          fury.stamp = t"stamp-2"
          says.post(Counsel.Refresh(Counsels.configuration, Unset, Unset))
          val again: Optional[Text] = fury.event()
          val renewed: Optional[Text] = fever.event()

          // A tool which does not say configurations is not believed when it says one.
          answers.post(configuration(t"otter", path, t"stamp-9"))

          val unbelieved: (Boolean, Optional[Text]) =
            (fever.quiet(), session.document(uri).let(_.configured).let(_.stamp))

          // A newer link of the tool which answers is told of the document, and then of
          // its configuration, as it stands.
          val (_, newer) = linked(t"fever", answering)
          val reopened: Optional[Text] = newer.event()
          val retold: Optional[Text] = newer.event()

          // A newer link of the tool which says configurations is asked for each document
          // which is open.
          val (_, successor) = linked(t"fury", saying, t"stamp-3")
          val reasked: Optional[Text] = successor.event()
          val third: Optional[Text] = newer.event()

          // A file it knows nothing of has no configuration, and nothing is said of one.
          successor.knowing = false
          front.opened(session, other.toUri.nn.toString.tt, t"scala", 1, t"val four = 4\n")

          val unknown: (Optional[Text], Optional[Text], Boolean, Boolean) =
            ( newer.event(), successor.event(), newer.quiet(),
              session.document(other.toUri.nn.toString.tt).let(_.configured).absent )

          front.end(session)
          counsels.stop()
          hub.stop()

          Seen
            ( able, opened, asked, told, changed, untold, same, again, renewed, unbelieved,
              reopened, retold, reasked, third, unknown )

      test(m"a tool which only says configurations does not make an editor answerable"):
        seen.answering

      . assert(_ == (false, true))

      test(m"a document which is opened is opened to the tool which answers for it"):
        seen.opened

      . assert(_ == t"opened otter 1")

      test(m"whoever says what documents are compiled with is asked for the document's own"):
        seen.asked

      . assert(_ == t"asked configuration otter")

      test(m"what it says is given to the tool which takes a configuration"):
        seen.told

      . assert(_ == t"configured otter example/core stamp-1")

      test(m"a tool which only says configurations is told nothing of what is typed"):
        (seen.changed, seen.untold)

      . assert(_ == (t"changed 2", true))

      test(m"a configuration said again as it was is not given again"):
        seen.same

      . assert(_ == true)

      test(m"a configuration which may have changed is asked for again, and given if it has"):
        (seen.again, seen.renewed)

      . assert(_ == (t"asked configuration otter", t"configured otter example/core stamp-2"))

      test(m"a tool which does not say configurations is not believed when it says one"):
        seen.unbelieved

      . assert(_ == (true, t"stamp-2"))

      test(m"a newer link of a tool is told of a document, and then of its configuration"):
        (seen.reopened, seen.retold)

      . assert(_ == (t"opened otter 2", t"configured otter example/core stamp-2"))

      test(m"a newer link of whoever says configurations is asked for each open document"):
        (seen.reasked, seen.third)

      . assert(_ == (t"asked configuration otter", t"configured otter example/core stamp-3"))

      test(m"a file whose configuration nobody knows has none"):
        seen.unknown

      . assert(_ == (t"opened otter 1", t"asked configuration otter", true, true))

    suite(m"Work which no request asked for"):
      val shown: (Optional[Text], Optional[Text], Optional[Text], Optional[Text]) =
        Filing.temporary: scratch =>
          supervise:
            val runtime: Text = subdirectory(scratch, t"front")

            given Environment = name =>
              if name == t"XDG_RUNTIME_DIR" then runtime
              else Optional(java.lang.System.getenv(name.s)).let(_.tt)

            val port: Int = Port[Tcp]().number
            val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
            val front: Front = Front(Names.fixed)
            val counsels: Counselway = Counselway(hub, front.hearing)
            front.attach(counsels)

            def linked(name: Text): Liaison =
              val (near, far) = Liaison.pair()
              async(counsels.attend(far))
              near.post(Counsel.Register(name, t"0.1.0", List(name, t"daemon"), saying))
              eventually(counsels.registration(name).present)
              near

            val fury: Liaison = linked(t"fury")
            val fume: Liaison = linked(t"fume")
            val session: Front.Session = front.begin()
            val watcher: Watcher = Watcher()
            session.outlet = watcher

            // Two tools' work, each on a token the tool calls `1`; one ends, and the other's
            // tool is lost.
            fury.post(Counsel.Activity(t"1", t"Building plays/hamlet", 250, t"plays/yorick", false))
            val begun: Optional[Text] = watcher.next()
            fume.post(Counsel.Activity(t"1", t"Running", Unset, t"", false))
            val other: Optional[Text] = watcher.next()
            fury.post(Counsel.Activity(t"1", t"Building plays/hamlet", 1000, t"", true))
            val ended: Optional[Text] = watcher.next()
            fume.close()
            val lost: Optional[Text] = watcher.next()

            front.end(session)
            counsels.stop()
            hub.stop()
            (begun, other, ended, lost)

      test(m"a tool's work is shown to an editor on a token which has the tool's name"):
        shown(0)

      . assert(_ == t"fury/1|Building plays/hamlet|250|plays/yorick|going")

      test(m"two tools which call their work the same are shown as two"):
        shown(1)

      . assert(_ == t"fume/1|Running|-||going")

      test(m"work which its tool says is done is ended"):
        shown(2)

      . assert(_ == t"fury/1|Building plays/hamlet|1000||done")

      test(m"work whose tool is lost is ended"):
        shown(3)

      . assert(_ == t"fume/1|Running|-||done")

      test(m"a file no editor has open is shown with what a tool found in it as it is saved"):
        Filing.temporary: scratch =>
          supervise:
            val runtime: Text = subdirectory(scratch, t"apart")

            given Environment = name =>
              if name == t"XDG_RUNTIME_DIR" then runtime
              else Optional(java.lang.System.getenv(name.s)).let(_.tt)

            val port: Int = Port[Tcp]().number
            val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
            val front: Front = Front(Names.fixed)
            val counsels: Counselway = Counselway(hub, front.hearing)
            front.attach(counsels)

            val (fury, far) = Liaison.pair()
            async(counsels.attend(far))
            fury.post(Counsel.Register(t"fury", t"0.1.0", List(t"fury", t"daemon"), saying))
            eventually(counsels.registration(t"fury").present)

            val session: Front.Session = front.begin()
            val marked: Marked = Marked()
            session.outlet = marked

            val text: Text = t"tel 1.0\n\nproject plays\n  modul hamlet\n"
            val file: Text = t"$runtime/build.tel"
            java.nio.file.Files.writeString(java.nio.file.Path.of(file.s), text.s)

            def said(digest: Text, findings: List[Finding]): Unit =
              fury.post
                ( Counsel.Publish(Unset, file, Grade.Full, Unset, digest, Unset),
                  Counsels.payload(Findings(findings)) )

            val wrong: Finding =
              Finding(Gravity.Error, t"no such keyword", line = 4, column = 3, endColumn = 8)

            // Of another text than the file's, nothing is shown; of the file's, what was
            // found; and then nothing, once the tool finds nothing.
            said(t"another", List(wrong))
            said(Front.digest(text), List(wrong))
            val shown: Optional[Text] = marked.next()
            said(Front.digest(text), Nil)
            val mended: Optional[Text] = marked.next()

            // What a tool found is withdrawn when the tool is lost.
            said(Front.digest(text), List(wrong))
            val again: Optional[Text] = marked.next()
            fury.close()
            val lost: Optional[Text] = marked.next()

            front.end(session)
            counsels.stop()
            hub.stop()
            (shown, mended, again, lost)

      . assert:
          _ == ( t"build.tel [fury: no such keyword at 25]", t"build.tel []",
                 t"build.tel [fury: no such keyword at 25]", t"build.tel []" )

      test(m"a token is made before work is begun on it, and what is said then is reported"):
        val sent: Sent = Sent(true)
        sent.activity(t"fury/1", t"Building", 100, t"one", false)
        sent.make()
        sent.activity(t"fury/1", t"Building", 555, t"two", false)
        sent.activity(t"fury/1", t"Building", 1000, t"", true)
        (sent.sent, sent.under)

      . assert: result =>
          val expected: List[Text] =
            List
              ( t"create fury/1", t"begin fury/1 Building 10 one", t"report fury/1 55 two",
                t"end fury/1" )

          result == (expected, 0)

      test(m"what is said while a token is being made is kept, the latest of it, and its end"):
        val sent: Sent = Sent(true)
        sent.activity(t"fury/1", t"Building", Unset, t"", false)
        sent.activity(t"fury/1", t"Building", 300, t"two", false)
        sent.activity(t"fury/1", t"Building", 600, t"three", false)
        val before: List[Text] = sent.sent
        sent.activity(t"fury/1", t"Building", 1000, t"", true)
        sent.make()
        (before, sent.sent, sent.under)

      . assert: result =>
          val expected: List[Text] =
            List
              ( t"create fury/1", t"begin fury/1 Building - -", t"report fury/1 60 three",
                t"end fury/1" )

          result == (Nil, expected, 0)

      test(m"an editor which makes no token is told no more of the work, until other work"):
        val sent: Sent = Sent(false)
        sent.activity(t"fury/1", t"Building", 100, t"one", false)
        sent.make()
        sent.activity(t"fury/1", t"Building", 500, t"two", false)
        val during: Int = sent.under
        sent.activity(t"fury/1", t"Building", 1000, t"", true)
        sent.activity(t"fury/2", t"Building", 100, t"one", false)
        sent.make()
        (sent.sent, during, sent.under)

      . assert(_ == (List(t"create fury/1", t"create fury/2"), 1, 1))

      test(m"work which is over before anything was shown of it is not shown"):
        val sent: Sent = Sent(true)
        sent.activity(t"fury/1", t"Building", 1000, t"", true)
        sent.make()
        (sent.sent, sent.under)

      . assert(_ == (Nil, 0))

    suite(m"A tool which does not ask for a document's text"):
      val heard: (List[Optional[Text]], List[Optional[Text]], List[Optional[Text]], Boolean) =
        Filing.temporary: scratch =>
          supervise:
            val runtime: Text = subdirectory(scratch, t"front")
            val work: Text = subdirectory(scratch, t"work")
            val file: java.nio.file.Path = java.nio.file.Path.of(work.s, "example.One.scala").nn
            val uri: Text = file.toUri.nn.toString.tt

            given Environment = name =>
              if name == t"XDG_RUNTIME_DIR" then runtime
              else Optional(java.lang.System.getenv(name.s)).let(_.tt)

            val port: Int = Port[Tcp]().number
            val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
            val front: Front = Front(Names.fixed)
            val counsels: Counselway = Counselway(hub, front.hearing)
            front.attach(counsels)

            def linked(name: Text, interests: List[Interest]): (Liaison, Hearer) =
              val (near, far) = Liaison.pair()
              val hearer: Hearer = Hearer(near)
              async(counsels.attend(far))
              near.post(Counsel.Register(name, t"0.1.0", List(name, t"daemon"), interests))
              eventually(counsels.registration(name).present)
              (near, hearer)

            def observing(text: Boolean): List[Interest] =
              List(Interest(t"textDocument/didSave", t"observer", List(t"scala"), Nil, text, 0))

            // One which answers, and says nothing of wanting text, as one which answers
            // need not; one which observes and wants the text; and one which observes and
            // does not, which also says configurations.
            val (_, fever) = linked(t"fever", answering)
            val (_, flare) = linked(t"flare", observing(true))
            val (fury, builder) = linked(t"fury", saying + observing(false))
            val session: Front.Session = front.begin()

            front.opened(session, uri, t"scala", 1, source)
            front.changed(session, uri, 2, List(Edit(0, 0, t"// note\n")))
            front.saved(session, uri)

            def three(hearer: Hearer): List[Optional[Text]] =
              List(hearer.event(), hearer.event(), hearer.event())

            val answers: List[Optional[Text]] = three(fever)
            val observes: List[Optional[Text]] = three(flare)
            val opened: Optional[Text] = builder.event()
            val saved: Optional[Text] = builder.event()

            // Asked to open the document to it again, it is given no more of it than before.
            fury.post(Counsel.Reopen(t"otter", Front.path(uri)))
            val again: Optional[Text] = builder.event()
            front.closed(session, uri)
            val closed: Optional[Text] = builder.event()
            val quiet: Boolean = builder.quiet()

            front.end(session)
            counsels.stop()
            hub.stop()
            (answers, observes, List(opened, saved, again, closed), quiet)

      test(m"a tool which answers for a document is given its text and each change"):
        heard(0)

      . assert(_ == List(t"opened $source", t"changed", t"saved"))

      test(m"a tool which observes a document and asks for its text is given the same"):
        heard(1)

      . assert(_ == List(t"opened $source", t"changed", t"saved"))

      test(m"one which does not is told of its opening, saving and closing, and no text"):
        (heard(2), heard(3))

      . assert(_ == (List(t"opened bare", t"saved", t"opened bare", t"closed"), true))

    suite(m"The hub's succession"):
      def hub(version: Text, starter: Optional[Text] = t"fury 0.15.0")
      :   _root_.pyrocosm.Registry.Record =

        _root_.pyrocosm.Registry.Record(t"pyrocosm", version, 1L, 0L, 1, t"", Unset, starter)

      test(m"a version is newer by its numbers, and a release is newer than what led to it"):
        List
          ( Succession.newer(t"0.30.1", t"0.30.0"),
            Succession.newer(t"0.30.0", t"0.30.1"),
            Succession.newer(t"0.31.0", t"0.30.9"),
            Succession.newer(t"1.0.0", t"0.99.99"),
            Succession.newer(t"0.30.10", t"0.30.9"),
            Succession.newer(t"0.30.1-3ed95434815d", t"0.30.0"),
            Succession.newer(t"0.30.1", t"0.30.1-3ed95434815d"),
            Succession.newer(t"0.30.1-3ed95434815d", t"0.30.1"),
            Succession.newer(t"0.30.1", t"0.30.1") )

      . assert(_ == List(true, false, true, true, true, true, true, false, false))

      test(m"of two builds which are not releases, with the same numbers, neither is newer"):
        ( Succession.newer(t"0.30.1-3ed95434815d", t"0.30.1-abb4483ad56c"),
          Succession.newer(t"0.30.1-abb4483ad56c", t"0.30.1-3ed95434815d"),
          Succession.newer(t"0.30.1-3ed95434815d-dirty", t"0.30.1-3ed95434815d") )

      . assert(_ == (false, false, false))

      test(m"a version which cannot be read is newer than nothing, and nothing than it"):
        ( Succession.newer(t"unknown", t"0.30.0"), Succession.newer(t"0.30.1", t"unknown"),
          Succession.newer(t"0.30", t"0.29.0"), Succession.newer(t"0.30.1", t"0.x.0") )

      . assert(_ == (false, false, false, false))

      test(m"a hub as new as a daemon, or newer, or not to be compared with it, is left"):
        List
          ( Succession.standing(t"0.30.1", hub(t"0.30.1")),
            Succession.standing(t"0.30.1", hub(t"0.31.0")),
            Succession.standing(t"0.30.1-3ed95434815d", hub(t"0.30.1-abb4483ad56c")),
            Succession.standing(t"0.30.1", hub(t"unknown")),
            Succession.standing(t"unknown", hub(t"0.29.0")),
            Succession.standing(t"unknown", hub(t"0.21.0", Unset)) )

        . count(_ == Succession.Standing.Current)

      . assert(_ == 6)

      test(m"an older hub from before there was a door for editors is stopped unasked"):
        List
          ( Succession.standing(t"0.30.1", hub(t"0.30.0")),
            Succession.standing(t"0.30.1-3ed95434815d", hub(t"0.30.0")),
            Succession.standing(t"0.31.0", hub(t"0.29.4")),
            Succession.standing(t"0.30.1", hub(t"0.30.0-0cf369036ba4")),
            Succession.standing(t"0.30.1", hub(t"0.21.0", Unset)),
            Succession.standing(t"0.30.1", hub(t"0.41.0", Unset)) )

        . count(_ == Succession.Standing.Frontless)

      . assert(_ == 6)

      test(m"an older hub which may have editors is asked"):
        List
          ( Succession.standing(t"0.30.1", hub(t"0.30.1-3ed95434815d")),
            Succession.standing(t"0.31.0", hub(t"0.30.1")),
            Succession.standing(t"0.30.2-3ed95434815d", hub(t"0.30.1")) )

        . count(_ == Succession.Standing.Fronted)

      . assert(_ == 3)

      test(m"a door which attends nobody retires, and then admits nobody"):
        val door: Editorway.Attendance[Text] = Editorway.Attendance()
        val first: Boolean = door.admit(t"otter")
        door.leave(t"otter")
        (first, door.retire(), door.retired, door.admit(t"stoat"), door.size)

      . assert(_ == (true, true, true, false, 0))

      test(m"a door which attends somebody does not retire, and admits others"):
        val door: Editorway.Attendance[Text] = Editorway.Attendance()
        door.admit(t"otter")
        (door.retire(), door.retired, door.admit(t"stoat"), door.size)

      . assert(_ == (false, false, true, 2))
