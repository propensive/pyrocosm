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

import soundness.{Service as _, *}

// The front of the language server, without the editor's protocol (doc/lsp.md §3.3, §3.7 to
// §3.9): every editor's session and the documents it has open, each with its mirror; who is
// told of a document's events; what is asked of the tool which answers a method first, and
// how long its answer is waited for; and what the tools say unasked, which is kept, and
// shown to the editor it is for. What an editor says and is told in LSP's own terms is
// `Editors`', which reads and writes them with Exegesis and calls this.
//
// A document's events are said to this in the order the editor said them, on the thread
// which reads the editor. A request is asked on a task of its own, which waits here for its
// answer. What a tool says is heard on the reader of that tool's link.
//
// **Not as the design has it yet.** A request is asked for the version the editor has, and
// its answer, which may be of another, is moved to that one: the front does not yet choose
// an earlier version a level has reached (§3.7, step 13), so it waits longer for an answer
// than a tool's budget. Nothing is asked of an embellisher, and a tool which stops answering
// is not started again. A document's configuration is asked for and passed on (§3.6), but
// the Fever which answers for a document is not chosen by it: there is one.
object Front:
  val primary: Text = t"primary"
  val observer: Text = t"observer"

  // The front's own method, which is asked of whichever tool says what a document is
  // compiled with (§3.6); the key of an interest whose tool is given what that tool says;
  // and what that tool says should be asked for again.
  val configuration: Text = Counsels.configuration

  // The kinds of document (§3.5), by what an editor calls its language, or how its name ends.
  val scala: Text = t"scala"
  val build: Text = t"build"
  val tel: Text = t"tel"
  val markdown: Text = t"markdown"
  val other: Text = t"other"

  // How long an answer is waited for, in milliseconds, whatever the tool's budget: until the
  // front asks for a version a level has reached, an answer may wait for a text to be typed.
  val patience: Long = 5000L

  // What a session's editor is told unasked: a document's diagnostics, as its mirror now has
  // them; that something it was given should be asked for again; and something to show the
  // user, or to log. Each returns at once.
  trait Outlet:
    def diagnostics(uri: Text, mirror: Mirror): Unit
    def refresh(aspect: Text): Unit
    def notice(importance: Text, message: Text, show: Boolean): Unit

  // One open document of a session: what the editor calls it, the file's path, by which the
  // tools know it, its kind, and its mirror, which each change makes another of.
  final class Document(val uri: Text, val path: Text, val kind: Text, opened: Mirror):
    @volatile
    private var held: Mirror = opened

    // What the document is compiled with, as it was last said (§3.6).
    @volatile
    var configured: Optional[Counsel.Configured] = Unset

    private val reached: juc.ConcurrentHashMap[Grade, Integer] = juc.ConcurrentHashMap()

    def mirror: Mirror = held

    // The mirror is replaced by what `change` makes of it, if it makes anything: one at a
    // time, since the editor's reader and a tool's both change it.
    def update(change: Mirror => Optional[Mirror]): Optional[Mirror] = synchronized:
      change(held).let: next =>
        held = next
        next

    // The version a level of a tool's knowledge has reached (§3.7).
    def level(grade: Grade, version: Int): Unit = reached.put(grade, Integer.valueOf(version)).unit
    def level(grade: Grade): Optional[Int] = Optional(reached.get(grade)).let(_.intValue)

  // An editor's session: its name, by which the tools know its documents from another
  // session's of the same files; its open documents, by what the editor calls each; and what
  // tells its editor things, once the editor is ready to be told.
  final class Session(val name: Text):
    private val open: juc.ConcurrentHashMap[Text, Document] = juc.ConcurrentHashMap()

    @volatile
    var outlet: Optional[Outlet] = Unset

    def document(uri: Text): Optional[Document] = Optional(open.get(uri))

    def located(path: Text): Optional[Document] =
      var found: Optional[Document] = Unset
      open.values.nn.forEach: document => if document.nn.path == path then found = document.nn
      found

    def documents: List[Document] =
      var every: List[Document] = Nil
      open.values.nn.forEach: document => every ::= document.nn
      every.stdlib.sortBy(_.uri.s).to(List)

    private[pyrocosm] def keep(document: Document): Unit = open.put(document.uri, document).unit
    private[pyrocosm] def drop(uri: Text): Optional[Document] = Optional(open.remove(uri))

  // What came of asking: an answer, with the version or the digest of the text it is of, its
  // payload, and the raw frame after that; a refusal, with the tool's reason (§4.5); or
  // nothing, since nobody answers the method for that kind of document, or nobody did in
  // time.
  enum Outcome:
    case Answered
      ( version: Optional[Int],
        digest:  Optional[Text],
        payload: Optional[Data],
        bulk:    Optional[Data] )

    case Refused(reason: Text, detail: Text)
    case Unanswered

  // A file's path as the tools know it, from what an editor calls the document; and what an
  // editor calls a file. A document which is no file is known by what the editor calls it.
  def path(uri: Text): Text =
    try java.nio.file.Path.of(java.net.URI(uri.s)).nn.toString.tt
    catch case _: Exception => uri

  def uri(path: Text): Text =
    try java.nio.file.Path.of(path.s).nn.toUri.nn.toString.tt
    catch case _: Exception => path

  def kind(uri: Text, language: Text): Text =
    val name: String = uri.s

    if language == scala || name.endsWith(".scala") || name.endsWith(".sc") then scala
    else if name.endsWith("build.tel") then build
    else if language == tel || name.endsWith(".tel") then tel
    else if language == markdown || name.endsWith(".md") then markdown
    else other

  // The digest by which a saved text is known (§4.2): of its bytes, as a file has them.
  def digest(text: Text): Text = Digests.of(Counsels.payload(text))

  // A file's text, if it can be read.
  def stored(path: Text): Optional[Text] =
    try
      val file: java.nio.file.Path = java.nio.file.Path.of(path.s).nn

      if !java.nio.file.Files.isRegularFile(file) then Unset
      else String(java.nio.file.Files.readAllBytes(file), "UTF-8").tt
    catch case _: Exception => Unset

  // A name for each session, where the machine's own names are not to be had.
  def numbered: () => Text =
    val count: juca.AtomicLong = juca.AtomicLong(0L)
    () => t"editor-${count.incrementAndGet().toString.tt}"

// `naming` gives each session its name, and `released` is told of each name which is done
// with.
class Front(naming: () => Text = Front.numbered, released: Text => Unit = name => ()):
  import Front.{Document, Outcome, Outlet, Session}

  private val sessions: juc.ConcurrentHashMap[Text, Session] = juc.ConcurrentHashMap()
  private val awaited: juc.ConcurrentHashMap[Text, Awaited] = juc.ConcurrentHashMap()
  private val asked: juca.AtomicLong = juca.AtomicLong(0L)

  @volatile
  private var port: Optional[Counselway] = Unset

  // What was asked of a tool and is not yet answered.
  private class Awaited(val tool: Text):
    val outcome: juc.CompletableFuture[Outcome] = juc.CompletableFuture()

  // The port the tools are linked to, which is made with this as its front.
  def attach(counsels: Counselway): Unit = port = counsels

  // What the port is told of the tools: see `Counselway.Front`.
  object hearing extends Counselway.Front:
    override def registered(registration: Counselway.Registration): Unit =
      Front.this.registered(registration)

    override def parted(tool: Text): Unit = Front.this.parted(tool)

    override def heard(tool: Text, parcel: Liaison.Parcel): Unit =
      Front.this.heard(tool, parcel)

  // ── sessions ─────────────────────────────────────────────────────────────────────────────

  def begin(): Session =
    val session: Session = new Session(naming())
    sessions.put(session.name, session)
    session

  // A session has ended: each of its documents is closed to the tools.
  def end(session: Session): Unit =
    session.outlet = Unset
    session.documents.each: document => closed(session, document.uri)
    if sessions.remove(session.name, session) then released(session.name)

  def attended: Int = sessions.size

  private def every: List[Session] =
    var all: List[Session] = Nil
    sessions.values.nn.forEach: session => all ::= session.nn
    all

  // ── who is told, and who is asked ────────────────────────────────────────────────────────

  private def say(tool: Text, message: Counsel, payload: Optional[Data] = Unset): Boolean =
    port.lay(false)(_.tell(tool, message, payload))

  // The tools which are told of the events of a document of a kind: whichever answers
  // anything of LSP's first for it, and whichever observes it. A tool which says its
  // configuration and no more is asked for that by the document's path, and is told nothing
  // of what is typed in it.
  private def audience(kind: Text): List[Text] =
    port.lay(Nil): counsels => counsels.registered.filter(follows(_, kind)).map(_.tool)

  private def follows(registration: Counselway.Registration, kind: Text): Boolean =
    registration.interests.stdlib.exists: interest =>
      interest.kinds.has(kind) && (answers(interest) || interest.role == Front.observer)

  // Whether an interest is in answering something an editor asks first: which the front's
  // own method, asked of whoever says configurations, is not.
  private def answers(interest: Interest): Boolean =
    interest.role == Front.primary && interest.method != Front.configuration

  // Whether a tool is given the configuration of a document of a kind: it has an interest
  // for that kind whose keys have it.
  private def configurable(registration: Counselway.Registration, kind: Text): Boolean =
    registration.interests.stdlib.exists: interest =>
      interest.kinds.has(kind) && interest.keys.has(Front.configuration)

  // Whether a tool says the configuration of a document of a kind.
  private def configures(registration: Counselway.Registration, kind: Text): Boolean =
    registration.interests.stdlib.exists: interest =>
      val says: Boolean = interest.role == Front.primary && interest.method == Front.configuration
      interest.kinds.has(kind) && says

  // The tool which answers a method first for a kind of document, and its interest.
  def primary(method: Text, kind: Text): Optional[(Text, Interest)] =
    port.let: counsels =>
      counsels.interested(method, Front.primary, kind).stdlib.headOption.getOrElse(Unset)

  // Whether any tool answers a method first, for any kind of document.
  def answered(method: Text): Boolean =
    port.lay(false): counsels =>
      counsels.registered.stdlib.exists: registration =>
        registration.interests.stdlib.exists: interest =>
          interest.method == method && interest.role == Front.primary

  // Whether any tool answers anything an editor asks first; and the same, once one does or
  // `patience` milliseconds have passed: an editor is told what can be answered when it
  // first asks, which may be a moment before the tool which was started for it has said so.
  // A tool which only says configurations answers nothing an editor asks.
  def answering: Boolean =
    port.lay(false): counsels =>
      counsels.registered.stdlib.exists(_.interests.stdlib.exists(answers(_)))

  def expect(patience: Long): Boolean =
    val limit: Long = java.lang.System.currentTimeMillis + patience
    while !answering && java.lang.System.currentTimeMillis < limit do Thread.sleep(20L)
    answering

  // ── a document's events ──────────────────────────────────────────────────────────────────

  private def open(session: Session, document: Document, tool: Text): Unit =
    val mirror: Mirror = document.mirror

    say
      ( tool,
        Counsel.Opened(session.name, document.path, document.kind, mirror.version, Unset),
        Counsels.payload(mirror.text) )

    . unit

  // An editor's text which is the file's is anchored to the file's digest, by which what is
  // said of the saved text is placed in it (§5.5).
  def opened(session: Session, uri: Text, language: Text, version: Int, text: Text): Unit =
    val path: Text = Front.path(uri)
    val same: Boolean = Front.stored(path).lay(false)(_ == text)
    val mirror: Mirror = Mirror(text, version, if same then Front.digest(text) else Unset)
    val document: Document = new Document(uri, path, Front.kind(uri, language), mirror)
    session.keep(document)
    audience(document.kind).each(open(session, document, _))
    configure(session, document)

  // The editor's text has changed. A change which is not of the text the mirror has means
  // the two have parted, which neither should: nothing is known of the document then, and
  // nothing more is said of it until it is opened again.
  def changed(session: Session, uri: Text, version: Int, edits: List[Edit]): Boolean =
    session.document(uri).lay(false): document =>
      val changed: Optional[Mirror] = document.update(_.changed(version, edits))

      changed.let: mirror =>
        audience(document.kind).each: tool =>
          say(tool, Counsel.Changed(session.name, document.path, version, edits))

        if mirror.findings > 0 then session.outlet.let(_.diagnostics(uri, mirror))

      changed.present

  def saved(session: Session, uri: Text): Unit =
    session.document(uri).let: document =>
      val digest: Text = Front.digest(document.mirror.text)

      document.update(_.saved(digest)).let: mirror =>
        audience(document.kind).each: tool =>
          say(tool, Counsel.Saved(session.name, document.path, mirror.version, digest))

    . unit

  def closed(session: Session, uri: Text): Unit =
    session.drop(uri).let: document =>
      audience(document.kind).each: tool => say(tool, Counsel.Closed(session.name, document.path))

    . unit

  // ── a document's configuration ───────────────────────────────────────────────────────────

  // Asks whichever tool says what a document of this kind is compiled with for this
  // document's configuration (§3.6), by its path. Nothing waits for the answer: the tool
  // says the configuration itself, as it does again whenever it changes, and that is heard
  // as anything a tool says is (`heard`). If nobody says one, or the tool knows nothing of
  // the path, the document has none, and whoever answers for it does without.
  private def configure(session: Session, document: Document): Unit =
    primary(Front.configuration, document.kind).let: (tool, interest) =>
      val id: Text = t"${session.name}/${asked.incrementAndGet().toString.tt}"
      val version: Int = document.mirror.version

      say
        ( tool,
          Counsel.Ask
            ( id, Front.configuration, session.name, document.path, version, Unset,
              interest.budget, Unset ) )

    . unit

  // A document's configuration has been said: it is kept, and given to each tool which
  // takes one, unless it is what was said before.
  private def configured
    ( tool: Text, session: Session, document: Document, said: Counsel.Configured )
  :   Unit =

    val current: Counsel.Configured = said.copy(session = session.name, path = document.path)

    if document.configured != current then
      document.configured = current

      port.let: counsels =>
        counsels.registered.each: registration =>
          if registration.tool != tool && configurable(registration, document.kind)
          then say(registration.tool, current)

      . unit

  // ── a request ────────────────────────────────────────────────────────────────────────────

  // Asks the tool which answers `method` first for the document, of its text at `version`,
  // and waits for what it says. `abandon` is given what stops the waiting, for whoever may
  // cancel the request to call.
  def ask
    ( session:  Session,
      document: Document,
      method:   Text,
      version:  Int,
      query:    Optional[Data]                    = Unset,
      abandon:  Optional[(() => Unit) => Unit]    = Unset )
  :   Outcome =

    primary(method, document.kind).lay(Outcome.Unanswered): (tool, interest) =>
      val id: Text = t"${session.name}/${asked.incrementAndGet().toString.tt}"
      val waiting: Awaited = Awaited(tool)
      awaited.put(id, waiting)

      val stop: () => Unit = () =>
        waiting.outcome.complete(Outcome.Refused(t"cancelled", t"")).unit

      abandon.let(_(stop))

      val message: Counsel =
        Counsel.Ask(id, method, session.name, document.path, version, Unset, interest.budget, Unset)

      try
        if !say(tool, message, query) then Outcome.Unanswered else
          val outcome: Outcome =
            try waiting.outcome.get(Front.patience, juc.TimeUnit.MILLISECONDS).nn
            catch case _: Exception => Outcome.Unanswered

          // Whoever stopped waiting, the tool is told that it need not go on.
          outcome match
            case Outcome.Answered(_, _, _, _) => ()
            case _                            => say(tool, Counsel.Cancel(id)).unit

          outcome
      finally awaited.remove(id).unit

  // ── what the tools say ───────────────────────────────────────────────────────────────────

  private def settle(id: Text, tool: Text, outcome: Outcome): Unit =
    Optional(awaited.get(id)).let: waiting =>
      if waiting.tool == tool then waiting.outcome.complete(outcome)

    . unit

  // A tool has registered, or has a new link in place of an older: it knows nothing of what
  // is open, and is told of each document it follows, as it is now (§3.9), and then of that
  // document's configuration, if it takes one and one is known. A tool which says
  // configurations is asked for that of each document which is open.
  private def registered(registration: Counselway.Registration): Unit =
    every.each: session =>
      session.documents.each: document =>
        if follows(registration, document.kind) then open(session, document, registration.tool)

        if configurable(registration, document.kind)
        then document.configured.let(say(registration.tool, _))

        if configures(registration, document.kind) then configure(session, document)

  // A tool's link has gone: what it was asked has failed, and what it published is
  // withdrawn.
  private def parted(tool: Text): Unit =
    awaited.forEach: (id, waiting) =>
      if waiting.nn.tool == tool then waiting.nn.outcome.complete(Outcome.Unanswered)

    every.each: session =>
      session.documents.each: document =>
        if document.mirror.findings > 0 then
          document.update(_.withdrawn(tool)).let: mirror =>
            session.outlet.let(_.diagnostics(document.uri, mirror))

  // The documents a tool speaks of: a session's, or every session's of that file.
  private def spoken(session: Optional[Text], path: Text): List[(Session, Document)] =
    val wanted: List[Session] =
      session.lay(every): name => Optional(sessions.get(name)).lay(Nil)(List(_))

    def held(session: Session): List[(Session, Document)] =
      session.located(path).lay(Nil): document => List((session, document))

    wanted.bind(held(_))

  private def heard(tool: Text, parcel: Liaison.Parcel): Unit = parcel.message match
    case Counsel.Answer(id, version, digest, _, _) =>
      settle(id, tool, Outcome.Answered(version, digest, parcel.payload, parcel.bulk))

    case Counsel.Failed(id, reason, detail) =>
      settle(id, tool, Outcome.Refused(reason, detail))

    case Counsel.Level(session, path, grade, version) =>
      spoken(session, path).each: (_, document) => document.level(grade, version)

    case Counsel.Publish(session, path, grade, version, digest, _) =>
      parcel.payload.let(Counsels.findings(_)).let: findings =>
        spoken(session, path).each: (session, document) =>
          document.update(_.published(tool, grade, version, digest, findings)).let: mirror =>
            session.outlet.let(_.diagnostics(document.uri, mirror))

      . unit

    case Counsel.Reopen(session, path) =>
      spoken(session, path).each: (session, document) => open(session, document, tool)

    case said: Counsel.Configured =>
      val session: Optional[Text] = if said.session == t"" then Unset else said.session

      spoken(session, said.path).each: (session, document) =>
        port.let(_.registration(tool)).let: registration =>
          if configures(registration, document.kind) then configured(tool, session, document, said)

    // What a document is compiled with is the front's own to ask for again, of whoever said
    // that it has changed: for one file, or for every document.
    case Counsel.Refresh(Front.configuration, session, path) =>
      val wanted: List[Session] = session.lay(every): name =>
        Optional(sessions.get(name)).lay(Nil)(List(_))

      wanted.each: session =>
        session.documents.each: document =>
          if path.lay(true)(_ == document.path) then configure(session, document)

    case Counsel.Refresh(aspect, session, _) =>
      session.lay(every) { name => Optional(sessions.get(name)).lay(Nil)(List(_)) }.each:
        session => session.outlet.let(_.refresh(aspect))

    case Counsel.Notice(importance, message, show) =>
      every.each: session => session.outlet.let(_.notice(importance, message, show))

    case _ =>
      ()
