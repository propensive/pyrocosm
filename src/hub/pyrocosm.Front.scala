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
  // them; that something it was given should be asked for again; something to show the
  // user, or to log; and how far work which no request asked for has got, on a token which
  // is the front's own. Each returns at once.
  trait Outlet:
    def diagnostics(uri: Text, mirror: Mirror): Unit
    def refresh(aspect: Text): Unit
    def notice(importance: Text, message: Text, show: Boolean): Unit

    def activity(token: Text, title: Text, permille: Optional[Int], stage: Text, done: Boolean)
    :   Unit

  object Progress:
    private val creating: Int = 0
    private val begun: Int = 1
    private val refused: Int = 2

    // One piece of work, as an editor has been told of it: whether its token is being made,
    // is made, or was refused; what was last said of it while its token was being made; and
    // whether it ended then.
    private final class Shown:
      val phase: juca.AtomicInteger = juca.AtomicInteger(creating)
      val ended: juca.AtomicBoolean = juca.AtomicBoolean(false)

      val latest: juca.AtomicReference[Optional[(Optional[Int], Text)]] =
        juca.AtomicReference(Unset)

  // What one editor is shown of work which no request asked for (§3.8): a build, a run.
  // The editor makes a token before anything is reported on it, which it is asked to do,
  // and may refuse; so the first that is said of a piece of work has the token made and the
  // work begun, on a task of its own, and what is said meanwhile is kept, the latest of it,
  // until that is done. What is said after it is reported at once, and the work's end ends
  // it. Work the editor would make no token for is not spoken of again.
  //
  // What the editor is in fact sent is the subclass's: `create` waits for the editor's
  // answer, and the rest return at once.
  abstract class Progress:
    private val shown: juc.ConcurrentHashMap[Text, Progress.Shown] = juc.ConcurrentHashMap()

    protected def create(token: Text): Boolean

    protected def begin
      ( token: Text, title: Text, percentage: Optional[Int], message: Optional[Text] )
    :   Unit

    protected def report(token: Text, percentage: Optional[Int], message: Optional[Text]): Unit
    protected def finish(token: Text): Unit

    // Does `work` on a task of its own.
    protected def detached(work: () => Unit): Unit

    // How many pieces of work the editor is being shown, or is being asked to show.
    def under: Int = shown.size

    private def percentage(permille: Optional[Int]): Optional[Int] =
      permille.let: permille => (permille/10).max(0).min(100)

    private def message(stage: Text): Optional[Text] = if stage == t"" then Unset else stage

    def activity(token: Text, title: Text, permille: Optional[Int], stage: Text, done: Boolean)
    :   Unit =

      val first: Progress.Shown = Progress.Shown()
      val before: Progress.Shown | Null = shown.putIfAbsent(token, first)

      // The token is made, and the work begun on it; then what was said meanwhile is said.
      def make(): Unit =
        val made: Boolean = try create(token) catch case _: Exception => false

        first.synchronized:
          if !made then
            if first.ended.get() then shown.remove(token, first).unit
            else first.phase.set(Progress.refused)
          else
            begin(token, title, percentage(permille), message(stage))
            val kept: Optional[(Optional[Int], Text)] = Optional(first.latest.get())
            kept.let: (permille, stage) => told(token, permille, stage)

            if first.ended.get() then
              finish(token)
              shown.remove(token, first).unit
            else
              first.phase.set(Progress.begun)

      // What is said of work whose token is made, or is being made, or was refused.
      def later(before: Progress.Shown): Unit = before.synchronized:
        before.phase.get() match
          case Progress.begun =>
            if !done then told(token, permille, stage) else
              finish(token)
              shown.remove(token, before).unit

          case Progress.refused =>
            if done then shown.remove(token, before).unit

          case _ =>
            if done then before.ended.set(true) else before.latest.set((permille, stage))

      // Work which is over before anything was shown of it is not shown.
      if before != null then later(before)
      else if done then shown.remove(token, first).unit
      else detached(make)

    private def told(token: Text, permille: Optional[Int], stage: Text): Unit =
      report(token, percentage(permille), message(stage))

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

  // The work which tools have said is under way and not that it is done: by the front's
  // own token for it, the tool whose work it is and its title.
  private val working: juc.ConcurrentHashMap[Text, (Text, Text)] = juc.ConcurrentHashMap()

  // The files no editor has open of which a tool has findings, each as the file then was:
  // a build file which cannot be read is the cause of what is wrong with every source of
  // its build, and is seldom the document an editor has open.
  private val apart: juc.ConcurrentHashMap[Text, Mirror] = juc.ConcurrentHashMap()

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

  // The tools which are given a document's text, and each change to it: whichever answers
  // for it, and whichever observes it and asks for its text. A tool which observes and
  // does not is told that the document is opened, saved and closed, and nothing of what
  // is typed in it.
  private def readers(kind: Text): List[Text] =
    port.lay(Nil): counsels => counsels.registered.filter(reads(_, kind)).map(_.tool)

  private def reads(registration: Counselway.Registration, kind: Text): Boolean =
    registration.interests.stdlib.exists: interest =>
      val observes: Boolean = interest.role == Front.observer && interest.text
      interest.kinds.has(kind) && (answers(interest) || observes)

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

    val text: Optional[Data] =
      if !readers(document.kind).has(tool) then Unset else Counsels.payload(mirror.text)

    say
      ( tool,
        Counsel.Opened(session.name, document.path, document.kind, mirror.version, Unset),
        text )

    . unit

  // An editor's text which is the file's is anchored to the file's digest, by which what is
  // said of the saved text is placed in it (§5.5).
  def opened(session: Session, uri: Text, language: Text, version: Int, text: Text): Unit =
    val path: Text = Front.path(uri)
    val same: Boolean = Front.stored(path).lay(false)(_ == text)
    val mirror: Mirror = Mirror(text, version, if same then Front.digest(text) else Unset)
    val document: Document = new Document(uri, path, Front.kind(uri, language), mirror)
    session.keep(document)
    apart.remove(path)
    audience(document.kind).each(open(session, document, _))
    configure(session, document)

  // The editor's text has changed. A change which is not of the text the mirror has means
  // the two have parted, which neither should: nothing is known of the document then, and
  // nothing more is said of it until it is opened again.
  def changed(session: Session, uri: Text, version: Int, edits: List[Edit]): Boolean =
    session.document(uri).lay(false): document =>
      val changed: Optional[Mirror] = document.update(_.changed(version, edits))

      changed.let: mirror =>
        readers(document.kind).each: tool =>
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

  // A tool's link has gone: what it was asked has failed, what it published is withdrawn,
  // and the work it said was under way is over, as far as anybody will be told.
  private def parted(tool: Text): Unit =
    awaited.forEach: (id, waiting) =>
      if waiting.nn.tool == tool then waiting.nn.outcome.complete(Outcome.Unanswered)

    working.forEach: (token, work) =>
      if work.nn(0) == tool && working.remove(token.nn, work.nn) then
        every.each: session =>
          session.outlet.let(_.activity(token.nn, work.nn(1), Unset, t"", true))

    every.each: session =>
      session.documents.each: document =>
        if document.mirror.findings > 0 then
          document.update(_.withdrawn(tool)).let: mirror =>
            session.outlet.let(_.diagnostics(document.uri, mirror))

    apart.forEach: (path, mirror) =>
      val left: Mirror = mirror.nn.withdrawn(tool)

      if left.findings != mirror.nn.findings then
        if left.findings == 0 then apart.remove(path.nn) else apart.put(path.nn, left)
        every.each: session => session.outlet.let(_.diagnostics(Front.uri(path.nn), left))

  // What a tool has found in the saved text of a file which no editor has open is shown to
  // every editor, as it would be in a document: where it is in the file as it is on disk,
  // which is the text the tool read if its digest is the file's. Findings of any other text
  // are of a file which has been written since, and are left out. A tool's findings take
  // the place of its earlier ones, and those of another tool are kept while the file is
  // unchanged.
  private def unopened
    ( tool: Text, path: Text, grade: Grade, digest: Text, findings: Findings )
  :   Unit =

    Front.stored(path).let: text =>
      if Front.digest(text) == digest then
        val before: Optional[Mirror] =
          Optional(apart.get(path)).let: kept => if kept.anchor(digest).present then kept else Unset

        val kept: Mirror = before.or(Mirror(text, 0, digest))

        kept.published(tool, grade, Unset, digest, findings).let: mirror =>
          if mirror.findings == 0 then apart.remove(path) else apart.put(path, mirror)
          every.each: session => session.outlet.let(_.diagnostics(Front.uri(path), mirror))

    . unit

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
        val documents: List[(Session, Document)] = spoken(session, path)

        documents.each: (session, document) =>
          document.update(_.published(tool, grade, version, digest, findings)).let: mirror =>
            session.outlet.let(_.diagnostics(document.uri, mirror))

        if documents.nil && session.absent && version.absent then
          digest.let(unopened(tool, path, grade, _, findings))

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

    // Work which no request asked for (§3.8) is shown to every editor, on a token which is
    // the front's: the tool's own, after the tool's name, so that two tools' are two.
    case Counsel.Activity(token, title, permille, stage, done) =>
      val own: Text = t"$tool/$token"
      if done then working.remove(own).unit else working.put(own, (tool, title)).unit
      every.each: session => session.outlet.let(_.activity(own, title, permille, stage, done))

    case _ =>
      ()
