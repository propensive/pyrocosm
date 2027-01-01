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

import scala.caps

// Excluded from the umbrella: `Control` (coaxial), which would outrank this package's own
// definitions, since a wildcard import beats a package member declared in another file.
import soundness.{Control as _, *}

import codepages.utf8Codepage
import dysasymptotics.linearAccess
import formatting.{compactJsonFormatting, compactCssFormatting}
import logging.silentLogging
import perihelion.Websocket.{Channel, Message}
import strategies.throwUnsafely

// The messages the frontend and its script exchange as JSON. Flat case classes, so the shape is
// plain for the script: a patch replaces the inner HTML of an element by id; an incoming message
// names a handle by id. A field's text is versioned by the script that edits it (see
// `Control.Field`): an `edit`, `submit` or `enter` says which version it is of, and a `value`
// passed on to another tab carries the version with it, so every tab numbers the text alike.
//
// A panel's content is numbered too, by the assignments of its cell: a `replace` of it says
// which it is, as the page it was first sent in does, and a `graft` — the nodes of its trees
// which changed, and no more — says which it is a change from (`base`), so that a tab which
// shows another asks for the whole of it (`repaint`) and is not left with a tree nobody drew.
case class Patch(kind: Text, id: Text, html: Text = t"", version: Int = 0, base: Int = 0)

case class Incoming
  ( kind:    Text,
    id:      Text = t"",
    text:    Text = t"",
    caret:   Int  = 0,
    index:   Int  = 0,
    version: Int  = 0,
    label:   Text = t"" )

// The answer to an `enter`: whether the text is incomplete, and the version of the text the
// decoration which says so was given for.
private[pyrocosm] case class Verdict(version: Int, incomplete: Boolean)

// The value each field's tabs are showing, by input id: the web's form of the terminal
// fixture's `published` watermark (see `CodeField`). A tab that types sends its text with
// every keystroke, and the cell it lands in wakes a patch to every tab — which, sent back to
// the tab it came from a few hundred milliseconds later, would replace whatever had been typed
// since with the older text. So what a tab sends is recorded as published before the cell is
// assigned, and the wake sends a value only when it is not the published one: the
// application's own writes (a field cleared after a submission, a completion accepted), which
// the tabs have yet to see.
private[pyrocosm] class Published:
  private val values: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()

  // Records what a tab has sent, which its page already shows.
  def publish(id: Text, text: Text): Unit = values.put(id, text)

  // Whether `text` is new to the tabs; if so, it is recorded as what they will show.
  def fresh(id: Text, text: Text): Boolean =
    val last = values.get(id)

    if last != null && last.nn == text then false else
      values.put(id, text)
      true

object WebFrontend:
  // The action an activity of this id opens with, if it is among `activities` and opens a view
  // of its own: what a link from another tool's card presses on arrival.
  def locate(activities: Sequence[Activity], id: Text): Optional[Action] =
    activities.seek(_.id == id).let: activity =>
      activity.destination match
        case Inline.Destination.Internal(action) => action
        case _                                   => Unset

  // The reader's purview travels in one cookie, as URL-encoded JSON, so that the page a browser
  // asks for is rendered under it before anything is scripted. Garbage reads as no cookie, and
  // an entry whose path is not a page of this application (root-absolute) is dropped, as it is
  // from a click: the browser's word for what it keeps is not trusted as a link.
  val cookieName: Text = t"pyro-purview"

  def cookie(purview: Purview): Text = purview.in[Json].show.urlEncode

  def purview(header: Text): Optional[Purview] =
    header.cut(t";").map(_.trim).seek(_.starts(t"$cookieName=")).let: pair =>
      safely(pair.skip(cookieName.length + 1).urlDecode.read[Json].as[Purview]).let: purview0 =>
        Purview(purview0.imports.filter(local(_)), purview0.bookmarks.filter(local(_)))

  private def local(entry: Purview.Entry): Boolean = entry.path.starts(t"/")

  // The script: the code blocks' own (the code module's, which a page of another kind serves
  // alone), then the frontend's, from this module's resources, as one file.
  lazy val script: Text =
    val stream = getClass.getResourceAsStream("/pyrocosm.js")
    val own: Text = if stream == null then t"" else new String(stream.nn.readAllBytes(), "UTF-8").tt
    t"${CodeScript.text}\n$own"

  // How long a session outlives its last tab, so a reload or a dropped connection resumes it.
  private val grace: Quantity[Seconds[1]] = 30.0*Second

  // How many patches a tab may fall behind before it is given up on, and how long a tab may be
  // silent (the script pings every twenty seconds) before it is presumed gone.
  private val backlog: Int = 256
  private val silence: Duration = 60.0*Second

  // A front-end for a page a command shows once and takes away — a presentation, or a page
  // served for a browser which records it — beside whatever the daemon serves. It has a
  // presence of its own, so that binding it and stopping it leave the process's own
  // (`Presence.shared`) alone, whose `web` is where the hub sends `/<tool>/`; it is at the
  // root of its own origin, under no prefix, and shows no other tool's activities. A `port`
  // of 0 is a free one, which `bound()` names once it is served. It is vouched pure, as a
  // front-end the daemon serves is, so that the command can keep it to stop it.
  def transient
    ( port:     Int                                      = 0,
      theme:    WebTheme                                 = WebTheme.default,
      fallback: Http.Request -> Optional[Http.Response]  = _ => Unset,
      language: Optional[Text]                           = Unset,
      styles:   Optional[Text]                           = Unset,
      scripts:  Optional[Text]                           = Unset )
    ( using monitor: Monitor, probate: Probate, errorPage: Httpd.ErrorPage )
  :   WebFrontend =

    caps.unsafe.unsafeAssumePure:
      WebFrontend(port, theme, fallback, Presence(), t"", language, styles, scripts)

// The web as a `Frontend`, in two modes. `run` shows one interface to every tab, which is how
// a Fume run is watched. `serve` opens an interface per page: each tab gets a session of its
// own, named in the page and by its socket, which is how a REPL is used; a session ends, with
// `Event.Closed`, once its last tab has been gone for a while. In both, every `Live` cell is
// bound to a wake that re-renders the element it belongs to and pushes the patch to the
// session's tabs, and every incoming message is checked against the handles its interface
// actually offers before it becomes an `Event`. Both serve until `stop()`.
// `styles` is a stylesheet of the application's own, served at `/styles.css` and linked by every
// page after Pyrocosm's, so that its rules prevail: a presentation in a site's colours and
// faces, say. `scripts` is a script of its own likewise, served at `/scripts.js` and run by
// every page after Pyrocosm's: what draws a moving backdrop behind a presentation, say.
// `fallback` answers any request the frontend does not (an application's own API, say); a
// request it declines is a 404. A `port` of 0 is a free port of the frontend's own, behind
// the machine's hub, which serves every tool's front-end under one origin. `prefix` is the path
// the application is seen under there (`/fume`, say; the presence's, which the tool's command
// line sets, unless given), empty at an origin's root: the pages name their paths under it, and
// a request may name it or not — a page reached through the hub and one reached directly are
// the same page — while every path the application sees (a `Located` event, the fallback's
// request, a purview's entries) is its own, without it. `language` is the one the user's
// configuration asks for, which a reader's own choice (a cookie) comes before and their
// browser's after: a page is opened for its `Audience`, and Pyrocosm's own words on it are in
// the nearest language it has.
class WebFrontend
  ( port:     Int,
    theme:    WebTheme = WebTheme.default,
    fallback: Http.Request => Optional[Http.Response] = _ => Unset,
    presence: Presence = Presence.shared,
    prefix:   Optional[Text] = Unset,
    language: Optional[Text] = Unset,
    styles:   Optional[Text] = Unset,
    scripts:  Optional[Text] = Unset )
  ( using monitor: Monitor, probate: Probate, errorPage: Httpd.ErrorPage )
extends pyrocosm.Frontend:

  private val stopped: juc.CountDownLatch = juc.CountDownLatch(1)

  // The port actually served on: `port`, or the free one taken for a port of 0.
  @caps.unsafe.untrackedCaptures
  @volatile
  private var listening: Int = port

  // Fulfilled once the front-end is served, with its port, or with nothing if it could not be.
  private val binding: Promise[Optional[Int]] = Promise()

  // The port the front-end is served on, which for a `port` of 0 is the free one it took:
  // waits until `run`, `serve` or `attend` (on another thread) has bound it, and is `Unset`
  // if the port could not be bound. So a caller which serves a page for itself asks here
  // where it is, and need not find a free port first.
  def bound(): Optional[Int] = binding.await()

  // The prefix in force: the one given, or the presence's.
  private def served: Text = prefix match
    case prefix: Text => prefix
    case _            => presence.prefix().or(t"")

  // A request's target as the application knows it: without the prefix, when it names it.
  private def strip(target: Text): Text =
    val base: Text = served

    if base.blank || target == base then (if base.blank then target else t"/")
    else if target.starts(t"$base/") || target.starts(t"$base?") then target.skip(base.length)
    else target

  private val counter: juca.AtomicInteger = juca.AtomicInteger(0)
  private val sessions: juc.ConcurrentHashMap[Text, Session] = juc.ConcurrentHashMap()

  @caps.unsafe.untrackedCaptures
  @volatile
  private var shared: Optional[Session] = Unset

  @caps.unsafe.untrackedCaptures
  @volatile
  private var opener: (Audience -> (Interface, Event -> Unit)) | Null = null

  // Who a request is from: the language its cookie keeps, then the configuration's, then
  // those its browser asks for.
  private def audience(cookies: Optional[Text], accepted: Optional[Text]): Audience =
    val chosen: List[Text] = cookies.let(Tongue.kept(_)).lay(List[Text]())(List(_))
    val configured: List[Text] = language.lay(List[Text]())(List(_))
    val asked: List[Text] = accepted.lay(List[Text]())(Tongue.accepted(_))
    Audience(chosen + configured + asked)

  def stop(): Unit = stopped.countDown()

  // The stylesheet every page links: the theme's, and the page features' own rules, which
  // depend on no interface, so an empty one serves to build it.
  private lazy val stylesheet: Text =
    PyrocosmPage(Interface(Nil, Nil), HtmlRenderer(), theme).css.show

  // The configuration page the menu bar links to: the same chrome, and for now a note on where
  // a tool's settings live. It has no session of its own, and is said in its reader's language.
  private def configuration(audience: Audience): Text =
    given locale: Locale[Tongue.Chrome] = audience.locale()
    val themeName: Text = theme.getClass.getSimpleName.nn.replace("$", "").nn.tt

    def entry(name: Text, value: Text): Block.Entry =
      Block.Entry(Inline.text(name), List(Block.paragraph(value)))

    val content: Sequence[Block] =
      Sequence
        ( Block.Heading(1, Inline.text(Phrases.configuration())),
          Block.paragraph(Phrases.unconfigurable()),
          Block.Record
            ( List
                ( entry(Phrases.port(), listening.toString.tt),
                  entry(Phrases.theme(), themeName),
                  entry(Phrases.languageSetting(), language.or(t"—")) ),
              Inline.text(Phrases.thisFrontend()) ) )

    val panel: Panel =
      Panel
        ( Panel.Id(t"configuration"),
          Panel.Role.Primary,
          Unset,
          Live(content),
          Panel.Priority.Essential )

    val interface = Interface(Inline.text(Phrases.configuration()), List(panel))
    val renderer: HtmlRenderer = HtmlRenderer(prefix = served, locale = locale)
    val page: PyrocosmPage =
      PyrocosmPage
        ( interface, renderer, theme, prefix = served, styled = styles.present,
          scripted = scripts.present )

    t"<!DOCTYPE html>${page.markup.show}"

  // One interface and the tabs showing it. The handler is vouched pure, as the terminal
  // frontend's is: it lives exactly as long as the session.
  private class Session(val id: Text, val interface: Interface, handle: Event -> Unit):
    // The reader's purview, when the interface is read under one: the interface's own to begin
    // with, the cookie's once a page is asked for, and the reader's toggles after that. The
    // renderer and the page are made for the purview of the moment, being cheap.
    @caps.unsafe.untrackedCaptures
    @volatile
    var purview: Purview = interface.purview.or(Purview())

    // Who the session's pages are read by: whoever last asked for one. A session of its own
    // has one reader; a shared one says Pyrocosm's words in the language of the last to open
    // it.
    @caps.unsafe.untrackedCaptures
    @volatile
    var audience: Audience = Audience(language.lay(List[Text]())(List(_)))

    def renderer: HtmlRenderer =
      HtmlRenderer(purview, served, audience.locale(interface.language))

    def page: PyrocosmPage =
      val session: Optional[Text] = if shared.present then Unset else id
      PyrocosmPage
        ( interface, renderer, theme, session, presence, served, styles.present, scripts.present )

    // The reader's purview, as a page request's cookie says it is; nothing, without one.
    def adopt(cookies: Optional[Text]): Unit =
      if interface.purview.present
      then cookies.let(WebFrontend.purview(_)).let: purview0 => purview = purview0

    // The purview has changed: every panel is shown again under it, the purview panel with it,
    // and the browser is told to keep it.
    private def refresh(): Unit =
      val renderer0: HtmlRenderer = renderer

      interface.panels.each(paint(_, true))
      broadcast(Patch(t"replace", t"pyro-purview", renderer0.purviewPanel.show))
      broadcast(Patch(t"cookie", t"", WebFrontend.cookie(purview)))

    // The wakes this session binds to the process-wide presence, to unbind — and no other
    // session's — when it closes.
    private val remoteWake: () -> Unit = caps.unsafe.unsafeAssumePure: () =>
      val html: Text = renderer.remoteActivities(presence.remote()).show
      broadcast(Patch(t"replace", t"pyro-activities-remote", html))

    private val peersWake: () -> Unit = caps.unsafe.unsafeAssumePure: () =>
      broadcast(Patch(t"replace", t"pyro-menubar-tools", renderer.toolLinks(presence.peers()).show))

    // Presses an action of this interface, as a click on its element would.
    def press(action: Action): Unit = handle(Event.Pressed(action))

    // Tells the application which page a tab opened or navigated to. The application answers,
    // as to a press, by setting its cells; `/` is a page like any other. The tabs are then told
    // which page the session shows, after the panels' own patches, which the cells' wakes sent
    // as they were set: the tab which asked (`from`, with the number it gave its asking) hears
    // that its page is shown, and stops waiting for it; any other, which the session has moved
    // without its asking, has its address follow.
    def locate(path: Text, from: Optional[Int] = Unset, asking: Int = 0): Unit =
      handle(Event.Located(path))
      from.let(tell(_, Patch(t"located", t"", path, asking)))
      broadcast(Patch(t"located", t"", path), from)
    private val tabs: juc.ConcurrentHashMap[Int, Tab] = juc.ConcurrentHashMap()
    private val published: Published = Published()

    @caps.unsafe.untrackedCaptures
    @volatile
    private var closed: Boolean = false

    // A tab: what sends to its socket, pumped by a thread of its own. A socket's conduit is
    // bounded, whether it is this front-end's own or the hub's, reached over a passage, and a
    // tab that dies without closing (a killed browser, a dropped network) stops draining it,
    // after which `send` blocks for good; pumped from the session's own thread, one such tab
    // would stall every patch to every tab. So the session only ever offers a patch to the
    // tab's queue, and a queue that fills — the pump is stuck — or a tab that has stopped
    // pinging is dropped. A stuck pump is abandoned rather than stopped: `Channel.stop`
    // takes the lock its blocked `send` holds.
    private class Tab(send: Text -> Unit):
      private val queue: juc.LinkedBlockingQueue[Text] =
        juc.LinkedBlockingQueue(WebFrontend.backlog)

      @caps.unsafe.untrackedCaptures
      @volatile
      var seen: Instant over Unix = now()

      @caps.unsafe.untrackedCaptures
      @volatile
      private var gone: Boolean = false

      private val pump: Thread = Thread(new Runnable:
        def run(): Unit =
          try while !gone do send(queue.take().nn)
          catch case _: Exception => ()
          finally gone = true)

      pump.setDaemon(true)
      pump.start()

      // Whether the patch was queued; a refusal means the tab has gone or its pump is stuck.
      def offer(text: Text): Boolean = !gone && queue.offer(text)

      def stop(): Unit =
        gone = true
        pump.interrupt()

    // A patch to every tab, or to every tab but the one a message came from; a tab which
    // refuses it, or which has been silent too long, has gone.
    def broadcast(patch: Patch, except: Optional[Int] = Unset): Unit =
      val text = patch.in[Json].show
      val moment: Instant over Unix = now()

      tabs.forEach: (connection, tab) =>
        if !except.lay(false)(_ == connection.nn) then
          if moment - tab.nn.seen > WebFrontend.silence || !tab.nn.offer(text)
          then detach(connection.nn)

    // A patch to one tab alone: the answer to something it asked.
    def tell(connection: Int, patch: Patch): Unit =
      val tab = tabs.get(connection)
      if tab != null && !tab.nn.offer(patch.in[Json].show) then detach(connection)

    // A value a tab has typed, or cleared on submitting: it is on that tab's page already, so
    // it is recorded as published before the cell is assigned — the wake then sends nothing —
    // and goes to the other tabs alone, which show the same session, with its version.
    private def publish(connection: Int, field: Control.Field, text: Text, version: Int): Unit =
      published.publish(field.input.id, text)
      field.value() = text
      broadcast(Patch(t"value", field.input.id, text, version), except = connection)

    // The figures the content has shown, each bound once: a figure appears whenever content
    // changes, and from then on repaints in place — one part, or the whole drawing — rather
    // than with its panel.
    private val figures: juc.ConcurrentHashMap[Text, Figure] = juc.ConcurrentHashMap()

    // A named method rather than a block lambda, which crashes the 3.9.0-p16 compiler inside
    // implicit search (`wildApprox` assertion) when it interpolates within a pattern match.
    private def figurePatch(figure: Figure, revision: Figure.Revision): Patch = revision match
      case Figure.Revision.Redraw(svg) =>
        Patch(t"replace", t"${figure.id}-svg", Figure.namespace(figure.id, svg))

      case Figure.Revision.Replace(part, markup) =>
        Patch(t"part", t"${figure.id}-$part", Figure.namespace(figure.id, markup))

    def bindFigures(blocks: Sequence[Block]): Unit =
      Figure.of(blocks).each: figure =>
        if figures.putIfAbsent(figure.id, figure) == null then
          figure.revision.bindWake: () =>
            figure.revision().let: revision => broadcast(figurePatch(figure, revision))

    // What the tabs were last sent of each panel's content, with the number of the assignment
    // of its cell which it was, by the id of the element it is in: what the next is a change
    // from. A panel is painted by one thread at a time, so that each change is from the last.
    private val sent: juc.ConcurrentHashMap[Text, (Sequence[Block], Int)] =
      juc.ConcurrentHashMap()

    private val painting: Object = Object()

    private def contentId(panel: Panel): Text = t"${HtmlRenderer.panelId(panel)}-content"

    private def whole(panel: Panel, content: Sequence[Block], serial: Int): Patch =
      Patch(t"replace", contentId(panel), renderer.blocks(content).show, serial)

    // A panel's content, sent to the tabs unless they were sent a later one: the nodes of its
    // trees which changed, where nothing else did, and otherwise — or when it is `repainted`,
    // under another purview — the whole of it. With no tab to send it to it is not rendered:
    // the page a tab is about to ask for has it, and says which it has.
    private def paint(panel: Panel, repainted: Boolean): Unit = painting.synchronized:
      val (content, serial) = panel.content.versioned
      val id: Text = contentId(panel)
      val before = sent.get(id)

      if repainted || before == null || before.nn(1) < serial then
        sent.put(id, (content, serial))

        if !tabs.isEmpty then
          val grafts: Optional[List[Graft]] =
            if repainted || before == null then Unset
            else Graft.between(before.nn(0), content, renderer)

          grafts.lay(broadcast(whole(panel, content, serial))): grafts =>
            broadcast(Patch(t"graft", id, grafts.in[Json].show, serial, before.nn(1)))

        bindFigures(content)

    // The whole of a panel's content as the tabs were last sent it, for a tab which was sent a
    // change from what it does not show: one which missed a patch, or was not yet there for it.
    private def repaint(connection: Int, id: Text): Unit = painting.synchronized:
      interface.panels.seek(contentId(_) == id).let: panel =>
        val state = sent.get(id)
        if state != null then tell(connection, whole(panel, state.nn(0), state.nn(1)))

    // What each cell repaints: the activities' holder, a panel's content, or a control's
    // holder. A panel's figures are bound after its content is sent, so a figure is on the page
    // before its revisions reach it.
    def bind(): Unit =
      interface.activities.bindWake: () =>
        val html: Text = renderer.activities(interface.activities()).show
        broadcast(Patch(t"replace", t"pyro-activities", html))

      presence.remote.bindWake(remoteWake)
      presence.peers.bindWake(peersWake)

      interface.panels.each: panel =>
        bindFigures(panel.content())

        sent.put(contentId(panel), panel.content.versioned)
        panel.content.bindWake: () => paint(panel, false)

      (interface.controls + interface.panels.bind(_.controls)).each:
        case Control.Field(input, _, value, decoration, _, _, history, revision) =>
          decoration.bindWake: () =>
            interface.fields.seek(_.input == input).let: field =>
              broadcast(Patch(t"replace", t"${input.id}-decoration", page.decoration(field).show))

              // A code field's script sets its own incomplete class, from the decoration's
              // state, for the version it is at; a textarea has it set here.
              field.kind match
                case Control.Field.Kind.Code(_) => ()

                case _ =>
                  val kind: Text = if field.decoration().incomplete then t"class" else t"unclass"
                  broadcast(Patch(kind, input.id, t"pyro-incomplete"))

          value.bindWake: () =>
            if published.fresh(input.id, value()) then broadcast(Patch(t"value", input.id, value()))

          revision.bindWake: () =>
            revision().let: proposal =>
              broadcast(Patch(t"revise", input.id, proposal.in[Json].show))

          history.bindWake: () => broadcast(Patch(t"history", input.id, history().in[Json].show))

        case Control.Button(_, action, enabled) =>
          enabled.bindWake: () =>
            broadcast(Patch(if enabled() then t"enable" else t"disable", action.id))

        case Control.Toggle(toggle, _, state) =>
          state.bindWake: () =>
            broadcast(Patch(if state() then t"check" else t"uncheck", toggle.id))

        case Control.Choice(choice, _, current) =>
          current.bindWake: () => broadcast(Patch(t"select", choice.id, current().toString.tt))

    // An incoming message, checked against the interface, becomes an event; any message at all
    // shows the tab it came from is alive.
    def receive(connection: Int, payload: Text): Unit =
      val tab = tabs.get(connection)
      if tab != null then tab.nn.seen = now()

      safely(payload.read[Json].as[Incoming]).let: incoming =>
        incoming.kind match
          case t"press" =>
            interface.actions.seek(_.id == incoming.id).let: action => handle(Event.Pressed(action))

          case t"edit" =>
            interface.fields.seek(_.input.id == incoming.id).let: field =>
              publish(connection, field, incoming.text, incoming.version)

              if field.notification == Control.Field.Notify.Keystrokes then
                handle(Event.Edited(field.input, incoming.text, incoming.caret, incoming.version))

          // The clearing of the field is an edit like any other, heard before the submission,
          // so whatever the application still had in flight for the text is overtaken.
          case t"submit" =>
            interface.fields.seek(_.input.id == incoming.id).let: field =>
              publish(connection, field, t"", incoming.version)

              if field.notification == Control.Field.Notify.Keystrokes
              then handle(Event.Edited(field.input, t"", 0, incoming.version))

              handle(Event.Submitted(field.input, incoming.text))

          // Enter pressed before the decoration of the latest edit reached the tab: the edit
          // itself was handled before this, on this connection, so the decoration is of the
          // text as the tab has it, and its verdict goes back to that tab alone.
          case t"enter" =>
            interface.fields.seek(_.input.id == incoming.id).let: field =>
              val decoration = field.decoration()
              val verdict: Text = Verdict(decoration.version, decoration.incomplete).in[Json].show
              tell(connection, Patch(t"verdict", field.input.id, verdict))

          // A click on a local link, or the browser's back and forward: the path is the
          // application's own, so nothing checks it.
          case t"locate" =>
            locate(incoming.text, connection, incoming.version)

          // A tab sent a change from content it does not show asks for the whole of it.
          case t"repaint" =>
            repaint(connection, incoming.id)

          case t"toggle" =>
            interface.toggles.seek(_.toggle.id == incoming.id).let: toggle =>
              toggle.state() = !toggle.state()
              handle(Event.Toggled(toggle.toggle, toggle.state()))

          case t"choose" =>
            interface.choices.seek(_.choice.id == incoming.id).let: choice =>
              choice.current() = incoming.index
              handle(Event.Chosen(choice.choice, incoming.index))

          case t"key" =>
            Keypresses.parse(incoming.text).let: keypress => handle(Event.Key(keypress))

          // An import toggle or a bookmark button: the frontend's own, answered without the
          // application, for an interface read under a purview.
          case t"import" =>
            if interface.purview.present && incoming.text.starts(t"/") then
              purview = purview.toggleImport(Purview.Entry(incoming.text, incoming.label))
              refresh()

          case t"bookmark" =>
            if interface.purview.present && incoming.text.starts(t"/") then
              purview = purview.toggleBookmark(Purview.Entry(incoming.text, incoming.label))
              refresh()

          // The script's keep-alive; answered so the connection sees traffic both ways.
          case t"ping" =>
            broadcast(Patch(t"pong", t""))

          case _ =>
            ()

    def attach(connection: Int, send: Text -> Unit): Unit = tabs.put(connection, Tab(send))

    // A tab has gone (it refused a patch, or fell silent); a per-page session ends once none is
    // left for the grace period. A tab that leaves silently is noticed at the next patch.
    def detach(connection: Int): Unit =
      val tab = tabs.remove(connection)
      if tab != null then tab.nn.stop()

      // A task may retain only what is durable, which the session is not: the check it runs
      // after the grace period is vouched pure, as the wakes above are.
      if tabs.isEmpty && shared.absent then
        val closeIfEmpty: () -> Unit =
          caps.unsafe.unsafeAssumePure: () => if tabs.isEmpty then close()

        async:
          snooze(WebFrontend.grace)
          closeIfEmpty()

        ()

    def close(): Unit = synchronized:
      if !closed then
        closed = true
        sessions.remove(id)
        presence.detach(interface)
        presence.remote.unbindWake(remoteWake)
        presence.peers.unbindWake(peersWake)
        interface.cells.each(_.unbindWakes())
        figures.values.nn.forEach: figure => figure.nn.revision.unbindWakes()
        handle(Event.Closed)

  // A session holds the monitor (for its grace timer) and its handler, both of which outlive
  // it; it is vouched pure so it can be kept and looked up.
  private def open(interface: Interface, handle: Event -> Unit): Session =
    val session: Session =
      caps.unsafe.unsafeAssumePure(new Session(Handles.fresh('s'), interface, handle))

    session.bind()
    sessions.put(session.id, session)
    presence.attach(interface)
    session

  // One interface for every tab.
  def run(interface: Interface)(handle: Event => Unit): Unit =
    shared = open(interface, caps.unsafe.unsafeAssumePure(handle))
    serving()

  // An interface per page, from `open`, each with its own handler. Both are vouched pure, as
  // `run`'s handler is: they live as long as the frontend serves.
  def serve[cap^](open: () => (Interface, Event ->{cap} Unit)): Unit =
    attend[cap] { (_: Audience) => open() }

  // The same, for an application whose matter is in several languages: `open` is told who the
  // page is for, and gives an interface in the language of theirs it has (`Audience.language`),
  // saying which (`Interface.language`) and which others there are (`Interface.languages`).
  // A reader who chooses another is given another page, and so another session.
  def attend[cap^](open: Audience => (Interface, Event ->{cap} Unit)): Unit =
    val open0: Audience -> (Interface, Event ->{cap} Unit) = caps.unsafe.unsafeAssumePure(open)

    val opener0: Audience -> (Interface, Event -> Unit) =
      caps.unsafe.unsafeAssumePure: (audience: Audience) =>
        val pair = open0(audience)
        (pair(0), caps.unsafe.unsafeAssumePure(pair(1)))

    opener = opener0
    serving()

  // The session a request is for: the shared one, the one its `session` parameter names, or,
  // for a page in per-page mode, a new one.
  private def sessionFor(target: Text, fresh: Boolean, audience: Audience = Audience())
  :   Optional[Session] =

    val query: Text = target.cut(t"?").at(Sec).or(t"")

    val named: Optional[Text] =
      query.cut(t"&").seek(_.starts(t"session=")).let(_.skip(t"session=".length))

    shared.or:
      named.let { id => Optional(sessions.get(id)) }.or:
        val open0 = opener

        if fresh && open0 != null then
          val (interface, handle) = open0(audience)
          this.open(interface, handle)
        else
          Unset

  // The activity of this id, among those a session of this frontend publishes, with the
  // action its internal destination names: what `/open?activity=<id>` presses. Only an
  // activity in view, and only its own action, is reachable this way.
  private def locate(id: Text): Optional[(Session, Action)] =
    val candidates: List[Session] = shared.lay(sessions.values.nn.to[List])(List(_))

    val located: List[Optional[(Session, Action)]] = candidates.map: session =>
      WebFrontend.locate(session.interface.activities(), id).let((session, _))

    located.seek(_.present).or(Unset)

  private def navigating(request: Http.Request): Boolean =
    request.textHeaders.exists: header =>
      header.key.lower == t"accept" && header.value.contains(t"text/html")

  // The answer to any request but a socket's: a page, the script, a stylesheet, a link from
  // another tool's card, or the fallback's. The request is whole, however it came: read from
  // this front-end's own server, or passed by the machine's hub.
  private def respond(request0: Http.Request): Http.Response =
    Locality.refusal(request0).or(admit(request0))

  private def admit(request0: Http.Request): Http.Response =
    val target: Text = strip(request0.target)
    val path: Text = target.cut(t"?").at(Prim).or(t"/")

    // What a request for a session none has is answered with.
    def unsessioned: Http.Response = Http.Response(Http.NotFound)(t"No session")

    // The page at a path: the session is told where it is before the page is rendered, so
    // that the first paint shows the right content, and the browser's own scroll to a
    // fragment finds its target.
    def header(name: Text): Optional[Text] =
      request0.textHeaders.seek(_.key.lower == name).let(_.value)

    def reader: Audience = audience(header(t"cookie"), header(t"accept-language"))

    def page(path: Text): Http.Response =
      val reader0: Audience = reader

      sessionFor(target, fresh = true, reader0).lay(unsessioned): session =>
        session.audience = reader0
        session.adopt(header(t"cookie"))
        session.locate(path)
        val html: Text = t"<!DOCTYPE html>${session.page.markup.show}"

        Http.Ok
          ( List(Http.Header(t"content-type", t"text/html; charset=utf-8")),
            Http.Body.Fixed(html.in[Data]) )

    path match
      // A link from another tool's card: presses the activity's action here, and sends the
      // browser to the page which shows it — the shared one, or the session's own.
      case t"/open" =>
        val query: Text = target.cut(t"?").at(Sec).or(t"")

        val id: Optional[Text] =
          query.cut(t"&").seek(_.starts(t"activity=")).let(_.skip(t"activity=".length))

        def unknown: Http.Response = Http.Response(Http.NotFound)(t"No such activity")

        id.let(locate(_)).lay(unknown): (session, action) =>
          session.press(action)

          val target: Text =
            if shared.present then t"$served/" else t"$served/?session=${session.id}"

          Http.Response(Http.SeeOther, location = target)()

      case t"/" | t"/index.html" => page(t"/")

      case t"/pyrocosm.js" =>
        Http.Ok
          ( List(Http.Header(t"content-type", t"text/javascript; charset=utf-8")),
            Http.Body.Fixed(WebFrontend.script.in[Data]) )

      case t"/pyrocosm.css" =>
        Http.Ok
          ( List(Http.Header(t"content-type", t"text/css; charset=utf-8")),
            Http.Body.Fixed(stylesheet.in[Data]) )

      // The application's own sheet, where it has one, which its pages link after
      // Pyrocosm's.
      case t"/styles.css" if styles.present =>
        Http.Ok
          ( List(Http.Header(t"content-type", t"text/css; charset=utf-8")),
            Http.Body.Fixed(styles.or(t"").in[Data]) )

      case t"/scripts.js" if scripts.present =>
        Http.Ok
          ( List(Http.Header(t"content-type", t"text/javascript; charset=utf-8")),
            Http.Body.Fixed(scripts.or(t"").in[Data]) )

      case t"/config" =>
        Http.Ok
          ( List(Http.Header(t"content-type", t"text/html; charset=utf-8")),
            Http.Body.Fixed(configuration(reader).in[Data]) )

      // A socket is opened by `connect`, for whoever carries it: this path, asked for as a
      // page, is no request for one.
      case t"/socket" =>
        Http.Response(Http.BadRequest)(t"Not a socket")

      // Any other path is the fallback's; declined, it is a page of the application if a
      // browser is navigating to it (which the `Accept` header says), as a local destination
      // which was bookmarked, or reloaded, or opened in a new tab. What is not a page is for
      // the application to say, in the content it shows. A request for anything else — a
      // favicon, a crawler — is not found, and opens no session.
      case _ =>
        // The fallback sees the application's own path too; the copy is vouched pure as the
        // original was.
        val request1: Http.Request =
          if target == request0.target then request0
          else
            caps.unsafe.unsafeAssumePure:
              Http.Request
                ( request0.method,
                  request0.version,
                  request0.host,
                  target,
                  request0.textHeaders,
                  request0.body )

        fallback(request1).or:
          if navigating(request0) then page(path) else Http.Response(Http.NotFound)(t"Not found")

  // A tab's socket, for the session its target names: the number the tab is known by, once the
  // session has been told how to send to it. Nothing, where the target names no session.
  private def connect(target: Text, send: Text -> Unit): Optional[(Session, Int)] =
    sessionFor(strip(target), fresh = false).let: session =>
      val id: Int = counter.incrementAndGet()
      session.attach(id, send)
      (session, id)

  // This front-end as the hub reaches it, with no server of its own: a request is answered as
  // one read from a socket would be, and a browser's socket is a tab of the session it names,
  // heard until the browser goes. It lives as long as the front-end serves, and is vouched
  // pure, as the front-end is.
  private val mount: Mount = caps.unsafe.unsafeAssumePure:
    new Mount.Socketed:
      def answer(request: Mount.Request): Mount.Response =
        Mounts.response(respond(Mounts.request(request)))

      def open(request: Mount.Request, socket: Mount.Socket): Optional[Mount.Listener] =
        val send: Text -> Unit = caps.unsafe.unsafeAssumePure((text: Text) => socket.send(text))

        // The listener lives as long as the tab, and is vouched pure as the session is.
        def listener(session: Session, id: Int): Mount.Listener =
          caps.unsafe.unsafeAssumePure:
            new Mount.Listener:
              def receive(text: Text): Unit = session.receive(id, text)
              def closed(): Unit = session.detach(id)

        connect(request.target, send).let(listener(_, _))

  // Whether the front-end is served by the machine's hub, with no server of its own: one on
  // port 0 under the presence's prefix. One given a port is served there, and one given a
  // prefix of its own (`transient`) is at the root of an origin of its own.
  private def mounting: Boolean = port == 0 && prefix.absent

  private def serving(): Unit =
    if !mounting then direct() else
      presence.mount(Mount.served, mount)

      try
        // Until it is stopped; or until the hub turns out to be one which reaches a front-end
        // by its port alone, when it is served on one as well.
        while !presence.direct() && !stopped.await(250L, juc.TimeUnit.MILLISECONDS) do ()
        if stopped.getCount > 0L then direct() else binding.offer(Unset)
      finally
        presence.unmount(Mount.served)
        sessions.values.nn.forEach: session => session.nn.close()
        shared = Unset
        opener = null
        binding.offer(Unset)

  // Serves on a port of the front-end's own, until it is stopped.
  private def direct(): Unit =
    listening = if port == 0 then Port[Tcp]().number else port
    presence.web() = listening

    def answer(using connection: Http.Connection): Http.Response^{connection} =
      val request0: Http.Request = caps.unsafe.unsafeAssumePure(summon[Http.Request])
      val target: Text = strip(request0.target)

      // A socket is refused here as a page is in `respond`: a browser opens one for any page.
      if target.cut(t"?").at(Prim).or(t"/") != t"/socket" || !Locality.admitted(request0)
      then respond(request0)
      else
        // The key is the client's to send: a request to upgrade without one is a bad request.
        def keyless: Http.Response = Http.Response(Http.BadRequest)(t"No Sec-WebSocket-Key")
        def unsessioned: Http.Response = Http.Response(Http.NotFound)(t"No session")

        sessionFor(target, fresh = false).lay(unsessioned): session =>
          safely(Websocket.key(request0)).lay(keyless): (key: Text) =>
            Http.Response:
              val id = counter.incrementAndGet()

              // As flame's web front-end: the handler is vouched pure, the request sealed, and
              // the websocket's tracked captures discarded so it can be the response body.
              val handler: Message -> coaxial.Control[Unit] =
                caps.unsafe.unsafeAssumePure: (message: Message) =>
                  message match
                    case Message.Text(payload) => session.receive(id, payload)
                    case _                     => ()

                  coaxial.Control.Continue(())

              val handle0: (state: Unit) ?=> Message -> coaxial.Control[Unit] = handler
              val ws = Websocket(request0, key, (), (message: Message) => message, handle0)
              val channel: Channel = caps.unsafe.unsafeAssumePure(ws.channel)

              val send: Text -> Unit =
                caps.unsafe.unsafeAssumePure((text: Text) => channel.send(Message.Text(text)))

              session.attach(id, send)
              ws.asInstanceOf[Websocket[Message, Unit]]

    // The server is under no supervisor, and is stopped through its handle below: a `supervise`
    // block which ended while it was stopping would wait for it to stop accepting connections,
    // having cancelled the task which was to close its socket.
    val unsupervised: Monitor =
      caps.unsafe.unsafeAssumePure:
        caps.unsafe.unsafeDiscardUses(soundness.unsupervised.orphanMonitor)
    // Whoever waits to hear where it is bound is told, or told that it is not: a promise
    // once fulfilled keeps what it was first offered.
    try
      val service = SocketServer(listening).handle(answer)(using unsupervised, probate)
      binding.offer(listening)

      try stopped.await()
      finally
        service.cancel()
        presence.web() = Unset
        sessions.values.nn.forEach: session => session.nn.close()
        shared = Unset
        opener = null
    finally binding.offer(Unset)
