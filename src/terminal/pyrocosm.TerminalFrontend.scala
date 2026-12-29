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
import java.util.concurrent.atomic as juca
import java.util.concurrent.locks as jucl

import scala.caps

import soundness.{Control as _, Status as _, *}

import dysasymptotics.linearSize
import gigantism.Every

// An input stream over the console's own, which profanity's `interactive` closes when a session
// ends. Under an Ethereal daemon the console's stdin is the client's socket, so closing it would
// end the connection, and nothing the application printed after the session (a report, say)
// would reach the terminal. Closing this stream instead *detaches* it: a reader blocked in it
// returns end-of-input, which is what the session's key pump needs to finish, and the stream
// beneath stays open for the rest of the invocation. Reads poll for available input so that a
// detach can interrupt them; the interval is short enough not to be felt.
private class Detachable(underlying: ji.InputStream) extends ji.InputStream:
  @volatile
  private var detached: Boolean = false

  def read(): Int =
    while !detached && underlying.available() == 0 do jucl.LockSupport.parkNanos(1000000L)
    if detached then -1 else underlying.read()

  override def read(array: scala.Array[Byte] | Null, offset: Int, length: Int): Int =
    if length == 0 then 0 else
      val first = read()

      if first < 0 then -1 else
        array.nn(offset) = first.toByte
        var count = 1

        while count < length && !detached && underlying.available() > 0 do
          array.nn(offset + count) = underlying.read().toByte
          count += 1

        count

  override def available(): Int = if detached then 0 else underlying.available()
  override def close(): Unit = detached = true

object TerminalFrontend:
  // Soundness gives a `Keypress` no `Discernible` of its own, and a map of shortcuts is keyed
  // by one. A keypress is told apart by its rendering, from which it parses back, and not by
  // derivation: a variant's field is a union of other variants and of letters, for which the
  // derivation finds no instance but the one being defined, so a derived given is defined as
  // itself, and overflows the stack of whoever first asks for it.
  given keypressDiscernible: Keypress is Discernible = Discernible.by[Keypress](_.show)

// The terminal as a `Frontend`: the interface's panels are arranged into an Ultimatum form and
// conducted on the terminal until the user leaves with Escape, Ctrl+C or Ctrl+D, or the
// application calls `stop`. The frontend drives Ultimatum's `Form` itself rather than through
// `conduct`, for three things `conduct` cannot do: it owns the event iterator, so Tab reaches a
// code field (as Ctrl+Tab) and Shift+Tab moves focus instead; it owns the animation timer, so
// at most one is ever armed (Ultimatum's form re-arms after every refresh and forgets the
// pending one on any application redraw, which would leak a timer per `Live` assignment); and
// an inline session runs in cycles, each ending by committing a transcript's settled entries
// to the scrollback and starting a fresh block with the rest.
//
// Given a registry of `jobs`, a fullscreen session shows its running jobs in the band, after
// the interface's own activities, and without any which is one of those by its id: how a board
// shows what else the daemon is doing (`Boards.show`).
class TerminalFrontend
  ( occupancy: Optional[Tui.Occupancy] = Unset,
    theme:     TerminalTheme           = TerminalTheme.default,
    jobs:      Optional[Jobs]          = Unset )
  ( using console:     Console,
          monitor:     Monitor,
          probate:     Probate,
          environment: Environment,
          features:    Every[Terminal.Feature],
          tactic:      Tactic[Terminal.Error],
          metric:      Text is Measurable,
          hyphenation: Hyphenation,
          tableStyle:  Table.Style,
          gauging:     Gauging,
          glyphs:      Gaugeable.Glyphs,
          anchoring:   Tui.Block.Anchoring,
          growth:      Tui.Block.Growth,
          shrink:      Tui.Block.Shrink )
extends Frontend:

  // The running session's event spool, for `stop` to end; and whether `stop` has been called,
  // for a `run` that has not yet started (or is between starting and binding the spool).
  @caps.unsafe.untrackedCaptures
  private var spool: Optional[Relay[Terminal.Event]] = Unset

  // An atomic cell rather than a `var`: a task spawned by `run` consults it, and a task may
  // retain a plain value where it may not retain the frontend itself.
  private val stopped: juca.AtomicBoolean = juca.AtomicBoolean(false)

  def stop(): Unit = synchronized:
    stopped.set(true)
    spool.let(_.stop())

  def run(interface: Interface)(handle: Event => Unit): Unit =
    val renderer = TerminalRenderer(theme)
    Presence.shared.attach(interface)

    import TerminalFrontend.keypressDiscernible

    val shortcuts: Map[Keypress, Action] =
      interface.shortcuts.map: (shortcut: Shortcut) => shortcut.keypress -> shortcut.action
      . to[Map]

    // Declared shortcuts fire their action; everything else reaches the application as it is.
    def dispatch0(event: Event): Unit = event match
      case Event.Key(keypress) =>
        shortcuts(keypress).lay(handle(event)): action => handle(Event.Pressed(action))

      case other =>
        handle(other)

    // The fixtures live in a pane tree, which must stay pure; the handler they call is vouched
    // pure once here, as ultimatum does for the wakes its `Reading` cells hold.
    val dispatch: Event -> Unit = caps.unsafe.unsafeAssumePure(dispatch0)

    // Every fixture, with the cells whose assignment should repaint it, and the panel it shows.
    val session = Session()
    var bindings: Sequence[(Live[?], Refreshable, Optional[Panel])] = Sequence()

    def register[fixture <: Refreshable](fixture: fixture, panel: Optional[Panel], cells: Live[?]*)
    :   fixture =

      cells.each: (cell: Live[?]) => bindings = bindings :+ (cell, fixture, panel)
      fixture

    def control(control: Control): Tui.Pane = control match
      case button: Control.Button =>
        val focus = ButtonFocus(button, renderer, dispatch, session)
        val fixture = register(focus, Unset, button.enabled)
        val width: Int = fixture.measure(0)(0)
        val sizing =
          Tui.Sizing(0.0, minWidth = width, maxWidth = width, minHeight = 1, maxHeight = 1)
        Tui.Pane.Widget(sizing, fixture)

      case toggle: Control.Toggle =>
        val focus = ToggleFocus(toggle, renderer, dispatch, session)
        val fixture = register(focus, Unset, toggle.state)
        val width: Int = fixture.measure(0)(0)
        val sizing =
          Tui.Sizing(0.0, minWidth = width, maxWidth = width, minHeight = 1, maxHeight = 1)
        Tui.Pane.Widget(sizing, fixture)

      case choice: Control.Choice =>
        val focus = ChoiceFocus(choice, renderer, dispatch, session)
        val fixture = register(focus, Unset, choice.current)
        Tui.Pane.Widget(Tui.Sizing(), fixture)

      case field: Control.Field =>
        val fixture =
          register
            ( CodeField(field, renderer, dispatch, session),
              Unset,
              field.value,
              field.decoration,
              field.revision )

        Tui.Pane.Widget(Tui.Sizing(), fixture)

    // The session reads the console through a detachable stdin (see `Detachable`).
    val stdio0: Stdio =
      Stdio
        ( console.stdio.out,
          console.stdio.err,
          Detachable(console.stdio.in),
          console.stdio.termcap )

    // The running session's spool again, for the trap below, which may keep a cell and may
    // not keep the frontend: set while a session is on the terminal, and at no other time.
    val live: juca.AtomicReference[Optional[Relay[Terminal.Event]]] = juca.AtomicReference(Unset)

    // The terminal's own trap takes every signal there is, for as long as the invocation
    // lasts, and puts it on its spool, where a form passes over all but a resize. A trap set
    // later is asked first, so an interrupt would reach nothing which was watching for it
    // (`Attend.watch`), while the session ran or after it. So the terminal is given only what
    // is its own, and only while its session is on the terminal: a resize, or a continuing
    // after a stop, as they come; and the interrupt, which is the user leaving, as Ctrl+C is.
    // The launcher leaves the interrupt key with the terminal until a key is first read, so a
    // Ctrl+C typed at a session which has read none arrives as this signal and not as a key:
    // both leave. Every other signal, and every signal once the session is over, is for the
    // traps set before this one.
    given consoleSession: Console = new Console:
      val stdio: Stdio = stdio0

      override def trap(handler: PartialFunction[profanity.Signal, Signal.Response]): Unit =
        console.trap:
          case signal@profanity.Signal(Interrupt.Winch | Interrupt.Cont, _, _, _)
          if live.get.nn.present =>
            handler(signal)

          case profanity.Signal(Interrupt.Int, _, _, _) if live.get.nn.present =>
            live.get.nn.let(_.put(Keypress.Ctrl('C')))
            Signal.Response.Accept

    if stopped.get then handle(Event.Closed) else interactive: terminal ?=>
      synchronized:
        spool = terminal.events
        if stopped.get then terminal.events.stop()

      live.set(terminal.events)

      val columns = terminal.columns.or(80)
      val rows = terminal.rows.or(24)
      val plan = TerminalArrangement.plan(interface, columns, rows)

      val mode: Tui.Occupancy = interface.hints[hints.terminal.Occupancy] match
        case hints.terminal.Occupancy.Inline     => Tui.Occupancy.Inline
        case hints.terminal.Occupancy.Fullscreen => Tui.Occupancy.Fullscreen

        case _ =>
          occupancy.or:
            if interface.panels.size > 1 && interface.panels.all(_.role != Panel.Role.Transcript)
            then Tui.Occupancy.Fullscreen
            else Tui.Occupancy.Inline

      val inlined: Boolean = mode == Tui.Occupancy.Inline

      // A panel is its content, with its own controls stacked beneath. An inline transcript is
      // passive, windowed on what is committed.
      def widget(panel: Panel): Tui.Pane =
        val maxRows: Optional[Int] = panel.hints[hints.terminal.MaxRows].let(_.rows)

        // A prompt's content is never focused (its keys belong to its controls); an inline
        // transcript is passive too, and windowed on what is committed.
        val passive: Boolean = panel.role match
          case Panel.Role.Prompt     => true
          case Panel.Role.Transcript => inlined
          case _                     => false

        val fixture: Refreshable =
          if passive then
            val windowed: Boolean = inlined && panel.role == Panel.Role.Transcript
            val fixture0 = PassiveFixture(() => panel.content(), renderer, session, windowed)
            register(fixture0, panel, panel.content)
          else
            register(PanelFixture(panel, renderer, dispatch, session), panel, panel.content)

        val content = Tui.Pane.Widget(Tui.Sizing(maxHeight = maxRows), fixture)

        if panel.controls.nil then content
        else ultimatum.stack((content :: panel.controls.map(control).map(_.weight(0.0)))*)

      // The title row, in a fullscreen session only: an inline block sits in the scrollback,
      // where a title would be repeated by every commit.
      val title: Optional[Tui.Pane] =
        if inlined || interface.title.nil then Unset
        else
          val fixture = TextFixture(List(e"$Bold(${renderer.phrase(interface.title)})"))
          Tui.Pane.Widget(Tui.Sizing(0.0, minHeight = 1, maxHeight = 1), fixture)

      val toolbar: Optional[Tui.Pane] =
        if interface.controls.nil then Unset
        else
          val spacer = ultimatum.panel(0.0, minWidth = 1, maxWidth = 1) { () }

          val items = interface.controls.bind: (control0: Control) =>
            List(control(control0), spacer)

          strip(items*).weight(0.0)

      // The activities as a band of gauges beneath the matter, in a fullscreen session only:
      // zero rows while there are none. An inline block has no band, as a title has no row.
      // The gauges are one group, so each is on the row beneath the last, with its bar in the
      // same columns.
      //
      // With a registry, its running jobs follow the interface's own, and the band is kept,
      // to be repainted when a job changes as when an activity of the interface's does.
      var band: Optional[Refreshable] = Unset

      val activities: Optional[Tui.Pane] =
        if inlined then Unset
        else
          def shown(): Sequence[Activity] =
            val own: Sequence[Activity] = interface.activities()
            jobs.lay(own)(_.beside(own))

          val fixture =
            register
              ( PassiveFixture(() => Activity.band(shown()), renderer, session, false),
                Unset,
                interface.activities )

          band = fixture
          Tui.Pane.Widget(Tui.Sizing(0.0), fixture).weight(0.0)

      val pane =
        TerminalArrangement.build
          ( interface,
            plan,
            title,
            toolbar,
            activities,
            widget,
            () => session.hiding,
            spaced = inlined )

      // Whether the current inline cycle is ending to commit transcript entries. The cycle is
      // ended by this sentinel on the spool, which the frontend's iterator stops at: stopping
      // the spool itself would end the form without the redraw queued just before.
      val committing: juca.AtomicBoolean = juca.AtomicBoolean(false)
      val sentinel: Terminal.Event = Keypress.EscapeSeq('\u0000')

      // The animation timer: one at most, whatever the form asks, and none from a cycle that
      // has ended (a stale wake would arm a second timer in the next cycle).
      val generation: juca.AtomicInteger = juca.AtomicInteger(0)
      val armed: juca.AtomicBoolean = juca.AtomicBoolean(false)

      // One redraw pending at a time: a cell assigned a thousand times before the form gets
      // to paint queues one `Redraw`, not a thousand, so a keypress behind it waits for one
      // repaint. The flag clears as the form takes the redraw, so a later assignment queues
      // the next.
      val pending: juca.AtomicBoolean = juca.AtomicBoolean(false)

      def redraw(): Unit =
        if pending.compareAndSet(false, true) then terminal.events.put(Terminal.Info.Redraw)

      val scheduleWake: Long => Unit = (delay: Long) =>
        if armed.compareAndSet(false, true) then
          val current = generation.get

          async:
            snooze((delay + 16).toDouble*Milli(Second))
            armed.set(false)
            if generation.get == current then terminal.events.put(Terminal.Info.Redraw)

          ()

      // A cell's assignment marks its fixture, which is what makes the form paint it, and
      // wakes the form. For an inline transcript with newly settled entries, the wake ends the
      // cycle instead: the form's last frame is the entries to commit alone (every other
      // fixture hides), and the form finishes the block with them in the scrollback.
      def wake(fixture: Refreshable, panel: Optional[Panel]): () => Unit = () =>
        fixture.mark()

        val transcript: Boolean = panel.lay(false): panel =>
          inlined && panel.role == Panel.Role.Transcript

        // The transcript as it stands, read once: its settled entries, and all.
        val (settled: Int, entries: Int) = panel.lay((0, 0)): panel =>
          if !transcript then (0, 0) else
            val content: Sequence[Block] = panel.content()
            (Actions.settled(content), content.size)

        val cycling: Boolean = settled > session.frozen && !session.hiding

        // A transcript with fewer entries than are committed has been cleared: the cycle ends,
        // and the next starts on a cleared screen and scrollback.
        if transcript && entries < session.frozen && committing.compareAndSet(false, true) then
          session.resetting = true
          terminal.events.put(sentinel)
        else if cycling && committing.compareAndSet(false, true) then
          session.upto = settled
          session.hiding = true
          terminal.events.put(Terminal.Info.Redraw)
          terminal.events.put(sentinel)
        else
          redraw()

      bindings.each: (binding: (Live[?], Refreshable, Optional[Panel])) =>
        binding(0).bindWake(wake(binding(1), binding(2)))

      // The registry outlives the session, and other sessions are bound to it too, so the
      // wake which repaints the band when a job changes is kept, to be unbound alone when this
      // session ends.
      val jobsWake: Optional[() -> Unit] = jobs.let: (jobs: Jobs) =>
        band.let: (band: Refreshable) =>
          caps.unsafe.unsafeAssumePure(wake(band, Unset))

      // The settled entries of an inline transcript, for a replay after a resize.
      def settledEntries: Int =
        interface.panels.seek(_.role == Panel.Role.Transcript)
        . let: (panel: Panel) => Actions.settled(panel.content())
        . or(0)

      // A resize reflows the committed scrollback unpredictably, so an inline session replays:
      // once the size has settled (a drag fires many events), the cycle ends, the screen and
      // scrollback are cleared, and the settled entries are committed again at the new width.
      // Meanwhile each event clears the screen and resets the block, so a drag shows a blank
      // screen rather than frames painted against a geometry that no longer holds, and a
      // keystroke in the meantime draws cleanly from the top; the form never sees the event.
      val resizes: juca.AtomicInteger = juca.AtomicInteger(0)

      // The running cycle's root, for a resize to reset. Typed exclusively, since `reset` is an
      // update; null between cycles (cast, as a `var` of a capability type is written throughout
      // Soundness, since `Null` cannot be united with a tracked type); and each cycle's root is
      // vouched pure as it is stored, since a capability made in `cycle` may not flow out to
      // here. The resize that resets it runs on the cycle's own thread, from `events()`.
      @volatile var inlineRoot: Tui.Block^ = null.asInstanceOf[Tui.Block^]

      // The flag as a local: the resize task below may retain the cell, but not the frontend.
      val halted: juca.AtomicBoolean = stopped

      def resized(): Unit =
        terminal.stdio.print(t"\u001b[2J\u001b[H")
        if inlineRoot != null then inlineRoot.reset()
        val current = resizes.incrementAndGet()

        async:
          snooze(150.0*Milli(Second))

          if resizes.get == current && !halted.get && committing.compareAndSet(false, true) then
            session.replaying = true
            terminal.events.put(sentinel)

        ()

      // The form's events, with Tab given to a focused fixture that claims it (as Ctrl+Tab, which
      // the form passes on), Shift+Tab moving focus in its place, and the commit sentinel ending
      // the iteration, so the form returns.
      def events(): murmuration.Iterator[Terminal.Event] =
        val underlying: murmuration.Iterator[Terminal.Event]^ = terminal.eventIterator()

        // The iterator holds the monitor (a resize schedules a replay), which outlives the form
        // that drains it; vouched pure so the form can take it.
        caps.unsafe.unsafeAssumePure(new murmuration.Iterator[Terminal.Event]:
          private var event: Terminal.Event = Terminal.Info.Redraw
          private var ended: Boolean = false

          def current: Terminal.Event = event

          update def advance(): Boolean =
            if ended || stopped.get then false else underlying.next() match
              case next: Terminal.Event =>
                // The redraw is being taken: the next assignment may queue another.
                if next == Terminal.Info.Redraw then pending.set(false)

                next match
                  // An inline session's resize is handled here, not by the form.
                  case _: Terminal.Info.WindowSize if inlined =>
                    resized()
                    advance()

                  case _ if next == sentinel =>
                    ended = true
                    false

                  case _ =>
                    event = translate(next)
                    true

              case _ =>
                ended = true
                false

          private def translate(event: Terminal.Event): Terminal.Event = event match
            case Keypress.Tab =>
              val focused = session.focused

              if focused != null && focused.claimsTab then Keypress.Ctrl(Keypress.Tab)
              else Keypress.Tab

            case Keypress.Shift(Keypress.Tab) => Keypress.Tab

            case Keypress.Escape =>
              val focused = session.focused

              if focused != null && focused.claimsEscape then Keypress.Ctrl(Keypress.Escape)
              else Keypress.Escape

            case other                        => other)

      val formWake: () => Unit = () => terminal.events.put(Terminal.Info.Redraw)

      try
        jobs.let { jobs => jobsWake.let(jobs.all.bindWake(_)) }

        mode match
          case Tui.Occupancy.Fullscreen =>
            // The alternate screen's sequences are written to the terminal's `Stdio`, which is
            // what the feature takes: the terminal itself is left to the form.
            given stdio: Stdio = terminal.stdio

            caps.unsafe.unsafeAssumeSeparate:
              profanity.terminalFeatures.alternateScreenFeature:
                val root = Tui.Screen(terminal)
                root.cursor(false)

                try Tui.Form(root, mode, pane, formWake, 0, 0, scheduleWake).run(events())
                finally root.finish()

          case Tui.Occupancy.Inline =>
            // A cycle ends when the user leaves, `stop` is called, or a commit is due: the
            // form's last frame then holds exactly the entries to commit, the form's own
            // `finish` leaves them in the scrollback, and the next cycle starts a fresh block
            // below with the rest. Redraws are neither throttled nor debounced (`conduct`
            // coalesces resizes), so the commit's redraw, queued just before the form's end,
            // is painted rather than deferred past it.
            def cycle(): Unit =
              inlineRoot =
                caps.unsafe.unsafeAssumePure(Tui.Block(terminal)(using anchoring, growth, shrink))

              Tui.Form(inlineRoot, mode, pane, formWake, 0, 0, scheduleWake).run(events())

              if committing.get && !stopped.get then
                generation.incrementAndGet()

                if session.replaying then
                  // Cleared, then the settled entries as one commit cycle (a frame painted
                  // once, so a transcript taller than the screen scrolls cleanly into the
                  // scrollback), then the rest and the prompt as usual.
                  terminal.stdio.print(t"\u001b[2J\u001b[3J\u001b[H")
                  session.frozen = 0
                  session.replaying = false
                  val settled = settledEntries

                  if settled > 0 then
                    session.upto = settled
                    session.hiding = true
                    terminal.events.put(Terminal.Info.Redraw)
                    terminal.events.put(sentinel)
                  else
                    committing.set(false)
                else if session.resetting then
                  terminal.stdio.print(t"\u001b[2J\u001b[3J\u001b[H")
                  session.frozen = 0
                  session.resetting = false
                  committing.set(false)
                else
                  session.frozen = session.upto
                  session.hiding = false
                  committing.set(false)

                cycle()

            cycle()
      finally
        live.set(Unset)
        Presence.shared.detach(interface)
        interface.cells.each(_.unbindWakes())
        jobs.let { jobs => jobsWake.let(jobs.all.unbindWake(_)) }
        synchronized { spool = Unset }

      handle(Event.Closed)
