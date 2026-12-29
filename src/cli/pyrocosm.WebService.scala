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

import soundness.*

import webserverErrorPages.minimalErrorPage

// A tool's web front-end as the daemon serves it, the way every tool serves one: a
// `WebFrontend` on the port, with a session for every tab (`open` gives each its interface and
// its handler), each driven by a ticker of its own a few times a second for as long as it is
// open, which is what notices a change the daemon made meanwhile; one session's slow tick
// holds up no other's. `stop` ends it from another invocation, so the frontend is vouched
// pure. The port `0` means the hub's origin, under `/<tool>/`, which `Tool.address` names. A
// tool whose matter is in several languages opens its sessions with `attending`, which says
// who each is for; the `language` setting is the one a reader has unless they choose another.
//
// A tool which has something to do when its front-end starts and stops — to announce it, say —
// gives `started`, which is told the port asked for (`0` for the hub's) before anything is
// served, and `stopped`, which is called once for each `started`: as `stop` is called, before
// the front-end is told to stop, or when the serving ends by itself. One which shares
// something between its sessions for as long as it is served makes it with `prepared`, once
// per serving and before `started`; and one which shows every tab the same interface opens it
// with `shared`.
object WebService:
  // One tab's session: its interface, its handler, and what the ticker does for it.
  case class Session(interface: Interface, handle: Event => Unit, tick: () => Unit = () => ())

  // One serving, which `stop` reaches from another invocation: `stopped` is called once for
  // it, by whichever of `stop` and the serving's own end comes first, so that the end of a
  // serving which was stopped, coming after the next has started, takes nothing of the next's
  // away.
  private class Serving(frontend: WebFrontend, stopped: () -> Unit):
    private val ended: Atomic[Boolean] = Atomic(false)

    def end(): Unit = if !ended.swap(true) then stopped()

    def stop(): Unit =
      end()
      frontend.stop()

  // `fallback` answers the requests the front-end does not — an API the same origin serves.
  def apply
    ( port0:    Int                                           = 0,
      every:    Duration                                      = 0.25*Second,
      fallback: Http.Request -> Optional[Http.Response]       = _ => Unset,
      started:  Int -> Unit                                   = _ => (),
      stopped:  () -> Unit                                    = () => () )
    ( open: () -> Session )
  :   Tool.Web =

    attending(port0, every, fallback, started, stopped) { (_: Audience) => open() }

  def attending
    ( port0:    Int                                           = 0,
      every:    Duration                                      = 0.25*Second,
      fallback: Http.Request -> Optional[Http.Response]       = _ => Unset,
      started:  Int -> Unit                                   = _ => (),
      stopped:  () -> Unit                                    = () => () )
    ( open: Audience -> Session )
  :   Tool.Web =

    service[Unit]
      ( port0, every, started, stopped, () => (), (_: Unit) => fallback, false,
        (_: Unit, audience: Audience) => open(audience) )

  // One interface for every tab, opened once for each serving and ticked for as long as it is
  // served: how something which is the same for everyone who watches it is shown.
  def shared
    ( port0:    Int                                           = 0,
      every:    Duration                                      = 0.25*Second,
      fallback: Http.Request -> Optional[Http.Response]       = _ => Unset,
      started:  Int -> Unit                                   = _ => (),
      stopped:  () -> Unit                                    = () => () )
    ( open: () -> Session )
  :   Tool.Web =

    service[Unit]
      ( port0, every, started, stopped, () => (), (_: Unit) => fallback, true,
        (_: Unit, _: Audience) => open() )

  // A front-end whose sessions share something made once for each serving: `setup` makes it,
  // before `started` and before anything is served, under the serving's own monitor, and both
  // the fallback and the opener of each session are given it.
  def prepared[state]
    ( setup:    (Monitor, Probate) ?-> state,
      port0:    Int                                           = 0,
      every:    Duration                                      = 0.25*Second,
      fallback: (state, Http.Request) -> Optional[Http.Response] =
        (_: state, _: Http.Request) => Unset,
      started:  Int -> Unit                                   = _ => (),
      stopped:  () -> Unit                                    = () => () )
    ( open: (state, Audience) -> Session )
  :   Tool.Web =

    new Service[state](port0, every, started, stopped, setup, fallback, false, open)

  private def service[state]
    ( port0:    Int,
      every:    Duration,
      started:  Int -> Unit,
      stopped:  () -> Unit,
      setup:    () -> state,
      fallback: state -> Http.Request -> Optional[Http.Response],
      shared:   Boolean,
      open:     (state, Audience) -> Session )
  :   Tool.Web =

    new Service[state]
      ( port0, every, started, stopped, setup(),
        (state: state, request: Http.Request) => fallback(state)(request), shared, open )

  private class Service[state]
    ( port0:    Int,
      every:    Duration,
      started:  Int -> Unit,
      stopped:  () -> Unit,
      setup:    (Monitor, Probate) ?-> state,
      fallback: (state, Http.Request) -> Optional[Http.Response],
      shared:   Boolean,
      open:     (state, Audience) -> Session )
  extends Tool.Web:
    def port: Int = port0

    @scala.caps.unsafe.untrackedCaptures
    @volatile
    private var serving: Optional[Serving] = Unset

    def serve(port: Int)(using Monitor, Probate): Unit = serve(port, _ => Unset)

    override def serve(port: Int, settings: Text => Optional[Text])(using Monitor, Probate)
    :   Unit =

      val language: Optional[Text] =
        settings(t"language").let: (code: Text) => if Tongue.valid(code) then code else Unset

      val state: state = setup
      val over: Atomic[Boolean] = Atomic(false)

      val running: WebFrontend =
        scala.caps.unsafe.unsafeAssumePure:
          WebFrontend(port, fallback = fallback(state, _), language = language)

      val current: Serving = Serving(running, stopped)

      // A session is ticked by a task of its own, from when it opens until it closes or the
      // serving ends, so that a tick which takes long — a whole check, say — delays only the
      // next tick of the same session. What it gives is set once the session has closed.
      def ticking(session: Session): Atomic[Boolean] =
        val closed: Atomic[Boolean] = Atomic(false)

        async:
          while !closed() && !over() do
            session.tick()
            snooze(every)

        closed

      serving = current
      started(port)

      try
        if shared then
          val session: Session = open(state, Audience(language.lay(List[Text]())(List(_))))
          ticking(session)
          running.run(session.interface)(session.handle)
        else
          running.attend: (audience: Audience) =>
            val session: Session = open(state, audience)
            val closed: Atomic[Boolean] = ticking(session)

            // The handler lives as long as the session; vouched pure, as the frontend's are.
            val handle: Event -> Unit = scala.caps.unsafe.unsafeAssumePure: (event: Event) =>
              event match
                case Event.Closed => closed() = true
                case _            => ()

              session.handle(event)

            (session.interface, handle)
      finally
        over() = true
        current.end()

    def stop(): Unit = serving.let(_.stop())
