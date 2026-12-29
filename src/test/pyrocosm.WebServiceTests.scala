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

import soundness.*

import codepages.utf8Codepage
import httpBackends.javaNetHttp
import internetAccess.online
import logging.silentLogging
import probates.cancelProbate
import strategies.throwUnsafely
import threads.platformThreads
import webserverErrorPages.minimalErrorPage

// A tool's web front-end as the daemon serves it (`WebService`), and the one a command serves
// for itself (`WebFrontend.transient`): what is called when, what each leaves alone, and that
// each session is ticked by itself.
object WebServiceTests extends Suite(m"Pyrocosm web service tests"):
  def run(): Unit =
    def interface(title: Text): Interface =
      Interface
        ( Inline.text(title),
          List
            ( Panel
                ( Panel.Id(t"main"), Panel.Role.Primary, Unset,
                  Live(Sequence(Block.paragraph(title))), Panel.Priority.Essential ) ) )

    def waiting(attempts: Int)(condition: => Boolean)(using Monitor): Boolean =
      if condition then true else if attempts <= 0 then false else
        snooze(0.1*Second)
        waiting(attempts - 1)(condition)

    // What the front-end on `port` answers at `path`, asked until it answers at all.
    def fetch(port: Int, path: Text, attempts: Int = 50)(using Monitor): Optional[Text] =
      safely(t"http://127.0.0.1:${port.show}$path".as[HttpUrl].fetch().receive[Text]).or:
        if attempts <= 0 then Unset else
          snooze(0.1*Second)
          fetch(port, path, attempts - 1)

    suite(m"Hooks"):
      test(m"a serving is set up, then started, and stopped once, by whichever comes first"):
        supervise:
          val log: Atomic.Ref[List[Text]] = Atomic(List[Text]())

          def note(text: Text): Unit =
            log.ere(text :: _)
            ()

          val port: Int = Port[Tcp]().number

          val service: Tool.Web =
            WebService.prepared
              ( setup    = { note(t"setup"); 7 },
                fallback = (state: Int, request: Http.Request) =>
                  if request.target != t"/state" then Unset else Http.Response(Http.Ok)(state.show),
                started  = (port: Int) => note(t"started"),
                stopped  = () => note(t"stopped") ):
              (state: Int, audience: Audience) =>
                note(t"open $state")
                WebService.Session(interface(t"Hooks"), _ => ())

          val serving = async(service.serve(port, _ => Unset))
          val page: Optional[Text] = fetch(port, t"/")
          val state: Optional[Text] = fetch(port, t"/state")
          service.stop()
          safely(serving.await(5.0*Second))
          service.stop()

          (page.lay(false)(_.contains(t"Hooks")), state, log().reverse)

      . assert(_ == (true, t"7", List(t"setup", t"started", t"open 7", t"stopped")))

      test(m"a shared interface is opened once, for every tab"):
        supervise:
          val opened: juca.AtomicInteger = juca.AtomicInteger(0)
          val ticks: juca.AtomicInteger = juca.AtomicInteger(0)
          val port: Int = Port[Tcp]().number

          val service: Tool.Web = WebService.shared(every = 0.05*Second): () =>
            opened.incrementAndGet()

            WebService.Session
              ( interface(t"Shared"), _ => (), () => { ticks.incrementAndGet(); () } )

          val serving = async(service.serve(port, _ => Unset))
          val pages: List[Optional[Text]] = List(fetch(port, t"/"), fetch(port, t"/"))
          val ticked: Boolean = waiting(50)(ticks.get > 2)
          service.stop()
          safely(serving.await(5.0*Second))

          ( pages.map(_.lay(false)(_.contains(t"Shared"))),
            pages.map(_.lay(false)(_.contains(t"session="))), opened.get, ticked )

      . assert(_ == (List(true, true), List(false, false), 1, true))

    suite(m"Ticking"):
      test(m"a session whose tick does not return does not stop another's"):
        supervise:
          val opened: juca.AtomicInteger = juca.AtomicInteger(0)
          val stuck: juca.AtomicInteger = juca.AtomicInteger(0)
          val ticks: juca.AtomicInteger = juca.AtomicInteger(0)
          val release: juc.CountDownLatch = juc.CountDownLatch(1)
          val port: Int = Port[Tcp]().number

          val service: Tool.Web = WebService(every = 0.05*Second): () =>
            val tick: () => Unit =
              if opened.incrementAndGet() > 1 then () => { ticks.incrementAndGet(); () } else () =>
                stuck.incrementAndGet()
                release.await()

            WebService.Session(interface(t"Ticking"), _ => (), tick)

          val serving = async(service.serve(port, _ => Unset))
          fetch(port, t"/")
          val blocked: Boolean = waiting(50)(stuck.get == 1)
          fetch(port, t"/")
          val ticked: Boolean = waiting(50)(ticks.get > 2)
          val still: Int = stuck.get
          release.countDown()
          service.stop()
          safely(serving.await(5.0*Second))

          (opened.get, blocked, ticked, still)

      . assert(_ == (2, true, true, 1))

    suite(m"A transient front-end"):
      test(m"it says which port it bound, and leaves the shared presence alone"):
        supervise:
          val before: Optional[Int] = Presence.shared.web()
          Presence.shared.web() = 1

          val frontend: WebFrontend = WebFrontend.transient()
          val serving = async(frontend.run(interface(t"Transient")) { _ => () })
          val port: Optional[Int] = frontend.bound()
          val page: Optional[Text] = port.let(fetch(_, t"/"))
          val during: Optional[Int] = Presence.shared.web()
          frontend.stop()
          safely(serving.await(5.0*Second))
          val after: Optional[Int] = Presence.shared.web()
          Presence.shared.web() = before

          ( port.lay(false)(_ > 1), page.lay(false)(_.contains(t"Transient")), during, after,
            frontend.bound() == port )

      . assert(_ == (true, true, 1, 1, true))

      test(m"one which cannot bind its port says that it has none"):
        supervise:
          val first: WebFrontend = WebFrontend.transient()
          async(first.run(interface(t"First")) { _ => () })
          val port: Int = first.bound().or(0)
          val second: WebFrontend = WebFrontend.transient(port)
          val failing = async(safely(second.run(interface(t"Second")) { _ => () }))
          val bound: Optional[Int] = second.bound()
          first.stop()
          second.stop()
          safely(failing.await(5.0*Second))
          (port > 0, bound)

      . assert(_ == (true, Unset))
