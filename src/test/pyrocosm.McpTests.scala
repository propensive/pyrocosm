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

import soundness.{Job as _, Service as _, Status as _, *}

import codepages.utf8Codepage
import errorDiagnostics.emptyDiagnostics
import internetAccess.online
import logging.silentLogging
import probates.cancelProbate
import strategies.throwUnsafely
import threads.platformThreads

// A tool's MCP server, as a tool declares one: a tool, and a resource.
object Greeter extends Mcp.Server():
  class Session() extends Mcp.Session
  def initialize(): Session = new Session()

  def name: Text = t"greeter"
  def description: Text = t"Greets whoever asks"
  def version: Semver = t"1.0.0".as[Semver]
  def prompts: List[Mcp.Prompt] = Nil

  @tool
  @about("Greets someone by name")
  def greet(name: Text, greeting: Optional[Text]): Text = t"${greeting.or(t"Hello")}, $name"

  @resource("greeter://notes")
  @about("What the greeter has to say for itself")
  def notes: Text = t"The greeter greets."

// A tool's MCP server made from the one every tool's is: it has the four tools every daemon
// answers, each by overriding it, a registry of its own for the test, and a tool of its own.
object Based extends McpServer(t"based"):
  val kept: Jobs = Jobs()
  val called: java.util.concurrent.atomic.AtomicInteger =
    java.util.concurrent.atomic.AtomicInteger(0)

  def description: Text = t"A server made from the one every tool's is"
  def release: Text = t"1.2.3"
  override def registry: Jobs = kept
  override def daemon(): McpServer.Daemon = super.daemon()
  override def jobs(): List[McpServer.Job] = super.jobs()
  override def job(id: Text): List[McpServer.Job] = super.job(id)
  override def cancel(id: Text): Boolean = super.cancel(id)

  @tool
  @about("What only this tool answers")
  def own(): Text = t"its own"

// The service every tool serves its MCP server by, against a server as a tool declares one.
object McpTests extends Suite(m"Pyrocosm MCP tests"):
  private case class Served
    ( bound:    Boolean,
      session:  Boolean,
      tools:    Optional[Text],
      greeted:  Optional[Text],
      notes:    Optional[Text],
      missing:  Int,
      released: Boolean )

  private def await(attempts: Int)(condition: => Boolean)(using Monitor): Unit =
    if attempts > 0 && !condition then
      snooze(0.1*Second)
      await(attempts - 1)(condition)

  def run(): Unit =
    val service: McpService = McpService(Greeter)

    def request(method: Http.Method, path: Text, session: Optional[Text], body: Text)
    :   Http.Request =

      val headers: List[Http.Header] =
        List
          ( Http.Header(t"content-type", t"application/json"),
            Http.Header(t"accept", t"application/json, text/event-stream") ) +
          session.lay(Nil: List[Http.Header]): id => List(Http.Header(t"mcp-session-id", id))

      Http.Request(method, 1.1, Loopback.loopback, path, headers, Loopback.spring(body.in[Data]))

    def rpc(id: Int, method: Text, params: Text): Text =
      t"""{"jsonrpc":"2.0","id":$id,"method":"$method","params":$params}"""

    val client: Text = t"""{"name":"test","version":"0"}"""

    val versioned: Text =
      t"""{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":$client}"""

    val initialize: Text = rpc(1, t"initialize", versioned)

    suite(m"The service"):
      test(m"it serves on the port it is given, which a tool need not name"):
        (service.keyword, service.port, service.always, service.bound)

      . assert(_ == (t"mcp", 0, true, Unset))

      // On the port 0 the service binds none: it is a mount of the process, which the machine's
      // hub answers for, and which answers a request for its path as its own server would.
      val mounted: (Boolean, Boolean, Optional[Text], Boolean) = supervise:
        val before: Boolean = Presence.shared.mounted(Mount.mcp).absent
        async(service.serve(0, _ => Unset))
        await(50)(Presence.shared.mounted(Mount.mcp).present)

        val headers: List[(Text, Text)] =
          List
            ( (t"content-type", t"application/json"),
              (t"accept", t"application/json, text/event-stream") )

        val asked: Mount.Request = Mount.Request(t"POST", t"/mcp", headers, initialize.in[Data])

        val answered: Optional[Text] =
          Presence.shared.mounted(Mount.mcp).let(_.answer(asked)).let(_.body.utf8)

        val unbound: Boolean = service.bound.absent
        service.stop()
        await(50)(Presence.shared.mounted(Mount.mcp).absent)
        (before, unbound, answered, Presence.shared.mounted(Mount.mcp).absent)

      test(m"asked for port 0, it binds none, and is mounted for the hub to answer for"):
        (mounted(0), mounted(1), mounted(2).let(_.contains(t"protocolVersion")), mounted(3))

      . assert(_ == (true, true, true, true))

      val served: Served = supervise:
        async(service.serve(Port[Tcp]().number, _ => Unset))
        await(50)(service.bound.present)
        val port: Int = service.bound.or(0)

        def post(session: Optional[Text], body: Text): Optional[Http.Response] =
          Loopback.exchange(port, request(Http.Post, t"/mcp", session, body))

        val session: Optional[Text] =
          post(Unset, initialize)
          . let(_.textHeaders.seek(_.key.lower == t"mcp-session-id").let(_.value))
          . or(Unset)

        val tools: Optional[Text] =
          post(session, rpc(2, t"tools/list", t"{}")).let(Loopback.text(_))

        val greet: Text = t"""{"name":"greet","arguments":{"name":"Fury"}}"""

        val greeted: Optional[Text] =
          post(session, rpc(3, t"tools/call", greet)).let(Loopback.text(_))

        val notes: Optional[Text] =
          post(session, rpc(4, t"resources/read", t"""{"uri":"greeter://notes"}"""))
          . let(Loopback.text(_))

        val missing: Int =
          Loopback.exchange(port, request(Http.Post, t"/other", session, initialize))
          . let(_.status.code).or(0)

        service.stop()
        await(50)(service.bound.absent)

        Served(port != 0, session.present, tools, greeted, notes, missing, service.bound.absent)

      test(m"given a port, it serves there and says which"):
        served.bound

      . assert(_ == true)

      test(m"a session is opened, and the server's tool is listed with its optional parameter"):
        ( served.session,
          served.tools.let(_.contains(t""""greet"""")),
          served.tools.let(_.contains(t""""greeting"""")) )

      . assert(_ == (true, true, true))

      test(m"the tool is called without its optional parameter"):
        served.greeted.let(_.contains(t"Hello, Fury"))

      . assert(_ == true)

      test(m"the resource is read"):
        served.notes.let(_.contains(t"The greeter greets."))

      . assert(_ == true)

      test(m"nothing but the server's path is answered, and stopping releases the port"):
        (served.missing, served.released)

      . assert(_ == (404, true))

    suite(m"The server every tool's is made from"):
      val based: McpService = McpService(Based)

      def call(body: Text): Optional[Text] =
        based.answer(request(Http.Post, t"/mcp", Unset, initialize)).let: opened =>
          val session: Optional[Text] =
            opened.textHeaders.seek(_.key.lower == t"mcp-session-id").let(_.value)

          based.answer(request(Http.Post, t"/mcp", session, body)).let(Loopback.text(_))

        . or(Unset)

      def tool(id: Int, name: Text, arguments: Text): Optional[Text] =
        call(rpc(id, t"tools/call", t"""{"name":"$name","arguments":$arguments}"""))

      val job: Job =
        Based.kept.begin(Inline.text(t"a build"), t"mcp", id = t"build-1"): () =>
          Based.called.incrementAndGet()

      Based.kept.progress(job.id, Status.Fraction(0.25), Inline.text(t"3 of 12 steps"))

      test(m"its version is the release's, and no release's is 0.0.0"):
        (Based.version.show, Based.name)

      . assert(_ == (t"1.2.3", t"based"))

      test(m"it lists the tools every daemon answers, and its own"):
        val listed: Optional[Text] = call(rpc(2, t"tools/list", t"{}"))

        List(t"daemon", t"jobs", t"job", t"cancel", t"own").map: name =>
          listed.let(_.contains(t""""$name"""")).or(false)

      . assert(_ == List(true, true, true, true, true))

      test(m"a job is told in the one shape, while it runs"):
        val told: Text = tool(3, t"jobs", t"{}").or(t"")

        List(t"build-1", t"a build", t"3 of 12 steps", t"0.25", t"mcp").map(told.contains(_))

      . assert(_ == List(true, true, true, true, true))

      test(m"a job is found by its id, and one there is not is none"):
        ( tool(4, t"job", t"""{"id":"build-1"}""").let(_.contains(t"a build")),
          tool(5, t"job", t"""{"id":"build-2"}""").let(_.contains(t"a build")) )

      . assert(_ == (true, false))

      test(m"the daemon says which tool it is, and its version"):
        val told: Text = tool(6, t"daemon", t"{}").or(t"")
        List(t"based", t"1.2.3", t"services").map(told.contains(_))

      . assert(_ == List(true, true, true))

      test(m"cancelling calls the job's hook once, and a job which has ended is not cancelled"):
        val first: Optional[Text] = tool(7, t"cancel", t"""{"id":"build-1"}""")
        Based.kept.finish(t"build-1", Job.Outcome.Cancelled)
        val second: Optional[Text] = tool(8, t"cancel", t"""{"id":"build-1"}""")
        val told: Text = tool(9, t"jobs", t"{}").or(t"")

        ( first.let(_.contains(t"true")), second.let(_.contains(t"false")), Based.called.get,
          told.contains(t"cancelled") )

      . assert(_ == (true, true, 1, true))

      test(m"a service declares the settings it is given, and none otherwise"):
        val port: Setting of Text = Setting[Text](t"mcpPort", t"the port of the MCP server")
        (McpService(Greeter, declared = List(port)).declared.map(_.name), service.declared.nil)

      . assert(_ == (List(t"mcpPort"), true))

    suite(m"Whom the service answers"):
      def asked(headers: (Text, Text)*): Int =
        val said: List[Http.Header] =
          List
            ( Http.Header(t"content-type", t"application/json"),
              Http.Header(t"accept", t"application/json, text/event-stream") ) +
            List(headers*).map { (key, value) => Http.Header(key, value) }

        val whole: Http.Request =
          Http.Request
            ( Http.Post, 1.1, Loopback.loopback, t"/mcp", said,
              Loopback.spring(initialize.in[Data]) )

        McpService(Greeter).answer(whole).let(_.status.code).or(0)

      test(m"a request which names this machine, or says nothing of where it is from"):
        ( asked(), asked(t"Host" -> t"localhost:8090"), asked(t"Host" -> t"127.0.0.1:8090"),
          asked(t"Host" -> t"[::1]:8090"), asked(t"host" -> t"fury.localhost"),
          asked(t"Host" -> t"localhost:8090", t"Origin" -> t"http://localhost:8090"),
          asked(t"Host" -> t"localhost:8090", t"Origin" -> t"http://127.0.0.1:6274") )

      . assert(_ == (200, 200, 200, 200, 200, 200, 200))

      test(m"a request which asks for the server by another name is refused"):
        ( asked(t"Host" -> t"example.com:8090"), asked(t"Host" -> t"localhost.example.com"),
          asked(t"Host" -> t"192.0.2.7:8090"), asked(t"host" -> t"notlocalhost") )

      . assert(_ == (403, 403, 403, 403))

      test(m"a request a page from another site made is refused, whatever it asks for"):
        ( asked(t"Host" -> t"localhost:8090", t"Origin" -> t"https://example.com"),
          asked(t"Origin" -> t"http://localhost.example.com"),
          asked(t"Host" -> t"localhost:8090", t"Origin" -> t"null"),
          asked(t"Host" -> t"localhost:8090", t"origin" -> t"http://example.com:8090") )

      . assert(_ == (403, 403, 403, 403))

    suite(m"As a front-end's fallback"):
      test(m"a request for another path is declined"):
        service.answer(request(Http.Get, t"/favicon.ico", Unset, t"")).absent

      . assert(_ == true)

      test(m"a request for the server's path is answered, with a session"):
        service.answer(request(Http.Post, t"/mcp?x=1", Unset, initialize)).let: response =>
          (response.status.code, response.textHeaders.exists(_.key.lower == t"mcp-session-id"))

      . assert(_ == (200, true))
