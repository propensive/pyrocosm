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

import soundness.{Service as _, *}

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

      val served: Served = supervise:
        async(service.serve(0, _ => Unset))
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

      test(m"asked for port 0, it binds a free port and says which"):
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

    suite(m"As a front-end's fallback"):
      test(m"a request for another path is declined"):
        service.answer(request(Http.Get, t"/favicon.ico", Unset, t"")).absent

      . assert(_ == true)

      test(m"a request for the server's path is answered, with a session"):
        service.answer(request(Http.Post, t"/mcp?x=1", Unset, initialize)).let: response =>
          (response.status.code, response.textHeaders.exists(_.key.lower == t"mcp-session-id"))

      . assert(_ == (200, true))
