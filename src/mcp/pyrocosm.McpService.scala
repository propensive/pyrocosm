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

import codepages.utf8Codepage
import internetAccess.online
import logging.silentLogging
import webserverErrorPages.minimalErrorPage

// A tool's MCP server as a service of its daemon, the way every tool serves one: over MCP's
// streamable HTTP transport, at `/mcp`, on a port of its own which every daemon of the tool
// serves from its start, so that the machine's hub finds it (`Aggregator`) whether or not the
// tool's web front-end is being served. The port `0` is a free one, which the service says it
// has bound; a tool which has always had a port of its own keeps it. A front-end mounts the
// same server by `answer`, as its fallback, for a hub which finds a tool by its front-end
// alone.
//
// The tools are the server's own, a synesthesia `Mcp.Server` whose specification is derived
// where the service is made, which is in the tool: nothing here knows what any tool answers.
object McpService:
  // The path the server answers at, on its own port and on a front-end's.
  val path: Text = t"/mcp"

  // `declared` is the settings the service reads which have flags of their own, as a tool's
  // `mcp-port` has where it is a setting of the tool (`Tool.Service#declared`).
  def apply
    ( server:   Mcp.Server,
      port:     Int                   = 0,
      always:   Boolean               = true,
      declared: List[Setting of Text] = Nil )
    ( using specification: server.type is Mcp.Specification )
  :   McpService =

    val port0: Int = port
    val always0: Boolean = always
    val declared0: List[Setting of Text] = declared

    new McpService:
      def port: Int = port0
      override def always: Boolean = always0
      override def declared: List[Setting of Text] = declared0

      // An unknown tool or resource raises `Mcp.Error`, which the protocol answers as a
      // JSON-RPC error; the tactic that lets it propagate is all that is needed.
      def handle(request: Http.Request)(using Monitor, Probate): Http.Response =
        given Http.Request = request
        unsafely(server.serve)

abstract class McpService() extends Tool.Service:
  def keyword: Text = t"mcp"
  def portKeyword: Text = t"mcpPort"

  // The server's answer to a request for its path.
  def handle(request: Http.Request)(using Monitor, Probate): Http.Response

  @volatile
  private var latch: juc.CountDownLatch = juc.CountDownLatch(0)

  @volatile
  private var listening: Optional[Int] = Unset

  // The port the service is serving on, while it is.
  override def bound: Optional[Int] = listening

  // Answers a request for `/mcp`, and nothing else: a front-end chains this after its own
  // pages, and the service serves it alone.
  def respond(request: Http.Request)(using Monitor, Probate): Optional[Http.Response] =
    if request.target.cut(t"?").head != McpService.path then Unset else handle(request)

  // As `respond`, for a host holding no monitor: each request is supervised on its own, which
  // serves the calls and listings an agent makes by POST; the server-to-client stream a GET
  // opens lives only as long as its request on such a host.
  def answer(request: Http.Request): Optional[Http.Response] =
    import threads.platformThreads
    import probates.cancelProbate
    unsafely(supervise(respond(request)))

  def serve(port: Int, settings: Text => Optional[Text])(using Monitor, Probate): Unit =
    val waiting: juc.CountDownLatch = juc.CountDownLatch(1)
    latch = waiting

    safely:
      val chosen: Int = if port == 0 then Port[Tcp]().number else port

      val running =
        SocketServer(chosen).handle:
          // The request is its connection's, and is answered before the handler returns: it
          // is vouched pure, as a front-end's is for its fallback.
          val request: Http.Request = scala.caps.unsafe.unsafeAssumePure(summon[Http.Request])
          respond(request).or(Http.Response(Http.NotFound)(t"Not found"))

      listening = chosen

      try waiting.await()
      finally
        listening = Unset
        running.cancel()

    . unit

  def stop(): Unit = latch.countDown()
