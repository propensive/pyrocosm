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

// What a tool serves at the machine's one web origin with no server of its own: the hub, which
// is the machine's one HTTP server, passes a request for the tool's path to the tool's daemon
// as a `Mount.Request`, over the link between them, and the daemon's answer back; a browser's
// socket is a `Mount.Socket` at the tool's end, which is told what the browser says through
// the `Mount.Listener` it answers the opening with. Nothing here is HTTP's own: a request is
// its method, its target, its headers and its body, and an answer its status, its headers and
// its body, each whole. A web front-end is a mount (`serve`), and so is a tool's MCP server
// (`mcp`); the process's presence holds them by name (`Presence#mount`). Only a mount which
// has sockets to open says so (`Mount.Socketed`), which a front-end is, for its pages' tabs,
// and an MCP server is not: a browser's socket asked of any other mount is refused.
object Mount:
  // The names a tool's mounts are known by: its web front-end, and its MCP server.
  val served: Text = t"serve"
  val mcp: Text = t"mcp"

  case class Request(method: Text, target: Text, headers: List[(Text, Text)], body: Data):
    // The first header of this name, whatever its case.
    def header(name: Text): Optional[Text] =
      headers.seek { (key, _) => key.lower == name }.let(_(1))

  case class Response(status: Int, headers: List[(Text, Text)], body: Data)

  // One browser's socket, as the tool has it: what it says to the browser, a message of text
  // at a time, and its closing of it.
  trait Socket:
    def send(text: Text): Unit
    def close(): Unit

  // What the tool is told of a socket it accepted: each message the browser sends, and that
  // the browser has gone.
  trait Listener:
    def receive(text: Text): Unit
    def closed(): Unit

  // A mount which a browser may open a socket at.
  trait Socketed extends Mount:
    // A browser asks to open a socket, with the request which asked: the listener which hears
    // it, or nothing where the socket is refused.
    def open(request: Mount.Request, socket: Mount.Socket): Optional[Mount.Listener]

trait Mount:
  // The answer to a request, whose target is as the browser gave it: under the tool's prefix,
  // where it was asked of the hub.
  def answer(request: Mount.Request): Mount.Response
