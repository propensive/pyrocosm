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

import codepages.utf8Codepage

// Whom a server of this machine answers. Every HTTP server a Pyrocosm tool starts is for
// whoever is at this machine, and is asked for by one of the machine's own names: the hub, a
// front-end which has a port of its own, and an MCP server which has one. A request says the
// name it asked for (`Host`), and one a browser makes of its own accord says the page it was
// made from (`Origin`). So a request is refused which asks for the server by another name, or
// which a page from elsewhere made: that page is not at this machine, though the browser it
// is shown in is, and the servers here carry out what they are asked.
//
// A request which says neither is admitted. A browser says both of what it sends for a page,
// and a client which is no browser was run by somebody at the machine.
object Locality:
  // The names this machine has for itself.
  private val names: Set[Text] = Set(t"localhost", t"127.0.0.1", t"[::1]")

  // A host as a `Host` header or an origin writes it, without its port.
  private def name(host: Text): Text =
    val lower: Text = host.trim.lower

    if lower.starts(t"[") then t"${lower.cut(t"]").head}]"
    else lower.cut(t":").head

  // Whether a host is this machine as it names itself: `localhost`, a name beneath it, or a
  // loopback address.
  def local(host: Text): Boolean =
    val named: Text = name(host)
    names.has(named) || named.ends(t".localhost")

  // Whether an origin, as `http://localhost:8090`, is a page of this machine's.
  def native(origin: Text): Boolean =
    val lower: Text = origin.trim.lower

    val host: Optional[Text] =
      if lower.starts(t"http://") then lower.skip(7)
      else if lower.starts(t"https://") then lower.skip(8)
      else Unset

    host.lay(false) { host => local(host.cut(t"/").head) }

  private def header(request: Http.Request, key: Text): Optional[Text] =
    request.textHeaders.seek(_.key.lower == key).let(_.value)

  // Why a request is not answered, if it is not.
  def refusal(request: Http.Request): Optional[Http.Response] =
    val host: Optional[Text] = header(request, t"host")
    val origin: Optional[Text] = header(request, t"origin")

    if host.lay(false)(!local(_)) then
      Http.Response(Http.Forbidden)(t"This server is asked for as localhost, and by no other")
    else if origin.lay(false)(!native(_)) then
      Http.Response(Http.Forbidden)(t"This server answers no page from another site")
    else Unset

  def admitted(request: Http.Request): Boolean = refusal(request).absent
