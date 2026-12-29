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

// Excluded from the umbrella: `Channel` (anticipation's, of a colour), which would outrank this
// package's own, since a wildcard import beats a package member declared in another file.
import soundness.{Channel as _, *}

// What a tool's daemon and the machine's hub say to each other so that the hub, the machine's
// one HTTP server, can answer for the tool: over a link of its own, beside the swarm's, which
// the daemon makes to the hub's `passage` port and keeps. The daemon says first what it has
// mounted (`Presence#mounts`), and again whenever that changes. The hub then asks, for each
// request a browser or an agent makes of the tool's path, and the daemon answers; the body of
// each follows its message as raw bytes, whole, so that nothing is encoded twice. A browser's
// socket is opened by the hub, admitted or refused by the daemon, and then carries text either
// way until either end shuts it. Requests and sockets are numbered by the hub, which is the
// one end that begins them.
//
// This is not HTTP: a request is a method, a target and headers, an answer a status and
// headers, and a socket's traffic is its messages. What the hub's server and a browser say to
// each other in HTTP, the hub alone reads and writes.
enum Passage:
  case Mounted(tool: Text, names: List[Text])
  case Asked(id: Long, mount: Text, method: Text, target: Text, headers: List[Passage.Field])
  case Answered(id: Long, status: Int, headers: List[Passage.Field])
  case Opened(socket: Long, mount: Text, target: Text, headers: List[Passage.Field])
  case Admitted(socket: Long)
  case Refused(socket: Long)
  case Said(socket: Long, text: Text)
  case Shut(socket: Long)

object Passage:
  case class Field(name: Text, value: Text)

  // The service a hub which answers for its tools advertises, with the port the links are
  // made to; a hub without it finds a tool's front-end by the tool's own port.
  val service: Text = t"passage"

  def fields(headers: List[(Text, Text)]): List[Field] = headers.map(Field(_, _))
  def headers(fields: List[Field]): List[(Text, Text)] =
    fields.map { field => (field.name, field.value) }

  import Channel.derivation.throwing

  lazy val schema: Tels = Tels.tels[Passage](t"pyrocosm-passage")

  lazy val codec: Channel.Codec[Passage] =
    Channel.Codec
      ( t"pyrocosm-passage", schema, message => Channel.encode(message, schema),
        Channel.decode[Passage](_) )
