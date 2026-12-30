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

// A mount's requests and answers as HTTP's, and back: what the hub, which is the machine's one
// HTTP server, does at its end of a passage, and what a front-end does at the other, whose
// pages and whose fallback are still written to `Http.Request` and `Http.Response`. Each body
// is whole on both sides.
object Mounts:
  private val loopback: Host = ip"127.0.0.1"

  // What a hop says of itself, and the framing of a body, which is written afresh at each end.
  private val hopByHop: Set[Text] =
    Set(t"connection", t"keep-alive", t"proxy-authenticate", t"proxy-authorization", t"te",
        t"trailer", t"transfer-encoding", t"upgrade", t"host", t"content-length")

  private def pairs(headers: List[Http.Header]): List[(Text, Text)] =
    headers.map { header => (header.key, header.value) }

  private def carried(headers: List[(Text, Text)]): List[(Text, Text)] =
    headers.filter { (key, _) => !hopByHop.has(key.lower) }

  // A body of fixed bytes, as a request is made with one: each pull streams them afresh.
  private def spring(data: Data): Stream.Source[Data] = new Stream.Source[Data]:
    def apply()(using Tactic[Truncation.Error]): Stream[Data] over Credit = Stream(data)

  // ── at the tool ──────────────────────────────────────────────────────────────────────────

  def request(request: Mount.Request): Http.Request =
    val method: Http.Method = safely(request.method.as[Http.Method]).or(Http.Get)
    val headers: List[Http.Header] = request.headers.map(Http.Header(_, _))
    Http.Request(method, 1.1, loopback, request.target, headers, spring(request.body))

  def response(response: Http.Response^): Mount.Response =
    val body: Data = response.body match
      case Http.Body.Fixed(data)     => data
      case Http.Body.Empty           => Data()
      case Http.Body.Flowing(source) => safely(source().memoize).or(Data())

    Mount.Response(response.status.code, carried(pairs(response.textHeaders)), body)

  // ── at the hub ───────────────────────────────────────────────────────────────────────────

  def asked(request: Http.Request, body: Data): Mount.Request =
    Mount.Request(request.method.show, request.target, carried(pairs(request.textHeaders)), body)

  def answer(response: Mount.Response): Http.Response =
    val status: Http.Status = Http.Status.unapply(response.status).getOrElse(Http.BadGateway)
    status(carried(response.headers).map(Http.Header(_, _)), Http.Body.Fixed(response.body))
