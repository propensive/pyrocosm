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

import scala.collection.concurrent.TrieMap

// Excluded from the umbrella: `Control`, `Origin` and `Service`, which would outrank this
// package's own definitions.
import soundness.{Service as _, *}

import codepages.utf8Codepage
import dynamicAccess.dynamicJson
import formatting.compactJsonFormatting
import strategies.throwUnsafely

// One MCP endpoint for every tool on the machine, at `/mcp` on the hub's origin, over the
// streamable HTTP transport: a client initialises one session here, lists the tools, prompts
// and resources of every tool at once — each tool's tools and prompts named under its own
// prefix, `fume_run` for fume's `run` — and calls them by those names, which the hub routes to
// the tool's own `/mcp` under a session it opens there as it is first needed. A resource is
// read from the tool its URI's scheme names (`fume://schema` is fume's), and otherwise from
// whichever tool answers for it. A tool is found by the `mcp` service its daemon advertises,
// which every daemon of a tool with an MCP server runs (`McpService`), and otherwise by its
// front-end, which an older tool mounts its server on. The tools are asked for their listings
// at once, and one which has not answered within `patience` lists nothing, so that no tool
// holds up the others. The server-to-client stream a GET opens is not carried: no tool sends
// notifications yet. Nothing here is a tool's own: the hub knows only which tool is which.
object Aggregator:
  // The protocol spoken to a client which names none.
  val protocol: Text = t"2025-06-18"

  // How long a tool has to answer for its part of a listing.
  val patience: Duration = 5.0*Second

  // A JSON-RPC request, and the two answers.
  case class Rpc
    ( jsonrpc: Text = t"2.0",
      id:      Optional[Json] = Unset,
      method:  Text,
      params:  Optional[Json] = Unset )

  case class Result(jsonrpc: Text, id: Optional[Json], result: Json)
  case class Failure(jsonrpc: Text, id: Optional[Json], error: Fault)
  case class Fault(code: Int, message: Text)

  // What `initialize` answers with.
  case class Initialization
    ( protocolVersion: Text,
      capabilities:    Capabilities,
      serverInfo:      Implementation,
      instructions:    Text )

  case class Capabilities
    ( tools:     Listing      = Listing(),
      prompts:   Listing      = Listing(),
      resources: Subscription = Subscription() )

  case class Listing(listChanged: Boolean = false)
  case class Subscription(subscribe: Boolean = false, listChanged: Boolean = false)
  case class Implementation(name: Text, version: Text, title: Text)

  // The parameters a call or a read names its target by.
  case class Named(name: Text)
  case class Addressed(uri: Text)
  case class Versioned(protocolVersion: Optional[Text] = Unset)

  // An answer, for whether it is an error.
  case class Outcome(error: Optional[Json] = Unset)

  // The merged listings.
  case class Tools(tools: List[Json])
  case class Prompts(prompts: List[Json])
  case class Resources(resources: List[Json])
  case class Templates(resourceTemplates: List[Json])

  // The services a tool's MCP server is reached by: its own, then its front-end's.
  val services: List[Text] = List(t"mcp", t"serve")

  // How a tool's MCP server is reached: at a mount of the tool's, over its passage to the hub,
  // or on a port of the tool's own.
  enum Reach:
    case Port(number: Int)
    case Mounted(tool: Text, name: Text)

  val ParseError: Int = -32700
  val InvalidRequest: Int = -32600
  val MethodNotFound: Int = -32601
  val InternalError: Int = -32603

  private val sessionHeader: Text = t"mcp-session-id"

class Aggregator(hub: Hub, version: Text, passages: Optional[Passageway] = Unset)
  ( using Monitor, Probate ):

  import Aggregator.*

  // Each client session's sessions with the tools, by the tool's name.
  private val sessions: TrieMap[Text, TrieMap[Text, Text]] = TrieMap()

  // The tools on this machine which may serve MCP, and how each is reached: by its passage
  // to this hub, where it has one, at its own `mcp` mount or else its front-end's; and
  // otherwise by a port, its own `mcp` service's or else its front-end's. A tool with two
  // nodes here is the first of them.
  private def tools: List[(Text, Reach)] =
    def served(advert: Advert, names: List[Text]): Optional[Reach] = names match
      case name :: rest =>
        advert.services.seek { service => service.name == name && service.port != 0 } match
          case service: Service => Reach.Port(service.port)
          case _                => served(advert, rest)

      case _ =>
        Unset

    def mounted(tool: Text, names: List[Text]): Optional[Reach] = names match
      case name :: rest =>
        if passages.lay(false)(_.arrived(tool, name)) then Reach.Mounted(tool, name)
        else mounted(tool, rest)

      case _ =>
        Unset

    def reached(advert: Advert, names: List[Text]): Optional[Reach] =
      mounted(advert.node.tool, names).or(served(advert, names))

    def distinct(found: List[(Text, Reach)], kept: List[(Text, Reach)]): List[(Text, Reach)] =
      found match
        case next :: rest =>
          distinct(rest, if kept.exists(_(0) == next(0)) then kept else next :: kept)

        case _ =>
          kept.reverse

    val found: List[(Text, Reach)] =
      hub.nodes()
      . filter: advert => advert.node.shares(hub.node) && advert.node.tool != Wire.tool
      . to[List]
      . bind: advert =>
          reached(advert, Aggregator.services).lay(Nil: List[(Text, Reach)]): port =>
            List((advert.node.tool, port))

    distinct(found, Nil)

  private def header(request: Http.Request, key: Text): Optional[Text] =
    request.textHeaders.seek(_.key.lower == key).let(_.value)

  private def json(status: Http.Status, session: Optional[Text], body: Text): Http.Response =
    val headers: List[Http.Header] =
      Http.Header(t"content-type", t"application/json") ::
        session.lay(Nil: List[Http.Header]): id => List(Http.Header(sessionHeader, id))

    status(headers, Http.Body.Fixed(body.in[Data]))

  private def result(id: Optional[Json], result: Json): Text =
    Result(t"2.0", id, result).in[Json].show

  private def failure(id: Optional[Json], code: Int, message: Text): Text =
    Failure(t"2.0", id, Fault(code, message)).in[Json].show

  // Answers a request for `/mcp`; what goes wrong here is said in the answer, since a handler
  // which throws closes the connection with nothing said.
  def answer(request: Http.Request): Http.Response =
    try respond(request) catch case Survivable(error) =>
      Http.Response(Http.InternalServerError)(t"The hub could not answer: ${error.toString}")

  private def respond(request: Http.Request): Http.Response =
    val session: Optional[Text] = header(request, sessionHeader)

    request.method match
      case Http.Post =>
        val body: Text = Loopback.bounded(request).utf8

        safely(body.read[Json].as[Rpc]) match
          case rpc: Rpc => admit(session, rpc, body)

          case _ =>
            val message: Text = t"The request was not a JSON-RPC request"
            json(Http.Ok, session, failure(Unset, ParseError, message))

      case Http.Delete =>
        session.let(sessions.remove(_).getOrElse(Unset)).or(Unset) match
          case upstreams: TrieMap[Text, Text] @unchecked =>
            upstreams.foreach: (tool, id) =>
              tools.seek(_(0) == tool).let: (_, port) => send(port, Http.Delete, id, Unset)

            Http.Response(Http.NoContent)()

          case _ =>
            if session.absent then Http.Response(Http.BadRequest)()
            else Http.Response(Http.NotFound)()

      case Http.Options =>
        Http.Response(Http.NoContent)()

      case _ =>
        Http.Response(Http.MethodNotAllowed)()

  // The sessions a client's session has with the tools, if the session is one opened here.
  private def upstreams(session: Optional[Text]): Optional[TrieMap[Text, Text]] =
    session.let(sessions.get(_).getOrElse(Unset)).or(Unset)

  // Whether a method is answered by the tools, and so under a session opened here.
  private def sessional(method: Text): Boolean =
    method != t"initialize" && method != t"ping" && !method.starts(t"notifications/")

  // A request the tools would answer is refused without a session: one which names none is a
  // bad request, and one which names a session the hub does not know — a hub which has started
  // since has none of the last one's — is not found, which tells the client to initialise again.
  private def admit(session: Optional[Text], rpc: Rpc, body: Text): Http.Response =
    def refused(status: Http.Status, message: Text): Http.Response =
      json(status, Unset, failure(rpc.id, InvalidRequest, message))

    if !sessional(rpc.method) || upstreams(session).present then post(session, rpc, body)
    else if session.absent then refused(Http.BadRequest, t"No session was named")
    else refused(Http.NotFound, t"The session is not known")

  private def post(session: Optional[Text], rpc: Rpc, body: Text): Http.Response = rpc.method match
    case t"initialize" =>
      val id: Text = Uuid()(using capricious.Random.secure).show
      sessions(id) = TrieMap()

      val protocol: Text =
        rpc.params.let: params => safely(params.as[Versioned]).let(_.protocolVersion).or(Unset)
        . or(Aggregator.protocol)

      val instructions: Text =
        t"Every Pyrocosm tool on this machine, through its hub: a tool or prompt is named by its " +
          t"tool and its own name, as fume_run."

      val server: Implementation = Implementation(t"pyrocosm", version, t"Pyrocosm")

      val initialization: Initialization =
        Initialization(protocol, Capabilities(), server, instructions)

      json(Http.Ok, id, result(rpc.id, initialization.in[Json]))

    case method if method.starts(t"notifications/") =>
      Http.Response(Http.Accepted)()

    case t"ping" =>
      json(Http.Ok, session, result(rpc.id, t"{}".read[Json]))

    case t"tools/list" =>
      val listing: Tools = Tools(merged(session, body, t"tools", renamed = true))
      json(Http.Ok, session, result(rpc.id, listing.in[Json]))

    case t"prompts/list" =>
      val listing: Prompts = Prompts(merged(session, body, t"prompts", renamed = true))
      json(Http.Ok, session, result(rpc.id, listing.in[Json]))

    case t"resources/list" =>
      val listing: Resources = Resources(merged(session, body, t"resources", renamed = false))
      json(Http.Ok, session, result(rpc.id, listing.in[Json]))

    case t"resources/templates/list" =>
      val listing: Templates =
        Templates(merged(session, body, t"resourceTemplates", renamed = false))

      json(Http.Ok, session, result(rpc.id, listing.in[Json]))

    case t"tools/call" | t"prompts/get" =>
      rpc.params.let { params => safely(params.as[Named]) }.or(Unset) match
        case Named(name) =>
          name.cut(t"_", 2) match
            case List(tool, rest) if tools.exists(_(0) == tool) =>
              val port: Reach = tools.seek(_(0) == tool).let(_(1)).or(Reach.Port(0))
              val params = rpc.params.let(_.updateDynamic("name")(rest))
              val renamed: Text = rpc.copy(params = params).in[Json].show
              val silent: Text = failure(rpc.id, InternalError, t"$tool did not answer")

              call(session, tool, port, renamed).lay(json(Http.Ok, session, silent)): text =>
                json(Http.Ok, session, text)

            case _ =>
              json(Http.Ok, session, failure(rpc.id, MethodNotFound, t"No tool named $name"))

        case _ =>
          json(Http.Ok, session, failure(rpc.id, InvalidRequest, t"No name was given"))

    case t"resources/read" =>
      // The tool the URI's scheme names is asked first, and has the resource if it answers
      // without an error; failing that, whichever tool does.
      val scheme: Optional[Text] =
        rpc.params.let { params => safely(params.as[Addressed]) }.or(Unset).let: addressed =>
          addressed.uri.cut(t"://").head

      val all: List[(Text, Reach)] = tools
      val (named, others) = all.partition(_(0) == scheme)

      def ok(text: Text): Boolean = safely(text.read[Json].as[Outcome]) match
        case Outcome(error) => error.absent
        case _              => false

      def read(candidates: List[(Text, Reach)]): Optional[Text] = candidates match
        case (tool, port) :: rest =>
          call(session, tool, port, body) match
            case text: Text if ok(text) => text
            case _                      => read(rest)

        case _ =>
          Unset

      val absent: Text = failure(rpc.id, MethodNotFound, t"No tool has that resource")

      read(named + others).lay(json(Http.Ok, session, absent)): text => json(Http.Ok, session, text)

    case other =>
      json(Http.Ok, session, failure(rpc.id, MethodNotFound, t"The method $other is not known"))

  // The listing under `key` of every tool's answer to `body`, each entry's `name` prefixed with
  // the tool's where names are the tool's own. The tools are asked at once; one which does not
  // answer, or has not within `patience`, lists nothing.
  private def merged(session: Optional[Text], body: Text, key: Text, renamed: Boolean): List[Json] =
    val asked: List[(Text, Task[Optional[Text]])] =
      tools.map: (tool, port) => (tool, async(call(session, tool, port, body)))

    asked.bind: (tool, task) =>
      safely(task.await(Aggregator.patience)).or(Unset).lay(Nil: List[Json]): text =>
        val entries: List[Json] = safely(text.read[Json].result.apply(key).as[List[Json]]).or(Nil)

        entries.map: (entry: Json) =>
          if renamed
          then safely(entry.updateDynamic("name")(t"${tool}_${entry.name.as[Text]}")).or(entry)
          else entry

  // Posts `body` to the tool's `/mcp`, under this client's session with the tool, opened first
  // if there is none: the tool's answer, or nothing if the tool does not serve MCP, or the
  // client's session is not one opened here.
  private def call(session: Optional[Text], tool: Text, port: Reach, body: Text): Optional[Text] =
    upstreams(session).let: upstreams =>
      val id: Optional[Text] =
        upstreams.get(tool).map(Optional(_)).getOrElse(initialise(port)).tap: id =>
          id.let: id => upstreams(tool) = id

      id.let(send(port, Http.Post, _, body))

  // Opens a session with a tool: the id it gives, or nothing if it does not serve MCP.
  private def initialise(port: Reach): Optional[Text] =
    val client: Text = t"""{"name":"pyrocosm","version":"$version"}"""

    val parameters: Text =
      t"""{"protocolVersion":"${Aggregator.protocol}","capabilities":{},"clientInfo":$client}"""

    val initialize: Text =
      Rpc(id = 0.in[Json], method = t"initialize", params = parameters.read[Json]).in[Json].show

    val response: Optional[Http.Response] = exchange(port, Http.Post, headers(Unset), initialize)

    response.let: response =>
      if response.status.code != 200 then Unset else
        response.textHeaders.seek(_.key.lower == sessionHeader).let(_.value).let: id =>
          send(port, Http.Post, id, Rpc(method = t"notifications/initialized").in[Json].show)
          id

  private def headers(session: Optional[Text]): List[Http.Header] =
    val accept: Text = t"application/json, text/event-stream"

    List(Http.Header(t"content-type", t"application/json"), Http.Header(t"accept", accept)) +
      session.lay(Nil: List[Http.Header]): id => List(Http.Header(sessionHeader, id))

  // One exchange with a tool's `/mcp`.
  private def exchange
    ( port: Reach, method: Http.Method, headers: List[Http.Header], body: Optional[Text] )
  :   Optional[Http.Response] =

    val data: Data = body.let(_.in[Data]).or(Data())

    val request: Http.Request =
      Http.Request(method, 1.1, Loopback.loopback, t"/mcp", headers, Loopback.spring(data))

    port match
      case Reach.Port(number) =>
        Loopback.exchange(number, request)

      case Reach.Mounted(tool, name) =>
        passages.let(_.ask(tool, name, Mounts.asked(request, data))).let(Mounts.answer(_))

  // One request to a tool's `/mcp` under a session: the body of its answer, or nothing.
  private def send(port: Reach, method: Http.Method, session: Text, body: Optional[Text])
  :   Optional[Text] =

    exchange(port, method, headers(session), body).let(Loopback.text(_))
