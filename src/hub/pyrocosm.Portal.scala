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

// Excluded from the umbrella: `Control` (coaxial), `Origin` and `Service`, which would outrank
// this package's own definitions.
import soundness.*

import attributives.textAttributive
import codepages.utf8Codepage
import denominative.capped
import dysasymptotics.linearAccess
import formatting.compactCssFormatting
import htmlDoms.whatwg
import htmlDoms.whatwg.*
import internetAccess.online
import logging.silentLogging
import perihelion.{wsClient, wsSessional}
import perihelion.Websocket.Message
import strategies.throwUnsafely

object Portal:
  // How long a browser's first message waits for the tool's socket to open.
  val patience: Duration = 5.0*Second

// The machine's one web origin, and its one HTTP server, which the hub serves: every tool's
// front-end under it, at `/<tool>/`; a page naming the tools at `/`; the stylesheet; and one MCP
// endpoint for every tool at `/mcp` (`Aggregator`). A tool's daemon serves nothing itself: a
// request for its path is asked of it over its passage to the hub (`Passageway`), as a method,
// a target, headers and a body, and its answer is written to the browser here; a browser's
// socket is opened at the tool's mount, and its messages passed each way. The tool's front-end
// knows its prefix, and names its paths under it. Nothing is rendered here: a tool's pages are
// its own, and the hub knows only which tool is which.
//
// A tool of an earlier build, which has no passage, serves on a port of its own, which its node
// advertises: a request for its path is passed to that server as it is, and a browser's socket
// tunnelled to it, as every tool's once was.
class Portal
  ( hub:      Hub,
    port:     Int,
    theme:    WebTheme               = WebTheme.default,
    passages: Optional[Passageway]   = Unset )
  ( using monitor: Monitor, probate: Probate, errorPage: Httpd.ErrorPage ):

  @volatile
  private var service: Optional[urticose.Service] = Unset

  // The port actually served on, once `serve` has bound one.
  @volatile
  private var bound: Optional[Int] = Unset

  def serving: Optional[Int] = bound

  private lazy val stylesheet: Text =
    PyrocosmPage(Interface(Nil, Nil), HtmlRenderer(), theme).css.show

  private val aggregator: Aggregator = Aggregator(hub, hub.version, passages)

  // The headers which describe one hop, not the message, which a proxy does not pass on; nor
  // the framing of a body, which each hop writes for itself.
  private val hopByHop: Set[Text] =
    Set(t"connection", t"keep-alive", t"proxy-authenticate", t"proxy-authorization", t"te",
        t"trailer", t"transfer-encoding", t"upgrade", t"host", t"content-length")

  private def endToEnd(header: Http.Header): Boolean = !hopByHop.has(header.key.lower)

  // The port the tool of this name serves its front-end on, on this machine, if it does.
  private def upstream(tool: Text): Optional[Int] =
    def local(advert: Advert): Boolean = advert.node.tool == tool && advert.node.shares(hub.node)

    hub.nodes().seek(local(_)) match
      case advert: Advert => advert.services.seek(_.name == t"serve").let(_.port).or(Unset)
      case _              => Unset

  private def websocket(request: Http.Request): Boolean =
    request.textHeaders.exists: header =>
      header.key.lower == t"upgrade" && header.value.lower == t"websocket"

  // Binds the origin and serves it in the background: the port, or nothing if it could not be
  // bound.
  def serve(): Optional[Int] =
    val started: Optional[urticose.Service] = safely:
      SocketServer(port).handle:
        val request0: Http.Request = summon[Http.Request]
        val target: Text = request0.target
        val path: Text = target.cut(t"?").at(Prim).or(t"/")

        // Who is reading: the language their cookie keeps, then those their browser asks for.
        def header(name: Text): Optional[Text] =
          request0.textHeaders.seek(_.key.lower == name).let(_.value)

        def reader: Audience =
          Audience
            ( header(t"cookie").let(Tongue.kept(_)).lay(List[Text]())(List(_)) +
              header(t"accept-language").lay(List[Text]())(Tongue.accepted(_)) )

        // Every request to the hub is one of this machine's own (`Locality`), whichever
        // tool it is for: the hub is the one door to them all.
        Locality.refusal(request0).or:
          path match
            case t"/" | t"/index.html" =>
              Http.Ok
                ( List(Http.Header(t"content-type", t"text/html; charset=utf-8")),
                  Http.Body.Fixed(landing(reader).in[Data]) )

            case t"/pyrocosm.css" =>
              Http.Ok
                ( List(Http.Header(t"content-type", t"text/css; charset=utf-8")),
                  Http.Body.Fixed(stylesheet.in[Data]) )

            case t"/mcp" =>
              aggregator.answer(request0)

            case _ =>
              val tool: Text = path.cut(t"/").at(Sec).or(t"")

              val passed: Optional[Passageway] =
                passages.let: passages =>
                  if passages.arrived(tool, Mount.served) then passages else Unset

                . or(Unset)

              passed match
                case passages: Passageway =>
                  if websocket(request0) then socket(passages, tool, request0)
                  else relay(passages, tool, request0)

                case _ => upstream(tool) match
                  case port: Int =>
                    if websocket(request0) then tunnel(tool, port, request0)
                    else forward(tool, port, request0)

                  case _ =>
                    Http.Response(Http.NotFound)(t"No tool named $tool is running on this machine")

    service = started
    bound = started.let(_.port)
    bound

  def stop(): Unit =
    service.let(_.cancel())
    service = Unset
    bound = Unset

  // A request asked of the tool's front-end over its passage, and its answer written back.
  private def relay(passages: Passageway, tool: Text, request: Http.Request): Http.Response =
    val asked: Mount.Request = Mounts.asked(request, Loopback.bounded(request))
    val failure: Text = t"The $tool front-end did not answer"

    passages.ask(tool, Mount.served, asked).lay(Http.Response(Http.BadGateway)(failure)):
      Mounts.answer(_)

  // A browser's socket, opened at the tool's front-end over its passage: what the browser
  // sends is told to the tool, what the tool says is sent to the browser, and either end
  // closing closes the other. The tool admits the socket before the browser is answered, so
  // what it says first waits for the browser's channel, which is made with the answer.
  private def socket(passages: Passageway, tool: Text, request: Http.Request): Http.Response =
    def keyless: Http.Response = Http.Response(Http.BadRequest)(t"No Sec-WebSocket-Key")
    def unsessioned: Http.Response = Http.Response(Http.NotFound)(t"No session")

    safely(Websocket.key(request)).lay(keyless): key =>
      val channel: Promise[perihelion.Websocket.Channel] = Promise()

      val browser: Mount.Socket = new Mount.Socket:
        def send(text: Text): Unit =
          safely(channel.await(Portal.patience)).let(_.send(Message.Text(text)))

        def close(): Unit = safely(channel.await(Portal.patience)).let: channel =>
          safely(channel.close())

      val asked: Mount.Request = Mounts.asked(request, soundness.Data())

      passages.open(tool, Mount.served, asked, browser).lay(unsessioned): listener =>
        val handler: (state: Unit) ?=> Message => coaxial.Control[Unit] = message =>
          message match
            case Message.Text(payload) => listener.receive(payload)
            case _                     => ()

          coaxial.Control.Continue(())

        val websocket: Websocket[Message, Unit] = Websocket(request, key, (), identity, handler)
        channel.offer(websocket.channel)

        // The browser going is told to the tool, which forgets the tab.
        async:
          safely(websocket.task.await())
          listener.closed()

        websocket

  // A request passed to the server of a tool which has one, and its response passed back, whole.
  private def forward(tool: Text, port: Int, request: Http.Request): Http.Response =
    val body: Data = Loopback.bounded(request)
    val headers: List[Http.Header] = request.textHeaders.filter(endToEnd(_))

    val upstream: Http.Request =
      Http.Request(request.method, 1.1, request.host, request.target, headers, Loopback.spring(body))

    val failure: Text = t"The $tool front-end did not answer"

    Loopback.exchange(port, upstream).lay(Http.Response(Http.BadGateway)(failure)): response =>
      val passed: List[Http.Header] = response.textHeaders.filter(endToEnd(_))
      response.status(passed, Http.Body.Fixed(response.body.stream.memoize))

  // A browser's socket tunnelled to the tool's: what the browser sends goes to the tool, what
  // the tool sends comes back, and either end closing closes the other. The tool's end is lent
  // by a session scope on a task of its own, which reads it message by message (one refill
  // window is one message, as coaxial's own `react` reads) until the tool closes; the browser's
  // handler waits for that connection before it sends.
  // The key is the browser's to send: a request to upgrade without one is a bad request.
  private def tunnel(tool: Text, port: Int, request: Http.Request): Http.Response =
    def keyless: Http.Response = Http.Response(Http.BadRequest)(t"No Sec-WebSocket-Key")
    safely(Websocket.key(request)).lay(keyless)(tunnel(tool, port, request, _))

  private def tunnel(tool: Text, port: Int, request: Http.Request, key: Text): Http.Response =
    val url: Websocket.Url = t"ws://127.0.0.1:${port.show}${request.target}".as[Websocket.Url]
    val transmissible: Message is Transmissible = summon[Message is Transmissible]
    val upstream: Promise[Websocket.Connection] = Promise()

    val handler: (state: Unit) ?=> Message => coaxial.Control[Unit] = message =>
      safely(upstream.await(Portal.patience)).let(_.send(transmissible.serialize(message)))
      coaxial.Control.Continue(())

    val websocket: Websocket[Message, Unit] = Websocket(request, key, (), identity, handler)

    async:
      try
        url.session: connection ?=>
          upstream.offer(connection)
          // A refill exposes at most the demand of one message's chunk, so the demand is the
          // most a frame may carry: anything less would forward a long message in pieces.
          val input = connection.messages
          val demand = Credit(Websocket.Frame.maxPayload)
          var reading: Boolean = true

          while reading do input.refill(demand) match
            case count: Int =>
              if count > 0 then
                val data: Data =
                  input.lend: region => range => region.materialize(range.capped(count))

                input.skip(count)
                websocket.channel.send(Message.Text(data.utf8))

            case _ =>
              reading = false

      finally safely(websocket.channel.close())

    // The browser going closes the tool's socket, which ends the task above.
    async:
      safely(websocket.task.await())
      safely(upstream.await(Portal.patience)).let: connection => safely(connection.close())

    websocket

  // The page at `/`: the tools serving a front-end on this machine, each a link to its path
  // under this origin, and those on other machines, each a link to where it is.
  private def landing(audience: Audience): Text =
    given locale: Locale[Tongue.Chrome] = audience.locale()

    val adverts: Sequence[Advert] = hub.nodes().filter(_.node.tool != Wire.tool)
    val local: Sequence[Advert] = adverts.filter(_.node.shares(hub.node))
    val remote: Sequence[Advert] = adverts.filter(!_.node.shares(hub.node))

    def item(advert: Advert, href: Optional[Text]): Html of "li" =
      val label: Text = t"${advert.node.tool} ${advert.node.version}"
      href.lay(Li(label)): href => Li(A(href = href)(label))

    def listing(title: Text, items: Sequence[Html of "li"]): Html of Flow =
      if items.nil then Html.Fragment[Flow]() else Html.Fragment[Flow](H2(title), Ul(items*))

    val here: Sequence[Html of "li"] =
      local.filter(_.services.exists(_.name == t"serve")).map: advert =>
        item(advert, t"/${advert.node.tool}/")

    val elsewhere: Sequence[Html of "li"] =
      remote.map: advert => item(advert, advert.url.let { url => t"$url${advert.node.tool}/" })

    val page: Html of "html" =
      Html
        ( Head(Title(t"Pyrocosm"), Link.Stylesheet(href = t"/pyrocosm.css")),
          Body(lang = Tongue.code(locale))
            ( Nav(`class` = List(TopMenu.menuClass, HtmlRenderer.cls(t"pyro-menubar")))
                ( Div(`class` = HtmlRenderer.cls(t"pyro-menubar-inner"))
                    ( A(href = t"/", `class` = HtmlRenderer.cls(t"pyro-wordmark"))(t"Pyrocosm"),
                      HtmlRenderer.languages(Nil, Unset) ) ),
              Main
                ( H1(Phrases.on(hub.node.machine)()),
                  listing(Phrases.toolsHere(), here),
                  listing(Phrases.toolsElsewhere(), elsewhere) ),
              Script(HtmlRenderer.languageScript) ) )

    t"<!DOCTYPE html>${page.show}"
