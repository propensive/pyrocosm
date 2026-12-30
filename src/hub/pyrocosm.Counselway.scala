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

// Excluded from the umbrella: `Service` (urticose's), which would outrank this package's own,
// since a wildcard import beats a package member declared in another file.
import soundness.{Service as _, *}

// The hub's end of the links by which the tools contribute to the language server (doc/lsp.md
// §3.4, §3.5). It listens, on a port the hub's advert names as `counsel`, for each tool's
// link; a tool speaks first, with its registration, which is kept for as long as its link
// lasts; and whatever else a tool says is the front's to deal with (`Counselway.Front`). The
// front, for its part, finds here who is interested in what, and says what it has to say to
// a tool by the tool's name.
object Counselway:
  // The role of the one tool which answers a method first, for a kind of document.
  val primary: Text = t"primary"

  // What a tool has registered, as it is kept: the interests it has, and those it was
  // refused, which are the kinds of document another tool is already the primary for.
  case class Registration
    ( tool:      Text,
      release:   Text,
      launcher:  List[Text],
      interests: List[Interest],
      refused:   List[Interest] )

  // What is done with what the tools say. Each is called on the reader of the tool's link, in
  // the order the tool said things, and so returns promptly. `registered` is called for a
  // tool's first registration, for each which changes it, and when a newer link of the same
  // tool takes the place of an older; `parted` when a tool's link ends with no other in its
  // place, by which its interests have gone, and everything asked of it has failed.
  trait Front:
    def registered(registration: Registration): Unit = ()
    def parted(tool: Text): Unit = ()
    def heard(tool: Text, message: Counsel, payload: Optional[Data]): Unit = ()

  // The front of a hub which has none yet: the tools are linked and registered, and no more.
  object Unheeding extends Front

class Counselway(hub: Hub, front: Counselway.Front = Counselway.Unheeding)
  ( using monitor: Monitor, probate: Probate, environment: Environment ):

  import Counselway.Registration

  private val mutex: Mutex = Mutex()
  private val links: juc.ConcurrentHashMap[Text, Link] = juc.ConcurrentHashMap()
  private val stopping: juca.AtomicBoolean = juca.AtomicBoolean(false)

  @volatile
  private var listener: Optional[Peer.Listener[Data]] = Unset

  // One tool's link, and what the tool has registered over it.
  private class Link(val liaison: Liaison):
    @volatile
    var registration: Optional[Registration] = Unset

  // Listens for the tools' links on an unused port, in the background, which the hub's advert
  // names for as long as it is served; a port which stops being served is replaced.
  def serve(): Unit =
    (safely(Peer.identity), Peer.token) match
      case (identity: Peer.Identity, token: Text) =>
        async:
          while !stopping.get do
            val port: Int = Port[Tcp]().number
            val gate: () => Optional[Text] = () => Unset

            val listening: Peer.Listener[Data] =
              Peer.Listener[Data]
                ( Wire.tool, hub.version, Counsels.codec, token, identity, Nil, gate ):
                session => Liaison.over(session).let(attend(_)).unit

            listener = listening
            hub.offer(Service(Counsels.service, port))
            listening.serve(port)
            hub.withdraw(Counsels.service)
            if !stopping.get then snooze(1.0*Second)

        ()

      case _ =>
        ()

  // Stops listening, and hangs up on every tool linked.
  def stop(): Unit =
    stopping.set(true)
    listener.let(_.stop())
    links.values.nn.forEach: link => link.nn.liaison.close()

  // ── what the front asks of it ────────────────────────────────────────────────────────────

  // Every tool linked and registered, by name.
  def registered: List[Registration] =
    var every: List[Registration] = Nil
    links.values.nn.forEach: link => link.nn.registration.let(every ::= _)
    every.stdlib.sortBy(_.tool.s).to(List)

  def registration(tool: Text): Optional[Registration] =
    Optional(links.get(tool)).let(_.registration)

  // The tools with an interest in `method` for documents of `kind`, in `role`: each with the
  // interest, which says what it wants to be given and how long it may take. By name, so
  // that what is asked of several is asked, and joined, in one order.
  def interested(method: Text, role: Text, kind: Text): List[(Text, Interest)] =
    registered.bind: registration =>
      registration.interests.filter: interest =>
        interest.method == method && interest.role == role && interest.kinds.has(kind)

      . map((registration.tool, _))

  // Says `message` to `tool`, with its payload. False if the tool is not linked.
  def tell(tool: Text, message: Counsel, payload: Optional[Data] = Unset): Boolean =
    Optional(links.get(tool)).lay(false)(_.liaison.post(message, payload))

  // ── one link ─────────────────────────────────────────────────────────────────────────────

  // A registration as it is kept. There is one primary for a method and a kind of document:
  // a kind another tool is the primary for is refused, and the rest of the interest stands.
  private def admit(link: Link, register: Counsel.Register): Registration =
    val tool: Text = link.registration.lay(register.tool)(_.tool)

    val held: List[(Text, Text)] = registered.filter(_.tool != tool).bind: other =>
      other.interests.filter(_.role == Counselway.primary).bind: interest =>
        interest.kinds.map((interest.method, _))

    def taken(interest: Interest, kind: Text): Boolean =
      interest.role == Counselway.primary && held.has((interest.method, kind))

    def part(interest: Interest, kinds: List[Text]): List[Interest] =
      if kinds.nil then Nil else List(interest.copy(kinds = kinds))

    val kept: List[Interest] = register.interests.bind: interest =>
      part(interest, interest.kinds.filter(!taken(interest, _)))

    val refused: List[Interest] = register.interests.bind: interest =>
      part(interest, interest.kinds.filter(taken(interest, _)))

    val registration: Registration =
      Registration(tool, register.release, register.launcher, kept, refused)

    link.registration = registration

    // A newer link of the tool takes the place of an older, which is hung up on.
    Optional(links.put(tool, link)).let: before => if before ne link then before.liaison.close()
    registration

  private def heeded(action: => Unit): Unit = try action catch case _: Exception => ()

  // One tool's link, read until it ends. Nothing a tool says is heard before it has said
  // what it is.
  def attend(liaison: Liaison): Unit =
    val link: Link = Link(liaison)

    try
      var reading: Boolean = true

      while reading do liaison.receive() match
        case Liaison.Parcel(register: Counsel.Register, _) =>
          val registration: Registration = mutex(admit(link, register))
          heeded(front.registered(registration))

        case Liaison.Parcel(message, payload) =>
          link.registration.let: registration =>
            heeded(front.heard(registration.tool, message, payload))

        case _ =>
          reading = false

    finally
      liaison.close()

      val gone: Optional[Text] = mutex:
        link.registration.let(_.tool).let: tool => if links.remove(tool, link) then tool else Unset

      gone.let: tool => heeded(front.parted(tool))
