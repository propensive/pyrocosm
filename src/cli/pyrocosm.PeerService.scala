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

import alphabets.hexLowerCase

// A tool's listener for the same tool on other machines, as a service of its daemon: what
// takes the runs, or the steps of a build, which another machine's daemon hands to this one. A
// tool gives the name it is known by, the keyword which asks for the service, the setting of
// its port, its version, the codec of its own messages (`Channel.Codec`) and what is done with
// a caller once Pyrocosm's handshake has welcomed it (`handle`); the rest is here, and so is the
// same for every tool.
//
// The service is never one the daemon `always` runs. A machine takes other machines' work only
// where its user has asked it to: by the service's keyword in a configuration, which starts it
// with the daemon, or by the tool's own subcommand for it, which runs it until it is stopped.
//
// A caller is let in by the secret the service's `token` setting names, a file which holds it
// or the secret itself, where the tool has such a setting and it is written; and otherwise by
// this machine's own token (`Peer.token`), as its gateway is. A caller this machine invited is
// let in by what its invitation was exchanged for, whichever of the two the service expects.
//
// The words of the `capability` setting, which describe this machine to another, are said in
// the handshake's `welcome`; the daemon's node advertises the same words to the swarm
// (`Tool`), so a machine found there is described as one declared by hand is.
object PeerService:
  // Somewhere a tool's service can be reached: a machine as a connection is made to it, and
  // what its node advertises of itself, where it is on the swarm.
  case class Offer(machine: Machine, advert: Optional[Advert])

  // Every machine which offers the service `keyword` of `tool`: each on the swarm whose daemon
  // of that tool advertises the service, and then each of `known`, the machines which are
  // declared, whose name the swarm did not offer.
  //
  // A machine on the swarm is reached by what its node advertises, which is its addresses, the
  // port of the service, its identity and its capabilities, and by the token of the declared
  // machine of the same identity, which also lends it its name: so a machine declared by hand
  // and one which was joined are one machine. One which is advertised and has no declaration
  // has no token, which a connection to it reports (`Peer.Error.Reason.NoToken`).
  //
  // The swarm is seen through `swarm`, which is this daemon's node of the tool, where it has
  // one.
  def offers(tool: Text, keyword: Text, known: List[Machine])
    ( swarm: Optional[Swarm] = Swarm.of(tool) )
  :   List[Offer] =

    val self: Text = swarm.let(_.node.identity).or(t"")

    def offering(advert: Advert): Boolean =
      advert.node.tool == tool && advert.node.identity != self &&
        advert.services.exists(_.name == keyword)

    def declared(advert: Advert): Optional[Machine] =
      known.seek: machine => machine.identity.let(_.serialize[Hex]) == advert.node.identity

    def advertised(advert: Advert): Offer =
      val machine: Optional[Machine] = declared(advert)

      val hosts: List[Text] =
        if advert.node.hosts.nil then machine.let(_.hosts).or(Nil) else advert.node.hosts

      val reached: Machine =
        Machine
          ( machine.let(_.name).or(advert.node.machine),
            hosts,
            advert.services.seek(_.name == keyword).let(_.port),
            Peer.parseFingerprint(advert.node.identity),
            machine.let(_.token),
            advert.capabilities )

      Offer(reached, advert)

    val swarmed: List[Offer] =
      swarm.let(_.nodes().to[List]).or(Nil).filter(offering(_)).map(advertised(_))

    val names: List[Text] = swarmed.map(_.machine.name)

    swarmed + known.filter { machine => !names.has(machine.name) }.map(Offer(_, Unset))

abstract class PeerService[message](val tool: Text, val keyword: Text, listening: Tool.PortSetting)
extends Tool.Service:
  // The tool's version, which the handshake says, and the codec of its messages: each asked
  // for when the service starts, and not as it is made.
  def version: Text
  def codec: Channel.Codec[message]

  // What is done with a caller the handshake has welcomed, on a task of its own, until it
  // returns: the tool's own exchange, from the first frame after `welcome`.
  def handle(session: Peer.Session[message])(using Monitor): Unit

  // The setting which names the secret a caller presents, where the tool has one.
  def token: Optional[Setting of Text] = Unset

  // What else the service reads, each a setting with a flag of its own.
  def further: List[Setting of Text] = Nil

  // Asked before a caller is welcomed: a word to refuse it with (`Peer.Refusal`), or `Unset`.
  def gate(): Optional[Text] = Unset

  // Called as the service starts, under its own monitor and before any caller is taken, with
  // the port it listens on; and once for each such call as it ends, however it ends.
  def started(port: Int)(using Monitor, Probate): Unit = ()
  def stopped(): Unit = ()

  // Where the machine's identity and token are found, which is the process's own environment:
  // a service runs for the daemon, outside any invocation.
  protected def environment: Environment = environments.javaBaseEnvironment

  final def portKeyword: Text = listening.setting.name
  final def port: Int = listening.default

  // A machine takes the work of others only where it is asked to.
  final override def always: Boolean = false

  final override def declared: List[Setting of Text] =
    List(listening.setting) + token.lay(Nil: List[Setting of Text])(List(_)) +
      List(Tool.ui.Capability) + further

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var listener: Optional[Peer.Listener[message]] = Unset

  // The identity and the token are the machine's. A machine which has neither, and cannot make
  // them, listens for nobody.
  final def serve(port: Int, settings: Text => Optional[Text])
    ( using monitor: Monitor, probate: Probate )
  :   Unit =

    given Environment = environment

    val named: Optional[Text] = token.let: (setting: Setting of Text) => settings(setting.name)
    val secret: Optional[Text] = named.let(Machine.secret(_)).or(Peer.token)

    safely(Peer.identity).let: identity =>
      secret.let: secret =>
        val capabilities: List[Text] = Tool.capabilities(settings(Tool.ui.Capability.name))
        val asked: () => Optional[Text] = () => gate()

        val made: Peer.Listener[message] =
          Peer.Listener[message](tool, version, codec, secret, identity, capabilities, asked)
            ( handle(_) )

        listener = made
        started(port)

        try made.serve(port) finally
          listener = Unset
          stopped()

  final def stop(): Unit = listener.let(_.stop())

  // Everywhere this service is offered (`PeerService.offers`).
  def offers(known: List[Machine]): List[PeerService.Offer] =
    PeerService.offers(tool, keyword, known)()

  // Connects to this service on `machine`, and lends the session to `lambda` once the machine
  // has welcomed it: `Peer.exchange`, as this tool, in its version, by its codec, at the
  // machine's port or, where it names none, the service's own.
  def exchange[result](machine: Machine)(lambda: Peer.Session[message] => result)
  :   scala.Either[Peer.Error.Reason, result] =

    Peer.exchange[message, result](machine, tool, version, codec, port)(lambda)
