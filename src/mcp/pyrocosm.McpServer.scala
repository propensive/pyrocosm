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

// Excluded from the umbrella: `Status` (exoskeleton's, of an exit), which would outrank this
// package's own, since a wildcard import beats a package member declared in another file.
import soundness.{Status as _, *}

import calendars.gregorianCalendar
import jacinta.memo

// What every tool's MCP server answers in one shape, whichever tool is asked: what the daemon
// is and serves, and the jobs it is carrying out and has carried out. Each field is described
// by its `@memo`, from which the JSON Schema a server publishes is derived, so that what an
// agent reads of a type and what it is given are the same.
object McpServer:
  // Instants travel as ISO 8601 text in UTC, which an agent reads unaided; a schema calls them
  // date-time strings.
  given instantEncodable: (Instant over Unix) is Json.Encodable =
    val morphology: () -> Morphology = () => Morphology.Str
    Json.Encodable(morphology): instant => (instant in tz"UTC").show.in[Json]

  given instantSchematic: (Instant over Unix) is Schematic over JsonSchema =
    () => JsonSchema.String(format = JsonSchema.Format.DateTime)

  case class Service
    ( @memo(t"the keyword which asks for the service: `serve`, `mcp`, or a tool's own")
      name: Text,
      @memo(t"the port the service is reached on, on this machine")
      port: Int )

  case class Daemon
    ( @memo(t"the tool whose daemon this is") tool: Text,
      @memo(t"the tool's version") version: Text,
      @memo(t"the daemon's pid") pid: Long,
      @memo(t"the name of the machine the daemon runs on") machine: Text,
      @memo(t"the services the daemon is running, each with its port") services: List[Service] )

  case class Job
    ( @memo(t"the job's id, by which it is asked for and called off")
      id: Text,
      @memo(t"what the job is")
      title: Text,
      @memo(t"whether the job is still being carried out")
      running: Boolean,
      @memo(t"how much of the job is done, from 0 to 1, where that is known")
      progress: Optional[Double],
      @memo(t"a short phrase about how the job is going; empty where there is none")
      state: Text,
      @memo(t"where the job's own view is, as a URL or a path of the tool's front-end")
      destination: Optional[Text],
      @memo(t"when the job began, ISO 8601 in UTC")
      started: Instant over Unix,
      @memo(t"when the job ended; absent while it is running")
      finished: Optional[Instant over Unix],
      @memo(t"`succeeded`, `failed`, `cancelled` or `timed-out`; absent while it is running")
      outcome: Optional[Text],
      @memo(t"who asked for the job: `human`, an agent's name, `mcp`, or `remote`")
      invoker: Text )

  given serviceEncodable: Service is Json.Encodable = Json.EncodableDerivation.derived
  given daemonEncodable: Daemon is Json.Encodable = Json.EncodableDerivation.derived
  given jobEncodable: Job is Json.Encodable = Json.EncodableDerivation.derived
  given serviceSchematic: Service is Schematic over JsonSchema = JsonSchema.derived
  given daemonSchematic: Daemon is Schematic over JsonSchema = JsonSchema.derived
  given jobSchematic: Job is Schematic over JsonSchema = JsonSchema.derived

  // The schemas of the types above, by name, for a tool to list among its own in the schema
  // it publishes.
  def schemas: List[(Text, JsonSchema)] =
    inline def of[value: Schematic over JsonSchema]: JsonSchema = value.schema()
    List(t"Service" -> of[Service], t"Daemon" -> of[Daemon], t"Job" -> of[Job])

  // A job as an agent is told of it.
  def summary(job: _root_.pyrocosm.Job): Job =
    val progress: Optional[Double] = job.status match
      case Status.Fraction(value) => value
      case _                      => Unset

    val destination: Optional[Text] = job.destination.let:
      case Inline.Destination.External(url)         => url
      case Inline.Destination.Local(path, fragment) => fragment.lay(path) { part => t"$path#$part" }
      case _                                        => Unset

    Job
      ( job.id, Inline.plain(job.title), job.running, progress, Inline.plain(job.state),
        destination, job.started, job.finished, job.outcome.let(_.word), job.invoker )

  // The daemon of `tool`, which this process is, and the services of that tool it is running
  // (`Tool.services`).
  def daemon(tool: Text, version: Text): Daemon =
    val prefix: Text = t"$tool/"

    val services: List[Service] = Tool.services.bind: (key, port) =>
      if key.starts(prefix) then List(Service(key.skip(prefix.length), port)) else Nil

    Daemon
      ( tool, version, _root_.pyrocosm.Platform.pid, _root_.pyrocosm.Platform.hostname,
        services.stdlib.sortBy(_.name.s).to(List) )

// The MCP server every tool's is made from: its session, its version, its documentation, and
// the tools every daemon answers, which are what it is and serves (`daemon`) and its jobs
// (`jobs`, `job`, `cancel`), from the daemon's registry (`Jobs.shared`). A tool gives its
// name, its description and `release`, its version as it is written, and adds tools of its
// own.
//
// A server's specification is derived from the methods its own object declares, with the
// annotations of whatever they override. So a tool has each of the four by overriding it, in
// a line (`override def jobs(): List[McpServer.Job] = super.jobs()`), which is also where it
// changes one: a tool whose runs have ids of their own answers `cancel` for those as well. A
// resource's URI is in its annotation, and is the tool's own (`fume://docs`), so a tool
// declares its resources itself, from `documentation` and `McpServer.schemas`.
abstract class McpServer(tool: Text) extends Mcp.Server():
  class Session() extends Mcp.Session
  def initialize(): Session = new Session()

  def name: Text = tool
  def prompts: List[Mcp.Prompt] = Nil

  // The tool's version as it is written. A development build's is a tree hash, which is no
  // semver; such a build serves as 0.0.0.
  def release: Text
  def version: Semver = safely(release.as[Semver]).or(unsafely(t"0.0.0".as[Semver]))

  // The registry the jobs are read from, which is the daemon's.
  def registry: Jobs = Jobs.shared

  // The documentation, which the tool's build puts in its jar as `<tool>/<document>`.
  def document: Text = t"mcp.md"

  lazy val documentation: Text =
    Resources.text(t"$tool/$document")
    . or(t"The documentation was not bundled with this build of $tool.")

  @tool
  @about
    ( "This tool's daemon: its version, its pid, the machine it runs on, and the services it " +
      "is running, each with the port it is reached on" )
  def daemon(): McpServer.Daemon = McpServer.daemon(tool, release)

  @tool
  @about
    ( "The jobs this daemon is carrying out and has lately carried out, the newest first, " +
      "whoever asked for each: a job which is `running` has no `outcome` yet" )
  def jobs(): List[McpServer.Job] = registry.all().to[List].map(McpServer.summary(_))

  @tool
  @about("The job of an id, as `jobs` lists it; none, where the daemon has no such job")
  def job(id: Text): List[McpServer.Job] =
    registry(id).lay(Nil: List[McpServer.Job]) { job => List(McpServer.summary(job)) }

  @tool
  @about
    ( "Calls off a job which is running, by its id, as whoever asked for it would: `true` if " +
      "it was running, and it ends, as `cancelled`, once whatever is carrying it out notices" )
  def cancel(id: Text): Boolean = registry.cancel(id)
