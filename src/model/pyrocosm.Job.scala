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

import scala.caps

import soundness.*

object Job:
  // How a job ended: it did what it was for; it was carried out and what it found was wrong
  // (tests which failed, a build which did not compile); it was called off; or it was given up
  // on for taking too long. Each has one word, which is how it is said to an agent, whichever
  // tool's the job was.
  enum Outcome(val word: Text):
    case Succeeded extends Outcome(t"succeeded")
    case Failed    extends Outcome(t"failed")
    case Cancelled extends Outcome(t"cancelled")
    case TimedOut  extends Outcome(t"timed-out")

// One piece of work a tool's daemon is carrying out, or has carried out: a run of tests, a
// build, a check. It is the daemon's, whoever asked for it and whether or not anybody is
// watching: `invoker` is the word for who did (`human`, `claude`, `mcp`, `remote`), `status`
// how far it has got and `state` a short phrase about how it is going, as an `Activity`'s
// are, `destination` where its own view is, and `outcome` how it ended, once it has.
case class Job
  ( id:          Text,
    title:       List[Inline],
    status:      Status,
    destination: Optional[Inline.Destination],
    started:     Instant over Unix,
    outcome:     Optional[Job.Outcome],
    invoker:     Text,
    state:       List[Inline]                = Nil,
    finished:    Optional[Instant over Unix] = Unset ):

  def running: Boolean = outcome.absent

  // The job as the swarm, a board and a dashboard show it while it runs.
  def activity: Activity = Activity(id, title, status, destination, state, started, invoker)

object Jobs:
  // The registry of the daemon this process is, which is its presence's: what the daemon's
  // commands, its front-ends and its MCP server all register their work in, and read.
  def shared: Jobs = Presence.shared.jobs

// The jobs of one daemon: those running, and the last `kept` which have ended, the newest
// first. A job is begun with a hook by which it is called off, kept here and not in the job,
// which is a value; it is changed as it goes, and finished with how it ended. The running jobs
// are among the activities of the daemon's presence, so they are published to the swarm, and
// shown by every other tool, from when they begin until they end, with no front-end attached
// (`Presence`).
class Jobs(kept: Int = 50):
  val all: Live[Sequence[Job]] = Live(Sequence())

  // The hooks, by job: each the tool's own, which outlives the call that gave it, so it is
  // vouched pure as a `Live`'s wakes are.
  @caps.unsafe.untrackedCaptures
  private var hooks: List[(Text, () -> Unit)] = Nil

  @caps.unsafe.untrackedCaptures
  private var serial: Long = 0L

  def apply(id: Text): Optional[Job] = all().seek(_.id == id)
  def running: Sequence[Job] = all().filter(_.running)
  def activities: Sequence[Activity] = running.map(_.activity)

  // What is shown where `own` is: `own`, and then every running job which is not among them
  // already, by its id. So work which a board or an interface shows for itself, under the id
  // of its job, is shown once, as itself, and every other job of the daemon after it.
  // One of `own` which is a running job says when the job started and who asked for it, as
  // the job does, unless it says so itself.
  def beside(own: Sequence[Activity]): Sequence[Activity] =
    val jobs: Sequence[Activity] = activities
    val ids: Set[Text] = own.map(_.id).to[Set]

    val known: Sequence[Activity] = own.map: (activity: Activity) =>
      jobs.seek(_.id == activity.id).lay(activity): (job: Activity) =>
        activity.copy
          ( started = activity.started.or(job.started),
            invoker = activity.invoker.or(job.invoker) )

    known + jobs.filter { activity => !ids.has(activity.id) }

  // Begins a job, which is running from now. An `id` which is the tool's own, as a run's is
  // in its journal, is kept, and replaces any job which had it; without one the job is given
  // an id which no other job of this daemon has or will have. `cancel` is what calls it off.
  def begin
    ( title:       List[Inline],
      invoker:     Text,
      destination: Optional[Inline.Destination] = Unset,
      id:          Optional[Text]               = Unset,
      status:      Status                       = Status.Indeterminate() )
    ( cancel: () => Unit = () => () )
  :   Job =

    val hook: () -> Unit = caps.unsafe.unsafeAssumePure(cancel)

    synchronized:
      val started: Instant over Unix = now()
      serial += 1
      val named: Text = id.or(t"job-${started.long.show}-${serial.show}")
      val job: Job = Job(named, title, status, destination, started, Unset, invoker)
      hooks = (named, hook) :: hooks.filter(_(0) != named)
      all() = trimmed(job +: all().filter(_.id != named))
      job

  // The running jobs, and of the rest the newest `kept`.
  private def trimmed(jobs: Sequence[Job]): Sequence[Job] =
    val ended: Sequence[Job] = jobs.filter(!_.running)
    if ended.size <= kept then jobs else
      val dropped: scala.collection.immutable.Set[Text] =
        ended.stdlib.drop(kept).map(_.id).toSet

      jobs.filter { job => !dropped.contains(job.id) }

  private def change(id: Text)(lambda: Job => Job): Unit = synchronized:
    all() = all().map { job => if job.id == id && job.running then lambda(job) else job }

  // How far a running job has got, and how it is going. A job which has ended is not changed.
  def progress(id: Text, status: Status, state: List[Inline] = Nil): Unit =
    change(id)(_.copy(status = status, state = state))

  // Where a running job's own view is, once it has one.
  def locate(id: Text, destination: Optional[Inline.Destination]): Unit =
    change(id)(_.copy(destination = destination))

  // Ends a running job: it is no longer among the activities, and is kept as it ended.
  def finish(id: Text, outcome: Job.Outcome): Unit = synchronized:
    val ended: Instant over Unix = now()
    hooks = hooks.filter(_(0) != id)

    all() = trimmed:
      all().map: job =>
        if job.id == id && job.running then job.copy(outcome = outcome, finished = ended) else job

  // Calls a running job off, by its hook: `true` if it was running. The job is ended by
  // whoever is carrying it out, when it notices, with `finish`.
  def cancel(id: Text): Boolean =
    val hook: Optional[() -> Unit] = synchronized:
      if apply(id).let(_.running).or(false) then hooks.seek(_(0) == id).let(_(1)) else Unset

    hook.lay(false): hook =>
      hook()
      true

  // Shows the running jobs as `interface`'s activities, from now on: how a dashboard which
  // shows nothing else of its own there reads the registry, for as long as the daemon runs. A
  // board is not mirrored: one shown in the terminal (`Boards.show`) has the running jobs
  // beside its own progress for as long as it is on the screen, and no longer.
  def mirror(interface: Interface): Unit =
    val show: () => Unit = () => interface.activities.settle(activities).unit
    all.bindWake(show)
    show()
