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

import soundness.{Board as _, Job as _, Status as _, *}

import probates.cancelProbate
import proscenium.List
import strategies.throwUnsafely
import threads.platformThreads

// What a daemon is doing, as another machine sees it: the activities which reach the swarm, and
// the registry of jobs which puts a daemon's work there whether or not anybody is watching it.
object JobsTests extends Suite(m"Pyrocosm job tests"):
  private def await(attempts: Int)(condition: => Boolean)(using Monitor): Unit =
    if attempts > 0 && !condition then
      snooze(0.2*Second)
      await(attempts - 1)(condition)

  private def activity(id: Text, title: Text): Activity =
    Activity(id, Inline.text(title), Status.Fraction(0.5))

  // What machine A saw of machine B's work.
  private case class Watched
    ( unattached: (Int, Int),
      attached:   List[Text],
      origin:     Boolean,
      detached:   Int )

  // What machine A saw of a job of machine B's daemon, which no front-end showed.
  // `asked` is whether A saw when the job started, as B's registry has it, and who asked.
  private case class Registered
    ( begun: List[Text], progressed: Boolean, ended: Int, kept: Boolean, asked: (Boolean, Text) )

  def run(): Unit =
    suite(m"The registry"):
      test(m"a job is running from when it begins, and is the newest"):
        val jobs: Jobs = Jobs()
        val first: Job = jobs.begin(Inline.text(t"first"), t"human")()
        val second: Job = jobs.begin(Inline.text(t"second"), t"claude", id = t"run-7")()

        ( jobs.all().to[List].map(_.id) == List(t"run-7", first.id), first.id != second.id,
          jobs.running.size, jobs(t"run-7").let(_.invoker), first.running )

      . assert(_ == (true, true, 2, t"claude", true))

      test(m"its progress is kept while it runs, and not once it has ended"):
        val jobs: Jobs = Jobs()
        val job: Job = jobs.begin(Inline.text(t"a run"), t"human")()
        jobs.progress(job.id, Status.Fraction(0.5), Inline.text(t"green so far"))
        val during: Optional[Job] = jobs(job.id)
        jobs.finish(job.id, Job.Outcome.Failed)
        jobs.progress(job.id, Status.Fraction(0.9))
        val after: Optional[Job] = jobs(job.id)

        ( during.let(_.status), during.let { job => Inline.plain(job.state) },
          after.let(_.status), after.let(_.outcome), after.let(_.finished.present),
          jobs.activities.size )

      . assert:
          _ ==
            ( Status.Fraction(0.5), t"green so far", Status.Fraction(0.5), Job.Outcome.Failed,
              true, 0 )

      test(m"a job is called off by its hook, once, and only while it runs"):
        val jobs: Jobs = Jobs()
        var calls: Int = 0
        val job: Job = jobs.begin(Inline.text(t"a run"), t"mcp") { () => calls += 1 }
        val running: Boolean = jobs.cancel(job.id)
        jobs.finish(job.id, Job.Outcome.Cancelled)
        (running, jobs.cancel(job.id), jobs.cancel(t"no-such-job"), calls)

      . assert(_ == (true, false, false, 1))

      test(m"the jobs which have ended are kept to a number, and those running always"):
        val jobs: Jobs = Jobs(kept = 2)
        val running: Job = jobs.begin(Inline.text(t"long"), t"human")()

        List(t"a", t"b", t"c").each: name =>
          jobs.begin(Inline.text(name), t"human", id = name)()
          jobs.finish(name, Job.Outcome.Succeeded)

        (jobs.all().to[List].map(_.id) == List(t"c", t"b", running.id), jobs.running.size)

      . assert(_ == (true, 1))

      test(m"each outcome has its one word"):
        import Job.Outcome.*
        List(Succeeded, Failed, Cancelled, TimedOut).map(_.word)

      . assert(_ == List(t"succeeded", t"failed", t"cancelled", t"timed-out"))

    suite(m"Jobs and the presence"):
      test(m"a running job is among the presence's activities, with no interface attached"):
        val presence: Presence = Presence()
        val job: Job = presence.jobs.begin(Inline.text(t"a build"), t"human", id = t"build-1")()
        val during: List[Text] = presence.local().to[List].map(_.id)
        presence.jobs.finish(job.id, Job.Outcome.Succeeded)
        (during, presence.local().size)

      . assert(_ == (List(t"build-1"), 0))

      test(m"a job an attached interface shows too is there once, as the interface shows it"):
        val presence: Presence = Presence()
        val interface: Interface = Interface(Inline.text(t"work"), Nil)
        interface.activities() = Sequence(activity(t"build-1", t"as the board shows it"))
        presence.attach(interface)
        presence.jobs.begin(Inline.text(t"as the registry has it"), t"human", id = t"build-1")()
        presence.jobs.begin(Inline.text(t"another"), t"human", id = t"build-2")()

        presence.local().to[List].map { activity => (activity.id, Inline.plain(activity.title)) }

      . assert(_ == List((t"build-1", t"as the board shows it"), (t"build-2", t"another")))

      // What a board shown in the terminal has in its band: its own progress, and then what
      // else the daemon is doing.
      test(m"the running jobs stand beside a board's own progress, after it, and not the ended"):
        val jobs: Jobs = Jobs()
        val board: Board = Board(t"fury: build")
        board.gauge(Status.Fraction(0.5), t"Building")
        jobs.begin(Inline.text(t"another build"), t"claude", id = t"build-2")()
        jobs.begin(Inline.text(t"a finished build"), t"human", id = t"build-3")()
        jobs.finish(t"build-3", Job.Outcome.Succeeded)

        jobs.beside(board.interface.activities()).to[List].map: activity =>
          (activity.id, Inline.plain(activity.title))

      . assert(_ == List((t"progress", t"Building"), (t"build-2", t"another build")))

      test(m"a board of a job is that job, once, by its own gauge, and says who asked for it"):
        val jobs: Jobs = Jobs()
        val job: Job = jobs.begin(Inline.text(t"as the registry has it"), t"claude")()
        val board: Board = Board(t"fury: build", job = job.id)
        board.gauge(Status.Fraction(0.5), t"Building")

        jobs.beside(board.interface.activities()).to[List].map: activity =>
          ( activity.id == job.id, Inline.plain(activity.title), activity.status,
            activity.started == job.started, activity.invoker )

      . assert(_ == List((true, t"Building", Status.Fraction(0.5), true, t"claude")))

      test(m"an interface which mirrors the registry shows its running jobs"):
        val jobs: Jobs = Jobs()
        val interface: Interface = Interface(Inline.text(t"work"), Nil)
        jobs.mirror(interface)
        jobs.begin(Inline.text(t"a run"), t"human", id = t"run-1")()
        val during: List[Text] = interface.activities().to[List].map(_.id)
        jobs.finish(t"run-1", Job.Outcome.Succeeded)
        (during, interface.activities().size)

      . assert(_ == (List(t"run-1"), 0))

    suite(m"A job, from another machine"):
      // Machine B's daemon begins a job, and no front-end shows anything: machine A sees it
      // from when it begins, sees how far it has got, and sees it go when it ends, while B's
      // registry keeps how it ended.
      val registered: Registered = Filing.temporary: scratch =>
        supervise:
          TwoMachines(scratch, t"watcher2", t"worker2", Nil, Nil): (watcher, worker) =>
            val presence: Presence = Presence()
            Presences.start(worker, presence)

            val job: Job = presence.jobs.begin(Inline.text(t"a piped run"), t"claude")()
            await(50)(watcher.activities().size == 1)
            val begun: List[Text] = watcher.activities().to[List].map(_(1).id)

            val asked: (Boolean, Text) =
              watcher.activities().head.let(_(1)).lay((false, t"")): (activity: Activity) =>
                (activity.started == job.started, activity.invoker.or(t""))

            presence.jobs.progress(job.id, Status.Fraction(0.75))
            await(50)(watcher.activities().exists(_(1).status == Status.Fraction(0.75)))

            val progressed: Boolean =
              watcher.activities().exists(_(1).status == Status.Fraction(0.75))

            presence.jobs.finish(job.id, Job.Outcome.Succeeded)
            await(50)(watcher.activities().nil)

            Registered
              ( begun.map { id => if id == job.id then t"the job" else id }, progressed,
                watcher.activities().size,
                presence.jobs(job.id).let(_.outcome) == Job.Outcome.Succeeded, asked )

      test(m"a job nobody watches is seen from another machine while it runs"):
        (registered.begun, registered.progressed)

      . assert(_ == (List(t"the job"), true))

      test(m"the other machine sees when the job started, and who asked for it"):
        registered.asked

      . assert(_ == (true, t"claude"))

      test(m"it is gone from there when it ends, and its own daemon keeps how it ended"):
        (registered.ended, registered.kept)

      . assert(_ == (0, true))

    suite(m"An interface's activities, from another machine"):
      // Machine B's daemon has an interface with work in flight. Until a front-end shows the
      // interface, which is when it is attached to the daemon's presence, nothing of the work
      // is published; once one does, machine A sees it, and sees it end.
      val watched: Watched = Filing.temporary: scratch =>
        supervise:
          TwoMachines(scratch, t"watcher1", t"worker1", Nil, Nil): (watcher, worker) =>
            val presence: Presence = Presence()
            val seen: Presence = Presence()
            Presences.start(worker, presence)
            Presences.start(watcher, seen)

            val interface: Interface = Interface(Inline.text(t"work"), Nil)
            interface.activities() = Sequence(activity(t"run-1", t"a run nobody watches"))
            snooze(3.0*Second)
            val unattached: (Int, Int) = (presence.local().size, watcher.activities().size)

            presence.attach(interface)
            await(50)(watcher.activities().size == 1 && seen.remote().size == 1)
            val attached: List[Text] = watcher.activities().to[List].map(_(1).id)

            val origin: Boolean =
              seen.remote().to[List].map(_(0)).all: origin =>
                origin.tool == t"worker1" && !origin.local

            presence.detach(interface)
            await(50)(watcher.activities().nil)
            Watched(unattached, attached, origin, watcher.activities().size)

      test(m"work no front-end shows is not published, and no other machine sees it"):
        watched.unattached

      . assert(_ == (0, 0))

      test(m"work a front-end shows is seen from another machine, as that machine's"):
        (watched.attached, watched.origin)

      . assert(_ == (List(t"run-1"), true))

      test(m"it is gone from the other machine when the front-end no longer shows it"):
        watched.detached

      . assert(_ == 0)
