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

import anthology.Toolchain

// A compiler held open: one base context, whose symbol table lasts from one compile to the
// next, so that a compile pays to type its own sources and not to load the classpath again.
// It is what a REPL keeps for its lines and a documentation tool for its fragments, and each
// wrote its own; this is the two as one.
//
// Two properties of anthology's session shape it. The session is lent to a block, and dotc
// pins a context base to the thread of its first run: so the session is opened, and every
// compile and probe of it runs, on one thread of the session's own (a parasite `Lane`, with a
// stack as deep as the compiler's recursion needs), and a caller hands its work over and waits
// for the answer. Nothing of the compiler leaves that thread but plain data.
//
// And a session fixes its options and classpath when it is opened, so a change to either is a
// new session: the owner `retire`s this one and makes another, which costs one cold compile
// and loses only what was in the symbol table. A session also ends itself, by answering
// `alive` with false: when a compile crashes, or a probe dies of an `Error`, since the
// compiler's context may then be half-updated; and when its compiler has had `runLimit` runs.
object CompilerSession:
  // The monitor of what is nobody's child: a session's thread, and what waits on it. It is
  // the JVM's, and is not a session's, nor a user of one's, to account for.
  private def orphans: Monitor =
    caps.unsafe.unsafeAssumePure(caps.unsafe.unsafeDiscardUses(unsupervised.orphanMonitor))

  // dotc's typer and erasure recurse deeply, and the thread is one per session, so the
  // reservation costs nothing per compile.
  val stack: Memory = 64.mib

  // How many runs a compiler is given before its session ends. dotc numbers its runs in
  // sixteen bits of a `Period` and does not stop at the last, 65535: the run after it is
  // numbered from nothing again, and every symbol the session loaded before it then fails the
  // compiler's check that it was not made in a later run than this one.
  val runs: Int = 60000

  // What a compile gave: how it ended, the compiler's notices, and what it emitted (classfiles
  // and TASTy), each by its path on the classpath that the output constitutes.
  case class Compiled
    ( result: Compiler.Result, notices: List[Compiler.Notice], classes: Map[Text, Data] ):

    def succeeded: Boolean = result == Compiler.Result.Success

    def crashed: Boolean = result match
      case Compiler.Result.Crash(_) => true
      case _                        => false

  // Stands in for a cause where a session which has ended is asked to compile.
  class Ended() extends Exception("the compiler session has ended")

  // What the session's thread holds of anthology's session: its compiles and its front end.
  // A successful compile's output is written beneath `output`, where one is given.
  private trait Held:
    def compile(sources: Map[Text, Text], output: Optional[Text]): Compiled
    def frontend: Optional[Scalac.Session.Frontend]

  // A session of `scalac` on `classpath`, on a thread of its own named `name` with a stack of
  // `stack`, whose compiler is given `runLimit` runs. The compiler is the contextual
  // `Scalac.Loading`'s; only one in anthology's own classloader (`Scalac.Loading.Shared`) has a
  // front end to `probe`. The session is opened by its first compile or probe, so making one
  // costs a thread and nothing else.
  def apply[version <: Scalac.Versions]
    ( scalac:    Scalac[version, Toolchain.Universe.Classfile],
      classpath: LocalClasspath,
      stack:     Memory = stack,
      runLimit:  Int    = runs,
      name:      Text   = t"pyrocosm-compiler" )
    ( using System, Scalac.Loading )
  :   CompilerSession =

    val setup: Scalac.Setup[version, Toolchain.Universe.Classfile] = scalac.on(classpath)
    val opening: () -> Held = caps.unsafe.unsafeAssumePure { () => open(setup) }
    new CompilerSession(Lane(name, stack), true, runLimit, opening)

  // A session on a thread which is not its own: `lane`'s, which other sessions may share, and
  // which the session's `retire` leaves open. It is for a tool which keeps several compilers
  // and other work on the compiler besides (tokenizing, which uses the compiler's scanner), all
  // of which must run on one thread where they share a compiler's context base.
  def sharing[version <: Scalac.Versions]
    ( lane:      Lane,
      scalac:    Scalac[version, Toolchain.Universe.Classfile],
      classpath: LocalClasspath,
      runLimit:  Int = runs )
    ( using System, Scalac.Loading )
  :   CompilerSession =

    val setup: Scalac.Setup[version, Toolchain.Universe.Classfile] = scalac.on(classpath)
    val opening: () -> Held = caps.unsafe.unsafeAssumePure { () => open(setup) }
    new CompilerSession(lane, false, runLimit, opening)

  // A thread for sessions to share, as `apply` makes one for a session of its own.
  def lane(name: Text = t"pyrocosm-compiler", stack: Memory = stack): Lane = Lane(name, stack)

  // Runs `body` on `lane`'s thread and waits for it, or directly when already there. What the
  // body throws is thrown here. The task which carries it is nobody's child: a lane outlives
  // any one caller's supervisor, so it runs under the orphan monitor.
  def exclusive[result](lane: Lane)(body: => result): result =
    if lane.current then body else
      import strategies.throwUnsafely
      import probates.cancelProbate
      given Monitor = CompilerSession.orphans

      // The caller waits for the body, which so retains nothing longer than the caller does.
      val block: () -> result = caps.unsafe.unsafeAssumePure { () => body }
      lane.submit(block).await()

  // Opens anthology's session, on the calling thread, which must be the one every later use
  // of it is on. anthology lends its session to a block, and holds nothing which is released
  // when the block ends (the session is memory alone), so what is made of it here is vouched
  // pure, and outlives the block.
  private def open[version <: Scalac.Versions]
    ( setup: Scalac.Setup[version, Toolchain.Universe.Classfile] )
    ( using System, Scalac.Loading )
  :   Held =

    import strategies.throwUnsafely
    given (Compiler.Event is Loggable) = Loggable.silent[Compiler.Event]
    given Monitor = CompilerSession.orphans

    // The directory a compile's output is saved beneath is already text here, having been
    // taken from whatever kind of path the caller had, on the caller's thread.
    given (Text is Abstractable across Paths to Text) = (text: Text) => text

    setup.session:
      caps.unsafe.unsafeAssumePure:
        new Held:
          def compile(sources: Map[Text, Text], output: Optional[Text]): Compiled =
            val process = compilation.compile(sources)
            val result: Compiler.Result = process.complete()
            if result == Compiler.Result.Success then output.let(process.save(_))

            val classes: Map[Text, Data] =
              process.classfiles.to[List].map { (path, data) => (path.encode, data) }.to[Map]

            Compiled(result, process.notices, classes)

          // Asked afresh at each use: a crash replaces the compiler and its context.
          def frontend: Optional[Scalac.Session.Frontend] =
            try compilation.frontend catch case _: Compiler.Error => Unset

final class CompilerSession private
  ( lane: Lane, own: Boolean, runLimit: Int, opening: () -> CompilerSession.Held ):

  import CompilerSession.{Compiled, Held}

  // The session, once opened; touched on the lane's thread alone.
  @caps.unsafe.untrackedCaptures
  private var held: Optional[Held] = Unset

  // Set once a compile has crashed, a probe has died of an `Error`, or the session could not
  // be opened; and before the answer is handed over, so that whoever receives it already sees
  // the session as ended.
  private val spent: Atomic[Boolean] = Atomic(false)
  private val retired: Atomic[Boolean] = Atomic(false)

  // The number of the compiler's last run, where it has a front end to say so, and otherwise
  // how many compiles and probes the session has been asked for.
  private val used: Atomic[Int] = Atomic(0)

  // Guards the lane against a block submitted after it has closed, which would never be run.
  private val mutex: Mutex = Mutex()

  // Whether the session can still be asked: it has not been retired, nothing has left its
  // compiler in doubt, and its compiler has runs to spare. An owner makes a fresh session in
  // place of one which is not.
  def alive: Boolean = !retired() && !spent() && used() < runLimit

  // The runs the compiler has had, as far as the session can say.
  def runs: Int = used()

  // Ends the session: its thread too, if the thread is its own, once what it is doing is
  // done. True if this call ended it.
  def retire(): Boolean = mutex:
    val first: Boolean = !retired()
    retired() = true
    if first && own then lane.close()
    first

  // Runs `block` on the lane's thread with the session, opening it first if this is its first
  // use; `otherwise` if the session has been retired or could not be opened.
  private def serve[result](otherwise: -> result)(block: Held -> result): result =
    def here(): result =
      if held.absent && !spent() then
        try held = opening() catch case _: Throwable => spent() = true

      held.lay(otherwise)(block(_))

    if lane.current then here() else
      import strategies.throwUnsafely
      import probates.cancelProbate
      given Monitor = CompilerSession.orphans
      val job: () -> result = caps.unsafe.unsafeAssumePure { () => here() }
      val task = mutex { if retired() then Unset else lane.submit(job) }
      task.lay(otherwise)(_.await())

  // The compiler's count of its runs, taken after each use: asking spends one.
  private def count(session: Held): Unit =
    used() = session.frontend.let(_.compiler.nextRunId).or(used() + 1)

  // Compiles `sources`, each a unit's text under its name, as one run, and waits for it. A
  // compile which crashes ends the session, as does one asked of a session which has ended:
  // its result is then a crash, which a caller already knows how to show.
  def compile(sources: Map[Text, Text]): Compiled = compiling(sources, Unset)

  // The same, with what a successful compile emitted written beneath `output`: a directory on
  // the session's own classpath, where a later compile's macros and a class loader find it. A
  // compile which fails leaves the directory as it was.
  def compile[path: Abstractable across Paths to Text](sources: Map[Text, Text], output: path)
  :   Compiled =

    compiling(sources, output.generic)

  private def compiling(sources: Map[Text, Text], output: Optional[Text]): Compiled =
    def crash(error: Throwable): Compiled =
      Compiled(Compiler.Result.Crash(error.stackTrace), Nil, Map())

    serve(crash(CompilerSession.Ended())): (session: Held) =>
      val outcome: Compiled =
        try session.compile(sources, output) catch case error: Throwable => crash(error)

      if outcome.crashed then spent() = true else count(session)
      outcome

  // Runs `body` on the session's thread with its front end (its compiler and the context
  // which holds everything the session has compiled), for typing a source in the session
  // without compiling it, as typechecked highlighting does. Nothing if the session has ended,
  // has no front end, or the body threw; an `Error` thrown ends the session. The result must
  // be plain data: the front end's values are good on that thread alone.
  def probe[result](body: Scalac.Session.Frontend => result): Optional[result] =
    // The caller waits for the body, which so retains nothing longer than the caller does.
    val probing: Scalac.Session.Frontend -> result = caps.unsafe.unsafeAssumePure(body)

    serve[Optional[result]](Unset): (session: Held) =>
      val result: Optional[result] =
        try session.frontend.let(probing(_)) catch
          case _: Exception => Unset

          case _: Throwable =>
            spent() = true
            Unset

      if !spent() then count(session)
      result
