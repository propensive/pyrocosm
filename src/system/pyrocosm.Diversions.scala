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

import java.io as ji

import soundness.*

// The JVM's `System.out` and `System.err`, for one thread at a time. Each is a single global,
// so a daemon running two pieces of user code at once (two scripts, two REPL lines, two test
// suites) cannot redirect and restore them around each: one would clobber the other's. This
// is Soundness's `Stdio.divert`, which keeps one dispatcher on each stream for the whole JVM,
// routing every write to the stdio the writing thread is diverted to, or to the real stream
// for a thread which is not; a thread started under a diversion starts diverted the same way.
// `threaded` remains for the callers which hold streams and not a `Stdio`: new code calls
// `Stdio.divert`. Two dispatchers, this object's own and Soundness's, each installed over the
// other, was what there was before, and neither then saw every write.
object Diversions:
  private def printing(stream: ji.OutputStream): ji.PrintStream = stream match
    case stream: ji.PrintStream => stream
    case stream                 => ji.PrintStream(stream, true, "UTF-8")

  // Routes this thread's `System.out` and `System.err`, and Scala's `Console`, to `out` and
  // `err` for the duration of `block`, then restores whatever they were before, so captures
  // nest; both are flushed when the block ends.
  def threaded[result](out: ji.OutputStream, err: ji.OutputStream)(block: => result): result =
    val stdio: Stdio =
      Stdio(printing(out), printing(err), java.lang.System.in, termcapDefinitions.basicTermcap)

    Stdio.divert(stdio)(block)

  // The same, with the streams of a `Stdio`.
  def threaded[result](stdio: Stdio)(block: => result): result = Stdio.divert(stdio)(block)
