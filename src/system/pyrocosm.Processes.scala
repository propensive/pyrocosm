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

import logging.silentLogging
import workingDirectories.javaBaseWorkingDirectory

// A process started and left to run: its output discarded, or appended to `log`, its input
// `/dev/null`, so that it outlives the invocation that started it and holds no terminal.
// What every tool that spawns a server of its own — the machine's hub, a REPL's socket
// server — does, once, which is guillotine's `detach`. The child's environment is this
// process's with `environment` added, or `environment` alone if `inherit` is false; a log's
// parent directories are created. And a process run to its end, for its status and what it
// said (`run`).
object Processes:
  // The environment a child is given: exactly `variables`.
  private def exactly(variables: Map[Text, Text]): Environment =
    new Environment:
      def variable(name: Text): Optional[Text] = variables.at(name)
      override def entries: Optional[Map[Text, Text]] = variables

  // This process's variables with `added` over them, or `added` alone.
  private def environment(added: List[(Text, Text)], inherit: Boolean): Environment =
    val own: Map[Text, Text] =
      if !inherit then Map() else environments.javaBaseEnvironment.entries.or(Map())

    exactly(own + added.to[Map])

  def detach
    ( command:     List[Text],
      environment: List[(Text, Text)] = Nil,
      log:         Optional[Text]     = Unset,
      inherit:     Boolean            = true )
  :   Boolean =

    given Environment = this.environment(environment, inherit)
    // A log is named as text, as the tools hold it, which guillotine takes as any path.
    given (Text is Abstractable across Paths to Text) = (text: Text) => text
    val executable: Command = Command(command*)

    val started: Optional[Pid] =
      try safely(log.lay(executable.detach())(executable.detach(_)))
      catch case _: Exception => Unset

    started.present

  // What a process run to its end left: its exit status, and its output with its errors, as
  // they were written. `ok` for a status of zero.
  case class Ran(status: Int, output: Text):
    def ok: Boolean = status == 0

  // Runs `command` to its end, in `directory` if one is given, and gives its status and
  // everything it wrote, standard output and errors interleaved as they were written, which is
  // how a tool another tool drives (a linker, a package manager, `keytool`) is read when it
  // fails. Its environment is this process's with `environment` added, or `environment` alone
  // if `inherit` is false. A command which cannot be started has a status of -1 and says so.
  //
  // The JDK's `ProcessBuilder`, here and nowhere else: guillotine reads a process's output and
  // its errors apart, each from its own pipe, and has no way to have the process write both to
  // one, which is the only way to keep their order.
  def run
    ( command:     List[Text],
      environment: List[(Text, Text)] = Nil,
      directory:   Optional[Text]     = Unset,
      inherit:     Boolean            = true )
  :   Ran =

    try
      val arguments: java.util.ArrayList[String] = java.util.ArrayList()
      command.each { (argument: Text) => arguments.add(argument.s) }
      val builder: java.lang.ProcessBuilder = java.lang.ProcessBuilder(arguments)
      val variables: java.util.Map[String, String] = builder.environment.nn
      if !inherit then variables.clear()
      environment.each { (key, value) => variables.put(key.s, value.s) }
      directory.let { (directory: Text) => builder.directory(java.io.File(directory.s)) }
      builder.redirectErrorStream(true)
      val process: java.lang.Process = builder.start().nn
      val output: Text = String(process.getInputStream.nn.readAllBytes().nn, "UTF-8").tt
      Ran(process.waitFor(), output)
    catch case _: Exception =>
      Ran(-1, t"${command.head.or(t"the command")} could not be started")
