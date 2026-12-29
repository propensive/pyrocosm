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

// The ports which are fixed for Pyrocosm and its tools: the one table of them, so that no two
// are given one number and each constant is defined once. Each is a default, which a setting
// may change, except the hub's, which the hub leaves for another only while it is taken. A
// port added later takes a number no entry here has.
object Ports:
  // The machine's web origin, which the hub serves every tool's front-end under.
  val hub: Int = 8090

  // Where Fume's daemon accepts other machines' runs, and where it serves its MCP server.
  val fumeListener: Int = 8091
  val fumeMcp: Int = 8092

  // Where a machine's gateway accepts other machines onto its swarm.
  val gateway: Int = 8093

  // Where Fury's daemon accepts other machines' work.
  val furyWork: Int = 8094

  // Where `fuel present` serves a presentation.
  val fuelPresent: Int = 8061

  // Flame's REPL, for a session which is not in the daemon's own terminal.
  val flameRepl: Int = 4319

  // Every fixed port by its name, in the order of their numbers.
  val all: List[(Text, Int)] =
    List
      ( t"flame-repl"    -> flameRepl,
        t"fuel-present"  -> fuelPresent,
        t"hub"           -> hub,
        t"fume-listener" -> fumeListener,
        t"fume-mcp"      -> fumeMcp,
        t"gateway"       -> gateway,
        t"fury-work"     -> furyWork )

  // A port as it is written: a whole number from 0 to 65535, in digits alone, where 0 asks for
  // any free port. Anything else is not a port, and is `Unset`, for whoever reads it to say so.
  def parse(text: Text): Optional[Int] =
    val digits: Boolean = text != t"" && text.length <= 5 && text.chars.all(_.isDigit)

    if !digits then Unset else safely(text.as[Int]).let: number =>
      if number <= 65535 then number else Unset
