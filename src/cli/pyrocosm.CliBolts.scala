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

// The bolt codes of the command line every tool has, `↯/f.14`: the subdivision of this module
// in the letter Pyrocosm shares with its tools (`Bolts`). The record of what every code means
// is `bolt.tel`, at the root.
object CliBolts:
  // The code of the `error`th error of the command line, or of its `variant`th variant.
  def apply(error: Int, variant: Int = 0): fulminate.Bolt = Bolts(Bolts.cli, error, variant)

  // Each is a failure a command reports other than through an error type, printed after its
  // code's label (`Tool#complain`): a command line which was not understood; a subcommand not
  // implemented yet; a tool with no web front-end asked to serve one, or to stop serving one
  // it was not serving; a machine or a credential which is not configured; completions, a
  // manpage or a newer release which could not be put in place; no newer release to put there;
  // a daemon with no node on the swarm; a failure nothing anticipated, which escaped a
  // command to the backstop (`Tool#backstop`); a port which is written as something which
  // is not one (`Tool#misported`); and a hub which did not start when it was restarted.
  final val usage         = 1
  final val unimplemented = 2
  final val noWeb         = 3
  final val notServing    = 4
  final val noMachine     = 5
  final val noCredential  = 6
  final val installFailed = 7
  final val upgradeFailed = 8
  final val noUpgrade     = 9
  final val noNode        = 10
  final val crashed       = 11
  final val notPort       = 12
  final val noHub         = 13
