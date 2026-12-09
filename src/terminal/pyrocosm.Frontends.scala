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

import soundness.{Control as _, Status as _, *}
import gigantism.Every

// The frontend for a command run from a shell, chosen by what its output goes to (see
// `Medium`): a `TerminalFrontend`, on a screen, and a `PlainFrontend` otherwise, which prints
// the interface's main panel and no more. An application asks for this one rather than
// constructing either, and so never decides.
object Frontends:
  def console
    ( occupancy: Optional[Tui.Occupancy] = Unset,
      theme:     TerminalTheme           = TerminalTheme.default )
    ( using resident:    Resident,
            console:     Console,
            monitor:     Monitor,
            probate:     Probate,
            environment: Environment,
            features:    Every[Terminal.Feature],
            tactic:      Tactic[Terminal.Error],
            metric:      Text is Measurable,
            hyphenation: Hyphenation,
            tableStyle:  Table.Style,
            gauging:     Gauging,
            glyphs:      Gaugeable.Glyphs,
            anchoring:   Tui.Block.Anchoring,
            growth:      Tui.Block.Growth,
            shrink:      Tui.Block.Shrink )
  :   Frontend =

    Medium.detect match
      case Medium.Screen => caps.unsafe.unsafeAssumePure(TerminalFrontend(occupancy, theme))
      case Medium.Stream => PlainFrontend(theme)(using Medium.plain(console.stdio))
