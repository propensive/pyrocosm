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

// Excluded from the umbrella: `Channel` (anticipation), `Control` (coaxial), `Glyph` (phoenicia)
// and `Language` (cosmopolite), which would outrank this package's own definitions, since a
// wildcard import beats a package member declared in another file.
import soundness.{Channel as _, Control as _, Filter as _, Glyph as _, Language as _, Origin as _,
  Status as _, *}

import codepages.utf8Codepage
import discriminables.jsonByKindDiscriminable
import errorDiagnostics.emptyDiagnostics
import formatting.compactJsonFormatting
import formatting.indentedCssFormatting
import harlequin.Scala
import logging.silentLogging
import palettes.solarizedDarkGaugePalette
import strategies.throwUnsafely
import tableStyles.thickTableStyle
import termcapDefinitions.xtermTrueColorTermcap
import textMetrics.uniformMetric

// The band of gauges a frontend draws its activities as.
object BandTests extends Suite(m"Pyrocosm band tests"):
  def run(): Unit =
    val renderer = TerminalRenderer()

    test(m"grouped gauges are a band, each bar half its row, with no row between them"):
      val long = t"a caption which is a good deal longer than the half of the row it has"

      val gauges: List[Block] =
        List(t"work", long).map { text => Block.Gauge(Status.Fraction(0.3), Inline.text(text)) }

      val lines = renderer.block(Block.Group(gauges), 60).map(_.plain)

      ( lines.map(_.length),
        lines.map { line => line.s.indexOf("work").max(line.s.indexOf("a caption")) },
        lines.map(_.s.trim.nn.endsWith("…")) )

    . assert(_ == (List(60, 60), List(31, 31), List(false, true)))

    test(m"a gauge which is not grouped has the row its caption leaves, as before"):
      renderer.block(Block.Gauge(Status.Fraction(0.3), Inline.text(t"work")), 60).map(_.plain)
      . map(_.s.indexOf("work"))

    . assert(_ == List(56))

    test(m"a group which is not all gauges is no band"):
      val gauge: Block = Block.Gauge(Status.Fraction(0.3), Inline.text(t"work"))
      val lines = renderer.block(Block.Group(List(Block.paragraph(t"first"), gauge)), 60)
      lines.map(_.plain.s.indexOf("work"))

    . assert(_ == List(-1, 56))

    test(m"activities are one band, and none are nothing"):
      val activities: List[Activity] =
        List(t"hamlet", t"macbeth").map: play =>
          Activity(play, Inline.text(play), Status.Fraction(0.5))

      val band = Activity.band(activities.to[Sequence])

      val grouped: Boolean = band.head.lay(false):
        case Block.Group(content) => content == activities.map(Activity.block(_))
        case _                    => false

      (Activity.band(Sequence()).nil, band.count(_ => true), grouped)

    . assert(_ == (true, 1, true))
