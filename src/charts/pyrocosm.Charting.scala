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

// A chart as a figure of the page it is shown on. A tool draws its charts with tasseomancy,
// and gives each drawing here: the palette is made from the theme (`palette`), so a chart is
// in the page's colours, and each of those colours is written into the figure as the custom
// property the theme sets it by (`--pyro-chart-fg`, say, with the colour itself to fall back
// on), so the chart follows the page into its dark mode and back without being drawn again.
// Its lettering is set in the page's own label face, by the page's stylesheet: the chart's
// font (`font`) is the generic monospace, which is what a drawing taken out of its page is
// lettered in, and `fontSize` is the size the page's labels have.
//
// A `Plot` is a chart on the page: its figure, and what the tabs were last sent of it, so
// that showing another drawing of the same chart sends only the parts which changed.
object Charting:
  // The palette of a theme: its chart colours (`WebTheme.chartColours`), the axes and the
  // lettering in its foreground.
  def palette(theme: WebTheme = WebTheme.default): ChartPalette =
    val colours: WebTheme.ChartColours = theme.chartColours

    new ChartPalette:
      val series: Sequence[Color in Srgb] = colours.series.map(colour(_)).to[Sequence]
      def background: Color in Srgb = colour(colours.background)
      def foreground: Color in Srgb = colour(colours.foreground)
      def axis: Color in Srgb = foreground
      def grid: Color in Srgb = colour(colours.grid)
      def text: Color in Srgb = foreground

  private def colour(chroma: Chroma): Color in Srgb = chroma.packed.srgb

  // The face a chart is lettered in where no page sets one, and the size of a page's labels.
  val font: Font in Web = new Font(Typeface.Monospace.face, Web.monospace) { type Form = Web }
  val fontSize: Double = 11.5

  // A drawing's markup as a figure has it: every colour of the theme's chart colours which a
  // declaration gives (`fill:#268bd2`) is given as the theme's custom property instead, with
  // the colour to fall back on; a colour of the tool's own is left as it is, and so is one
  // given as an attribute, where a custom property means nothing. The drawing itself is
  // marked as a chart, which is what the stylesheet letters in the label face.
  def themed(markup: Text, theme: WebTheme = WebTheme.default): Text =
    val variables: List[(Text, Text)] =
      theme.chartVariables.map: (name: Text, chroma: Chroma) => (WebTheme.hex(chroma), name)

    def variable(hex: Text): Optional[Text] = variables.seek(_(0) == hex).let(_(1))
    def digit(char: Char): Boolean = (char >= '0' && char <= '9') || (char >= 'a' && char <= 'f')

    // What follows a `#` which a declaration's colon came before: a colour of six digits, if
    // it is one of the theme's, as its property.
    def substituted(before: Text, after: Text): Text =
      val hex: Text = after.keep(6)
      val more: Boolean = after.at(Sept).lay(false)(digit(_))
      val declared: Boolean = before.trim.ends(t":")

      val named: Optional[Text] =
        if !declared || more || hex.length < 6 then Unset else variable(t"#$hex")

      named.lay(t"#$after"): name => t"var(--pyro-$name, #$hex)${after.skip(6)}"

    def recur(parts: List[Text], before: Text, done: List[Text]): List[Text] = parts match
      case part :: rest => recur(rest, part, substituted(before, part) :: done)
      case _            => done.reverse

    val coloured: Text = markup.cut(t"#") match
      case first :: rest => (first :: recur(rest, first, Nil)).join
      case _             => markup

    if coloured.starts(t"<svg ") then t"""<svg class="pyro-plot" ${coloured.skip(5)}"""
    else coloured

  object Plot:
    def apply(alt: List[Inline], drawing: Chart.Drawing, theme: WebTheme = WebTheme.default)
    :   Plot =

      new Plot(alt, drawing, theme)

  // A chart on the page. `figure` is the block's (`Block.Figure(plot.figure)`), the same for
  // as long as the chart is shown, so that the panel it is in is drawn once; `show` gives it
  // another drawing of the chart — of new data, or of the same data as it now stands — and
  // sends each part whose markup is not what was last sent, or the whole drawing when its
  // size or its parts are not the ones the page has, since a page can only replace what it
  // has. A drawing which is the one shown sends nothing.
  final class Plot private (alt: List[Inline], initial: Chart.Drawing, theme: WebTheme):
    private def whole(drawing: Chart.Drawing): Text = themed(drawing.in[Svg].in[Xml].show, theme)

    private def parts(drawing: Chart.Drawing): List[(Text, Text)] =
      drawing.parts.to[List].map: (pair: (Svg.Id, Svg.Figure)) =>
        (pair(0).text, themed(pair(1).in[Xml].show, theme))

    @caps.unsafe.untrackedCaptures
    private var sent: List[(Text, Text)] = parts(initial)

    @caps.unsafe.untrackedCaptures
    private var size: (Double, Double) = (initial.width, initial.height)

    val figure: Figure = Figure(alt, whole(initial))

    def show(drawing: Chart.Drawing): Unit = synchronized:
      val next: List[(Text, Text)] = parts(drawing)
      val size0: (Double, Double) = (drawing.width, drawing.height)

      if next != sent || size0 != size then
        lazy val markup: Text = whole(drawing)

        if size0 != size || next.map(_(0)) != sent.map(_(0)) then figure.redraw(markup)
        else next.zip(sent).each: (now: (Text, Text), before: (Text, Text)) =>
          if now(1) != before(1) then figure.replace(now(0), now(1), markup)

        sent = next
        size = size0
