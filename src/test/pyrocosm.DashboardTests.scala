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

import java.util.concurrent.atomic as juca

import soundness.*

import codepages.utf8Codepage
import dysasymptotics.{linearAccess, linearSize}
import fontMetrics.averageFontMetric
import formatting.indentedCssFormatting
import palettes.solarizedDarkGaugePalette
import strategies.throwUnsafely
import tableStyles.thickTableStyle
import termcapDefinitions.xtermTrueColorTermcap
import textMetrics.uniformMetric

// What every dashboard is made with: a cell assigned only when its content has changed, an
// action for each thing listed, the selected one marked by the renderer, a tool's phrases in
// the languages Pyrocosm's own are in, a time said in the reader's language, and a chart as a
// figure in the theme's colours.
object DashboardTests extends Suite(m"Pyrocosm dashboard tests"):
  def run(): Unit =
    suite(m"A cell settled"):
      test(m"a cell given the value it has wakes nobody, and one given another wakes once"):
        val cell: Live[Sequence[Block]] = Live(Sequence(Block.paragraph(t"one")))
        val wakes: juca.AtomicInteger = juca.AtomicInteger(0)
        cell.bindWake { () => wakes.incrementAndGet() }
        val same: Boolean = cell.settle(Sequence(Block.paragraph(t"one")))
        val quiet: Int = wakes.get
        val other: Boolean = cell.settle(Sequence(Block.paragraph(t"two")))

        val assigned: Boolean = cell() == Sequence(Block.paragraph(t"two"))

        (same, quiet, other, wakes.get, cell.versioned(1), assigned)

      . assert(_ == (false, 0, true, 1, 1, true))

    suite(m"Keyed actions"):
      test(m"a key has one action, however often it is asked for, which names the key again"):
        val runs: Actions.Keyed[Text] = Actions.Keyed { (run: Text) => t"run $run" }
        val first: Action = runs(t"a")
        val second: Action = runs(t"b")

        ( runs(t"a") == first, first == second, first.label, runs.key(first), runs.key(second),
          runs.key(Action(t"run a")) )

      . assert(_ == (true, false, t"run a", t"a", t"b", Unset))

      test(m"a key which is forgotten is no longer found, and the kept ones are as they were"):
        val runs: Actions.Keyed[Text] = Actions.Keyed()
        val kept: Action = runs(t"kept")
        val gone: Action = runs(t"gone")
        runs.retain(_ == t"kept")

        (runs.key(kept), runs.key(gone), runs(t"kept") == kept, runs(t"gone") == gone)

      . assert(_ == (t"kept", Unset, true, false))

    suite(m"The selected item"):
      val open: Action = Action(t"open")

      def listing(selected: Boolean): Block =
        Block.Listing
          ( false,
            List
              ( Block.Item
                  ( List(Block.paragraph(t"fume")), open, note = Inline.text(t"now"),
                    selected = selected ),
                Block.Item(List(Block.paragraph(t"flare"))) ) )

      def tree(selected: Boolean): Block =
        Block.Tree
          ( List
              ( Block.TreeNode
                  ( Inline.text(t"root"),
                    List(Block.TreeNode(Inline.text(t"leaf"), selected = selected)) ) ) )

      test(m"a selected item is marked as the current one on the web, and no other is"):
        val html: Text = HtmlRenderer().blocks(List(listing(true))).show
        val plain: Text = HtmlRenderer().blocks(List(listing(false))).show

        ( html.contains(t"""class="pyro-action pyro-chosen""""),
          html.contains(t"""aria-current="true""""), html.contains(t"<li><p>flare</p></li>"),
          plain.contains(t"pyro-chosen"), plain.contains(t"aria-current") )

      . assert(_ == (true, true, true, false, false))

      test(m"a selected node's label is marked on the web, and not its children's"):
        val html: Text = HtmlRenderer().blocks(List(tree(true))).show
        val plain: Text = HtmlRenderer().blocks(List(tree(false))).show

        ( html.contains(t"""<span class="pyro-chosen" aria-current="true">leaf</span>"""),
          html.contains(t""">root</span>"""), plain.contains(t"pyro-chosen") )

      . assert(_ == (true, false, false))

      test(m"the stylesheet sets what is selected in the accent, and strong"):
        WebStyles.rules(WebTheme.default).show.contains(t".pyro-chosen")

      . assert(_ == true)

      // Teletypes compare by identity; their renderings compare by content.
      def shown(lines: List[Teletype]): List[Text] = lines.map(_.render(xtermTrueColorTermcap))

      test(m"a selected item is set in the accent, and strong, in the terminal; its note is not"):
        val renderer: TerminalRenderer = TerminalRenderer()
        val chosen: List[Teletype] = renderer.blocks(List(listing(true)), 40)
        val plain: List[Teletype] = renderer.blocks(List(listing(false)), 40)

        // The same listing, its first item set in the accent and strong by the application.
        val styled: List[Teletype] =
          renderer.blocks
            ( List
                ( Block.Listing
                    ( false,
                      List
                        ( Block.Item
                            ( List
                                ( Block.Paragraph
                                    ( List
                                        ( Inline.Strong
                                            ( List
                                                ( Inline.Toned
                                                    ( Tone.Accent, Inline.text(t"fume") ) ) ) ) ) ),
                              open ) ) ) ),
              40 )

        ( chosen.map(_.plain), shown(chosen).zip(shown(plain)).map(_ == _),
          shown(chosen).at(Prim) == shown(styled).at(Prim) )

      . assert(_ == (List(t"• fume", t"  now", t"• flare"), List(false, true, true), true))

      test(m"a selected node is set as a selected item is, in the terminal"):
        val renderer: TerminalRenderer = TerminalRenderer()
        val chosen: List[Teletype] = renderer.blocks(List(tree(true)), 40)
        val plain: List[Teletype] = renderer.blocks(List(tree(false)), 40)
        (chosen.map(_.plain), shown(chosen).zip(shown(plain)).map(_ == _))

      . assert(_ == (List(t"╰─root", t"  ╰─leaf"), List(true, false)))

      test(m"what is selected is so when read back from TEL"):
        val listed: Text = listing(true).in[Tel].show
        val grown: Text = tree(true).in[Tel].show

        ( listed.contains(t"selected"), listed.read[Tel].as[Block] == listing(true),
          grown.contains(t"selected"), grown.read[Tel].as[Block] == tree(true) )

      . assert(_ == (true, true, true, true))

      // A document written before there was the field has none to say; nothing is selected.
      test(m"an item with nothing said of whether it is selected is read as one which is not"):
        val written: Text = listing(false).in[Tel].show
        val before: Text = written.cut(t"\n").filter(!_.contains(t"selected")).join(t"\n")
        (before == written, before.read[Tel].as[Block] == listing(false))

      . assert(_ == (false, true))

      test(m"what is selected is so when read back from BinTEL"):
        Pages.roundTrip(Page(List(listing(true), tree(true), listing(false))))

      . assert(_ == Page(List(listing(true), tree(true), listing(false))))

    suite(m"A tool's phrases"):
      import Tongue.{en, fr, de, es, it, pt, pl, ru, zh, ja, tr, ko}

      val runs: Tongue.Phrase =
        en(t"Runs") | fr(t"Exécutions") | de(t"Läufe") | es(t"Ejecuciones") | it(t"Esecuzioni") |
          pt(t"Execuções") | pl(t"Uruchomienia") | ru(t"Запуски") | zh(t"运行") | ja(t"実行") |
          tr(t"Çalıştırmalar") | Tongue.id(t"Eksekusi") | ko(t"실행")

      def said(locale: Locale[Tongue.Chrome]): Text =
        given Locale[Tongue.Chrome] = locale
        runs()

      test(m"a phrase is read in the reader's language, a region's as its language's"):
        def reader(languages: Text*): Locale[Tongue.Chrome] = Audience(List(languages*)).locale()

        ( said(reader(t"fr-CA", t"de")), said(reader(t"cy", t"de")), said(reader(t"cy")),
          said(Tongue.english) )

      . assert(_ == (t"Exécutions", t"Läufe", t"Runs", t"Runs"))

      test(m"how long ago is said in the language of a reader's locale"):
        val now = aviation.now()
        val then0 = Instant.of[Unix](now.long - 8*60*1000L)
        val french: Locale[Tongue.Chrome] = Audience(List(t"fr-CA")).locale()

        ( Timing.ago(then0, now, french) == Timing.ago(then0, now, t"fr"),
          Timing.ago(then0, now, french) == Timing.ago(then0, now, t"en"),
          Timing.ago(then0, now, Tongue.english), Timing.ago(now, Tongue.english) )

      . assert(_ == (true, false, t"8 minutes ago", t"just now"))

    suite(m"Charts"):
      val theme: WebTheme = WebTheme.default
      val colours: WebTheme.ChartColours = theme.chartColours
      given ChartPalette = Charting.palette(theme)

      given style: Chart.Standard =
        Chart.Standard
          ( width = 320.0, height = 200.0, font = Charting.font, fontSize = Charting.fontSize )

      def sales(march: Double): List[Dataset[Text, Double]] =
        List(Dataset(t"north")((t"jan", 3.0), (t"feb", 5.0), (t"mar", march)))

      test(m"the theme's chart colours are custom properties, in the dark mode as in the others"):
        val variables: Text = theme.variables.show
        val dark: List[(Text, Chroma)] = theme.dark.chartVariables

        ( variables.cut(t"--pyro-chart-bg").size - 1,
          variables.cut(t"--pyro-chart-series-5").size - 1,
          theme.chartVariables.map(_(0)),
          dark.map(_(1)) == theme.chartVariables.map(_(1)) )

      . assert: result =>
          result ==
            ( 2, 2,
              List
                ( t"chart-bg", t"chart-fg", t"chart-grid", t"chart-series-1", t"chart-series-2",
                  t"chart-series-3", t"chart-series-4", t"chart-series-5" ),
              false )

      test(m"a declared colour of the theme's is given as its property, and no other is"):
        val fg: Text = WebTheme.hex(colours.foreground)

        val markup: Text =
          t"""<svg width="1"><rect style="fill:$fg;stroke: $fg" fill="$fg"/>""" +
            t"""<rect style="fill:#010203"/><rect style="fill:${fg}80"/></svg>"""

        Charting.themed(markup, theme)

      . assert: themed =>
          val fg: Text = WebTheme.hex(WebTheme.default.chartColours.foreground)
          val named: Text = t"var(--pyro-chart-fg, $fg)"

          val first: Text = t"""<rect style="fill:$named;stroke: $named" fill="$fg"/>"""
          val rest: Text = t"""<rect style="fill:#010203"/><rect style="fill:${fg}80"/></svg>"""
          themed == t"""<svg class="pyro-plot" width="1">$first$rest"""

      test(m"a chart is a figure in the theme's colours, which the page shows as it is"):
        val drawing: Chart.Drawing = sales(4.0).chart(Bars()).drawing
        val plot: Charting.Plot = Charting.Plot(Inline.text(t"Sales"), drawing)
        val svg: Text = plot.figure.svg
        val html: Text = HtmlRenderer().blocks(List(Block.Figure(plot.figure))).show

        ( svg.starts(t"""<svg class="pyro-plot" """), svg.contains(t"var(--pyro-chart-fg, "),
          svg.contains(t"var(--pyro-chart-series-1, "), svg.contains(t"monospace"),
          html.contains(t"var(--pyro-chart-series-1, "), html.contains(t"pyro-plot") )

      . assert(_ == (true, true, true, true, true, true))

      test(m"the stylesheet letters a chart in the page's label face"):
        WebStyles.rules(theme).show.contains(t".pyro-plot text")

      . assert(_ == true)

      test(m"a drawing which is the one shown sends nothing; another sends what changed of it"):
        val chart = sales(4.0).chart(Bars())
        val plot: Charting.Plot = Charting.Plot(Inline.text(t"Sales"), chart.drawing)
        val sent: Atomic.Ref[List[Text]] = Atomic(List[Text]())

        plot.figure.revision.bindWake: () =>
          val said: Text = plot.figure.revision() match
            case Figure.Revision.Redraw(_)        => t"redraw"
            case Figure.Revision.Replace(part, _) => part
            case _                                => t"nothing"

          sent.ere(said :: _)
          ()

        plot.show(chart.drawing)
        val same: List[Text] = sent()
        val (revised, _) = chart.revise(sales(2.0))
        plot.show(revised.drawing)
        val changed: List[Text] = sent()
        val before: Text = plot.figure.svg

        val wider: Chart.Standard =
          Chart.Standard
            ( width = 480.0, height = 200.0, font = Charting.font, fontSize = Charting.fontSize )

        plot.show(sales(2.0).chart(Bars()).drawing(using wider))

        ( same, changed, sent().at(Prim), before.contains(t"var(--pyro-chart-series-1, "),
          plot.figure.svg == before )

      . assert(_ == (Nil, List(t"series-0"), t"redraw", true, false))
