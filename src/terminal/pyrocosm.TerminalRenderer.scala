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

import soundness.{Control as _, Status as _, *}

import columnAttenuation.ignoreAttenuation
import dysasymptotics.{linearAccess, linearSize}
import hallucination.allRasterFormats
import laneDagStyles.boxDrawingLaneDagStyle
import monotonous.alphabets.base64Standard
import processions.checklistProcession
import sortingAlgorithms.timsort
import sparklines.blockSparkline
import teletypeables.graphicalTeletype
import timers.compactElapsed
import treeStyles.roundedTreeStyle

// The static half of the terminal frontend: phrasing to a styled line, and a block to styled
// lines at a width. Everything effectful (repainting, focus, scrolling) is in the fixtures; this
// is a pure function of the model, the width, the animation tick and the current selection, so
// it is testable by calling it and reusable by anything that prints.
object TerminalRenderer:
  // The braille ring: six dots with a two-dot gap chasing round the cell, eight frames. The
  // same design as Ultimatum's `brailleRingSpinner`, added there alongside this and defined
  // here until the release carrying it; the ASCII line is its fallback.
  private[pyrocosm] def ring(using Gauging): Tui.Fraction is Gaugeable =
    val ascii = ultimatum.Tui.Spinner.each(t"-\\|/", 130, Gaugeable.Glyphs.Ascii)
    ultimatum.Tui.Spinner.each(t"⣸⢹⠻⠟⡏⣇⣦⣴", 80, Gaugeable.Glyphs.Unicode, ascii).gaugeable

  // The columnars fume's tables use: `Stretch` absorbs the spare width so a table spans the
  // line; `Rigid` never shrinks, so figures never wrap.
  object Stretch extends Columnar:
    def flex(metrics: Metrics, maxWidth: Int): Flex = Flex(metrics, 1.0, Unset)

    def fit[text: Textual { type Result = Char }]
      ( lines: Array[text]^{}, width: Int, textAlign: TextAlignment )
      ( using Text is Measurable, Hyphenation )
    :   Sequence[text] =

      val all: List[text] = lines.to[List]
      all.bind { (line: text) => Flow.wrap(line, width) }.to[Sequence]

  object Rigid extends Columnar:
    def flex(metrics: Metrics, maxWidth: Int): Flex =
      Flex(Metrics(metrics.natural, metrics.natural), 0.0, metrics.natural)

    def fit[text: Textual { type Result = Char }]
      ( lines: Array[text]^{}, width: Int, textAlign: TextAlignment )
      ( using Text is Measurable, Hyphenation )
    :   Sequence[text] =

      val all: List[text] = lines.to[List]
      all.bind { (line: text) => Flow.wrap(line, width) }.to[Sequence]

  def glyph(glyph: Glyph)(using glyphs: Gaugeable.Glyphs): Text =
    val unicode = glyphs != Gaugeable.Glyphs.Ascii

    glyph match
      case Glyph.Check      => if unicode then t"✓" else t"+"
      case Glyph.Cross      => if unicode then t"✗" else t"x"
      case Glyph.Warning    => if unicode then t"△" else t"!"
      case Glyph.Running    => if unicode then t"▶" else t">"
      case Glyph.Pending    => if unicode then t"·" else t"."
      case Glyph.Skipped    => if unicode then t"‑" else t"-"
      case Glyph.Bullet     => if unicode then t"•" else t"*"
      case Glyph.ArrowRight => if unicode then t"→" else t"->"
      case Glyph.ArrowUp    => if unicode then t"↑" else t"^"
      case Glyph.ArrowDown  => if unicode then t"↓" else t"v"
      case Glyph.Star       => if unicode then t"★" else t"*"
      case Glyph.Ellipsis   => if unicode then t"…" else t"..."
      case Glyph.Winner     => if unicode then t"★" else t"*"

  private def glyphTone(glyph: Glyph): Optional[Tone] = glyph match
    case Glyph.Check   => Tone.Success
    case Glyph.Cross   => Tone.Failure
    case Glyph.Warning => Tone.Warning
    case Glyph.Running => Tone.Accent
    case Glyph.Pending => Tone.Muted
    case Glyph.Skipped => Tone.Muted
    case Glyph.Winner  => Tone.Warning
    case _             => Unset

// `justify` spreads each wrapped line of a paragraph to the width, as a typeset page does,
// but for a paragraph's last line and any line whose slack would open rivers; off by default,
// since a log or a board reads better ragged.
// The `purview` is the reader's: a qualified name's imported prefix is elided, as the web does.
class TerminalRenderer
  ( val theme:   TerminalTheme = TerminalTheme.default,
    val justify: Boolean       = false,
    val purview: Purview       = Purview(),
    val editor:  Editor        = Editor.preferred,
    val ribbons: Boolean       = true )
  ( using metric:      Text is Measurable,
          hyphenation: Hyphenation,
          tableStyle:  Table.Style,
          gauging:     Gauging,
          glyphs:      Gaugeable.Glyphs ):

  import TerminalRenderer.{glyph, glyphTone, Stretch, Rigid}
  import Amounts.{figure, scaled}

  // The table machinery's evidence, for a `TableCache` rendering through this renderer.
  val measurable: Text is Measurable = metric
  val hyphenating: Hyphenation = hyphenation
  val tabling: Table.Style = tableStyle

  private def tint(chroma: Chroma)(text: Teletype): Teletype = e"${Fg(chroma)}($text)"
  private def toned(tone: Tone)(text: Teletype): Teletype = tint(theme.tone(tone))(text)
  private def bold(text: Teletype): Teletype = e"$Bold($text)"
  private def faint(text: Teletype): Teletype = tint(theme.muted)(text)

  // How the selected item of a listing, or node of a tree, is set: in the accent, and strong.
  private def marked(text: Teletype): Teletype = bold(toned(Tone.Accent)(text))

  private def joined(parts: List[Teletype]): Teletype =
    parts.fold(e""): (joined: Teletype, part: Teletype) => joined.append(part)

  def blank: Teletype = e""

  // ── Phrasing ──────────────────────────────────────────────────────────────────────────────

  def phrase(content: List[Inline]): Teletype = joined(content.map(inline1))

  // A token in its accent's colour; a binding, a comment and what stands in for code are set in
  // italics, as they are on the web.
  def token(token: Token): Teletype =
    val coloured = tint(theme.codeAccent(token.accent))(Teletype(token.text))

    val slanted: Boolean =
      token.role == Token.Role.Binding || token.accent == Token.Accent.Comment
      || token.accent == Token.Accent.Substitute

    if slanted then e"$Italic($coloured)" else coloured

  def tokens(tokens: List[Token]): Teletype = joined(purview.elide(tokens).map(token))

  private def inline1(node: Inline): Teletype = node match
    case Inline.Textual(text)         => Teletype(text)
    case Inline.Phrase(content)       => phrase(content)
    case Inline.Emphasis(content)     => e"$Italic(${phrase(content)})"
    case Inline.Strong(content)       => bold(phrase(content))
    case Inline.Toned(tone, content)  => toned(tone)(phrase(content))
    case Inline.Snippet(_, tokens0)   => tokens(tokens0)
    case Inline.Keystroke(keypress)   => bold(tint(theme.key)(Teletype(keypress.show)))
    case Inline.Reference(id)         => tint(theme.reference)(Teletype(id))
    case Inline.Break()               => Teletype(t"\n")
    case Inline.Math(math)            => Teletype(safely(Ergo.serialize(math)).or(t"…"))
    case Inline.Icon(_, alt)          => faint(Teletype(alt)) // a terminal has no images
    case Inline.Import(_, _)          => blank   // nothing to click, and no purview to keep
    case Inline.Bookmark(_, _)        => blank
    // A terminal has no hover; the note is for the page.
    case Inline.Annotated(content, _) => phrase(content)

    // A square of the colour itself, whatever the theme.
    case Inline.Swatch(colour) =>
      tint(Chroma(colour.red, colour.green, colour.blue))(Teletype(t"■"))

    case Inline.Link(destination, content) =>
      val text = e"$Underline(${phrase(content)})"

      destination match
        case Inline.Destination.External(_)  => tint(theme.link)(text)
        case Inline.Destination.Internal(_)  => tint(theme.tone(Tone.Accent))(text)
        case Inline.Destination.Local(_, _)  => tint(theme.link)(text)

    case Inline.Symbol(symbol) =>
      val text = Teletype(glyph(symbol))
      glyphTone(symbol).lay(text)(toned(_)(text))

    case Inline.Amount(value, units) =>
      val (number, unit) = scaled(value, units)
      e"${tint(theme.figure)(Teletype(number))} ${tint(theme.units)(Teletype(unit))}"

    case Inline.Numeral(value, precision) =>
      tint(theme.figure)(Teletype(figure(value, precision)))

  // ── Blocks ────────────────────────────────────────────────────────────────────────────────

  // The lines of a run of blocks, one blank line between blocks: a cell's content, which is a
  // `Sequence`, or the content nested in a block, which is a `List`.
  def blocks[blocks: Traversable by Block]
    ( blocks:   blocks,
      width:    Int,
      tick:     Tui.Tick         = Tui.Tick.zero,
      selected: Optional[Action] = Unset )
  :   List[Teletype] =

    List.build[Teletype]: lines =>
      var previous: Optional[Block] = Unset

      blocks.each: (block0: Block) =>
        if previous.present && !adjoins(previous, block0) then lines.add(blank)
        heading(previous, block0).let(lines.add(_))
        block(block0, width, tick, selected).each(lines.add(_))
        previous = block0

  // The file a diagnostic is about, and whether a diagnostic says no more than its one
  // paragraph.
  private def subject(block: Block): Optional[Text] = block match
    case Block.Diagnostic(_, location, _, _, _, _) => location.let(_.path)
    case _                                         => Unset

  private def terse(block: Block): Boolean = block match
    case Block.Diagnostic(_, _, List(Block.Paragraph(_)), Nil, Nil, _) => true
    case _                                                             => false

  // Whether `block` is a diagnostic about the file the block before it was about.
  private def continues(previous: Optional[Block], block: Block): Boolean =
    subject(block).lay(false): (path: Text) =>
      previous.let(subject(_)).lay(false)(_ == path)

  // Whether `block` follows the block before it with no blank line between them: as one
  // diagnostic follows another about the same file which said no more than its headline.
  def adjoins(previous: Optional[Block], block: Block): Boolean =
    continues(previous, block) && previous.lay(false)(terse(_))

  // The line naming a diagnostic's file, which stands once above every diagnostic in a row
  // about that file: so none for a diagnostic which continues such a row, nor for one about
  // no file, nor for any other block.
  def heading(previous: Optional[Block], block: Block): Optional[Teletype] =
    if continues(previous, block) then Unset else block match
      case Block.Diagnostic(_, location, _, _, _, _) =>
        location.let: (location: Block.Location) =>
          val name = bold(tint(theme.reference)(Teletype(location.path)))

          editor.link(Block.Location(location.path, base = location.base)).lay(name): url =>
            e"${Hyperlink(url)}[$name]"

      case _ =>
        Unset

  // A paragraph's phrasing, split at hard breaks and wrapped to the width.
  private def wrapped(content: List[Inline], width: Int): List[Teletype] =
    var done: List[List[Inline]] = Nil      // the lines already broken off, most recent first
    var current: List[Inline] = Nil         // the line being gathered, in reverse

    content.each: (node: Inline) =>
      node match
        case Inline.Break() =>
          done = current.reverse :: done
          current = Nil

        case other =>
          current = other :: current

    (current.reverse :: done).reverse.bind: (line: List[Inline]) =>
      val rows: List[Teletype] = Flow.wrap(phrase(line), width.max(1)).to[List]

      if !justify then rows else
        val last: Int = rows.size - 1

        rows.indexed.map: (row: Teletype, index: Ordinal) =>
          if index.n0 == last then row else justified(row, width)

  // A row spread to `width` by widening its gaps evenly, the extra columns going to the
  // leftmost gaps; a row with no gap, or short by more than a third of the width, is left as
  // it is.
  private def justified(row: Teletype, width: Int): Teletype =
    val words: List[Teletype] = row.cut(t" ").filter(_.length > 0)
    val gaps: Int = words.size - 1
    val slack: Int = width - row.length

    if gaps <= 0 || slack <= 0 || slack > width/3 then row else
      val base: Int = slack/gaps
      val extra: Int = slack%gaps

      words.indexed.bind: (word: Teletype, index: Ordinal) =>
        if index.n0 == gaps then List(word)
        else List(word, Teletype(t" "*(1 + base + (if index.n0 < extra then 1 else 0))))

      . fold(blank)(_ + _)

  private def indented(lines: List[Teletype], prefix: Teletype, continuation: Teletype)
  :   List[Teletype] =

    lines.indexed.map: (line: Teletype, index: Ordinal) =>
      (if index.n0 == 0 then prefix else continuation).append(line)

  // A data: URI's image as lines of half-block glyphs, one column per pixel, cropped to the
  // width (a terminal cannot shrink an image; the rows are not cropped, the terminal scrolls).
  // A data: URI that is not Base64 of a format hallucination knows is `Unset`.
  private def picture(source: Text, columns: Int): Optional[List[Teletype]] =
    val payload: Text = source.cut(t",", 2).at(Sec).or(t"")

    safely(Raster(payload.deserialize[Base64])).let: raster =>
      val cropped: Raster is Graphical = new Graphical:
        type Self = Raster
        def width(self: Raster): Int = raster.width.min(columns)
        def height(self: Raster): Int = raster.height
        def pixel(self: Raster, x: Int, y: Int): Chroma = raster(x, y)

      graphicalTeletype[Raster](using cropped).teletype(raster).cut(t"\n").filter(_.length > 0)

  def block
    ( block:    Block,
      width:    Int,
      tick:     Tui.Tick         = Tui.Tick.zero,
      selected: Optional[Action] = Unset )
  :   List[Teletype] =

    block match
      case Block.Paragraph(content) =>
        wrapped(content, width)

      case Block.Heading(level, content, _) =>
        val text = phrase(content)

        if level <= 1 then List(bold(e"$Underline($text)"))
        else if level == 2 then List(bold(text))
        else List(bold(faint(text)))

      case Block.Listing(ordered, items) =>
        val marks: List[Text] =
          if ordered then items.indexed.map: (_, index) => t"${index.n1}. "
          else items.map { (_: Block.Item) => t"${glyph(Glyph.Bullet)} " }

        val indent = marks.map(_.length).maximum.or(2)

        items.zip(marks).bind: (item: Block.Item, mark: Text) =>
          val chosen = item.action.present && item.action == selected

          val note: List[Teletype] =
            if item.note.nil then Nil
            else Flow.wrap(phrase(item.note), (width - indent).max(10)).to[List].map(faint(_))

          // The selected item is in the accent, and strong, as the web sets it; its note
          // is not.
          val content: List[Teletype] = blocks(item.content, width - indent, tick, selected)

          val body: List[Teletype] =
            (if item.selected then content.map(marked(_)) else content) + note

          val prefix0 = Teletype(mark.pad(indent))
          val prefix = if chosen then e"$Reverse($prefix0)" else prefix0
          indented(body, prefix, Teletype(t" "*indent))

      case Block.Quotation(content) =>
        val bar = faint(Teletype(if glyphs == Gaugeable.Glyphs.Ascii then t"| " else t"▎ "))
        blocks(content, width - 2, tick, selected).map: (line: Teletype) => bar.append(line)

      case Block.Rule(side) =>
        val ascii = glyphs == Gaugeable.Glyphs.Ascii

        val rule = side match
          case Block.Side.Above   => if ascii then t"_" else t"⎽"
          case Block.Side.Below   => if ascii then t"-" else t"⎺"
          case Block.Side.Between => if ascii then t"-" else t"─"

        List(faint(Teletype(rule*width)))

      // An animated block is its slides in sequence, since a terminal cannot step them: each
      // under a marker of its place and its label, with its own notes.
      // A block's path is a line above it; its alternatives are not shown, since its lines are
      // the first's, beyond a note of the others' labels.
      case Block.Code(_, lines, notes, start, animation, _, path, alternatives) =>
        val heading: List[Teletype] = path.lay(Nil: List[Teletype]): (path: Text) =>
          val others: List[Teletype] = alternatives.skip(1).map { (a: Block.Alternative) => phrase(a.label) }
          val note: Teletype = if others.nil then Teletype(t"") else e"  (also: ${others.join(e", ")})"
          List(e"${bold(Teletype(path))}$note")

        heading + animation.lay(code(lines, notes, start, width)): (animation: Block.Animation) =>
          val count: Int = animation.slides.size

          animation.slides.indexed.bind: (slide: Block.Slide, index: Ordinal) =>
            val rows: List[Block.Line] =
              animation.lines(index.n0).map: (atoms: List[Block.Atom]) =>
                Block.Line:
                  atoms.map: (atom: Block.Atom) => Token(atom.text, atom.accent, atom.role)

            val place: Teletype = faint(Teletype(t"step ${(index.n0 + 1).show} of ${count.show}"))

            val heading: Teletype =
              if slide.label.nil then place else e"$place  ${bold(phrase(slide.label))}"

            val separator: List[Teletype] = if index.n0 == 0 then Nil else List(blank)
            separator + (heading :: code(rows, slide.notes, Unset, width))

      case Block.Table(columns, rows, caption) =>
        table(columns, rows, caption, width, selected)

      case Block.Record(entries, title) =>
        val keyWidth = entries.map(_.key).map(phrase).map(_.length).maximum.or(0)
        val heading = title.lay(Nil: List[Teletype]): title => List(bold(phrase(title)))

        val body = entries.bind: (entry: Block.Entry) =>
          val key = bold(phrase(entry.key).pad(keyWidth))
          val value = blocks(entry.value, (width - keyWidth - 2).max(10), tick, selected)
          indented(value, e"$key  ", Teletype(t" "*(keyWidth + 2)))

        heading + body

      case Block.Notice(tone, title, content) =>
        val bar = toned(tone)(Teletype(if glyphs == Gaugeable.Glyphs.Ascii then t"| " else t"▌ "))

        val heading = title.lay(Nil: List[Teletype]): title =>
          List(bar.append(bold(toned(tone)(phrase(title)))))

        heading +
          blocks(content, width - 2, tick, selected).map: (line: Teletype) => bar.append(line)

      // A diagnostic is headed by a ribbon in three shades of its tone — its severity as a
      // glyph, its line, which is a link to the very place, and its code — with the first line
      // of its message beside it. Its file is not named here but once above every diagnostic
      // about it (`heading`). The rest of the message, the excerpt and whatever follows stand
      // beneath, behind a bar in the tone, each at the width that remains.
      case Block.Diagnostic(tone, location, message, excerpt, detail, code) =>
        val ascii: Boolean = glyphs == Gaugeable.Glyphs.Ascii
        val bar = toned(tone)(Teletype(if ascii then t"| " else t"▌ "))
        val mark: Teletype = Teletype(glyph(severityGlyph(tone)))

        val line: Optional[Text] = location.let(_.line).let(_.show)
        val link: Optional[Text] = location.let(editor.link(_))
        val label: Optional[Text] = code.let(_.label)

        // Where there is no colour to draw a ribbon in, its parts stand apart in the tone.
        val ribbon: Teletype =
          if ribbons && !ascii then
            val (first, second, third) = theme.ribbon(tone)

            // Each part there is, with the ground of the part after it, where there is one.
            val second0: Optional[Chroma] = line.let { _ => second }
            val third0: Optional[Chroma] = label.let { _ => third }
            val marked: Teletype = band(first, mark, second0.or(third0))

            val numbered: Teletype = line.lay(e""): (line: Text) =>
              band(second, Teletype(line), third0, link)

            marked.append(numbered).append(label.lay(e"") { label => band(third, Teletype(label)) })
          else
            val number: Teletype = line.lay(e""): (line: Text) =>
              link.lay(e" $line ") { url => e" ${Hyperlink(url)}[$line] " }

            val coded: Teletype = label.lay(e"") { label => e" $label " }
            toned(tone)(e" $mark ".append(number).append(coded))

        // The first line of the message's first paragraph is the headline's; a paragraph with
        // more lines keeps them as a paragraph of what stands beneath.
        val opening: List[Inline] = message match
          case Block.Paragraph(content) :: _ => content
          case _                             => Nil

        val following: List[Block] = message match
          case Block.Paragraph(_) :: more => more
          case _                          => message

        var broken: Boolean = false
        var first: List[Inline] = Nil       // each gathered in reverse
        var others: List[Inline] = Nil

        opening.each: (node: Inline) =>
          node match
            case Inline.Break() if !broken => broken = true
            case other                     =>
              if broken then others = other :: others else first = other :: first

        val lead: List[Inline] = first.reverse

        val rest: List[Block] =
          if others.nil then following else Block.Paragraph(others.reverse) :: following

        // A headline too long for the line goes on beneath, under where it began.
        val room: Int = (width - ribbon.length - 1).max(20)
        val rows: List[Teletype] = if lead.nil then Nil else Flow.wrap(phrase(lead), room).to[List]
        val margin: Teletype = Teletype(t" "*(ribbon.length - 1))

        val headline: List[Teletype] =
          if rows.nil then List(ribbon) else
            rows.indexed.map: (row: Teletype, index: Ordinal) =>
              if index.n0 == 0 then e"$ribbon $row" else bar.append(margin).append(row)

        headline +
          blocks(rest + excerpt + detail, width - 2, tick, selected).map: (line: Teletype) =>
            bar.append(line)

      case Block.Disclosure(summary, content, open) =>
        val marker =
          if glyphs == Gaugeable.Glyphs.Ascii then (if open then t"v " else t"> ")
          else (if open then t"▾ " else t"▸ ")

        val head = faint(Teletype(marker)).append(phrase(summary))

        if open then
          head :: blocks(content, width - 2, tick, selected).map: (line: Teletype) =>
            Teletype(t"  ").append(line)
        else
          List(head)

      // An image carried inline (a data: URI) is drawn in colour, two pixel rows per line, or
      // described if it cannot be decoded; one elsewhere is described, with where it is.
      case Block.Image(source, alt) =>
        val described: Teletype = faint(e"$Italic([$alt])")

        if source.starts(t"data:") then picture(source, width).or(List(described))
        else List(described.append(faint(Teletype(t" $source"))))

      // A video has no terminal form either: it is described, with where it is.
      case Block.Video(source, alt) =>
        List(faint(e"$Italic([$alt])").append(faint(Teletype(t" $source"))))

      // A drawing has no terminal form; its description stands in for it.
      case Block.Figure(figure) =>
        List(faint(e"$Italic([${Inline.plain(figure.alt)}])"))

      // A terminal cannot step, so a deck is its slides in sequence, each under a marker.
      case Block.Deck(leaves, _, _, _) =>
        val count: Int = leaves.size

        leaves.indexed.bind: (leaf: Block.Leaf, index: Ordinal) =>
          val place: Teletype = faint(Teletype(t"slide ${(index.n0 + 1).show} of ${count.show}"))
          val separator: List[Teletype] = if index.n0 == 0 then Nil else List(blank)
          separator + (place :: blank :: blocks(leaf.content, width, tick, selected))

      case Block.Tree(roots) =>
        val diagram = TreeDiagram.by[Block.TreeNode](_.children)(roots*)
        val style = roundedTreeStyle[Teletype]
        diagram.render(treeLabel(selected))(using style).to[List]

      case Block.Graph(vertices, edges) =>
        def fallback: List[Teletype] =
          vertices.map: (vertex: Block.Vertex) => vertexLabel(selected)(vertex)

        safely(LaneDagDiagram(Block.Graph(vertices, edges).dag)).lay(fallback): diagram =>
          val style = boxDrawingLaneDagStyle[Teletype]
          diagram.render(vertexLabel(selected))(using style)

      case Block.Chart(kind, series) =>
        chart(kind, series, width)

      case Block.Gauge(status, caption) =>
        gauge(status, caption, width, tick)

      case Block.Trace(stacks) =>
        trace(stacks, width)

      // A group's members belong together: no blank line between them. Gauges which are
      // grouped are a band: each bar has half of its row, and its caption the other half,
      // so the bars are one column, whose width no caption changes.
      case Block.Group(content) =>
        val band: Boolean =
          !content.nil && !content.exists { case Block.Gauge(_, _) => false; case _ => true }

        content.bind:
          case Block.Gauge(status, caption) if band => gauge(status, caption, width, tick, true)
          case member: Block                        => this.block(member, width, tick, selected)

      // Captured output, verbatim: every visual row of every line behind a gutter naming the
      // stream (blue for standard output, red for standard error), and wrapped hard at the
      // width less the gutter, spaces and all, since a program's output is not prose.
      // Each run of a line is styled as the output styled it, a colour it left to the terminal
      // staying the terminal's; the rows are measured by the text alone.
      case Block.Output(text, error, runs) =>
        val gutter: Teletype = e"${Fg(theme.tone(if error then Tone.Failure else Tone.Info))}(░) "
        val inner = (width - 2).max(1)

        def chroma(rgb: Block.Rgb): Chroma = Chroma(rgb.red, rgb.green, rgb.blue)

        def transform(run: Block.Run): Ansi.Transform = (style: TextStyle) =>
          style.copy
            ( fg        = run.foreground.let(chroma(_)),
              bg        = run.background.let(chroma(_)),
              bold      = run.bold,
              faint     = run.faint,
              italic    = run.italic,
              underline = run.underline,
              strike    = run.strike,
              reverse   = run.reverse )

        def styled(line: List[(Text, Block.Run)]): Teletype =
          line.fold(e""): (joined: Teletype, pair: (Text, Block.Run)) =>
            joined.append(Teletype.styled(pair(0))(transform(pair(1))))

        Block.Run.lines(text, runs).bind: (line: List[(Text, Block.Run)]) =>
          hardWrap(styled(line), inner).map: (row: Teletype) => gutter.append(row)

  private def treeLabel(selected: Optional[Action])(node: Block.TreeNode): Teletype =
    val toned0 = node.tone.lay(phrase(node.label))(toned(_)(phrase(node.label)))
    val label = if node.selected then marked(phrase(node.label)) else toned0
    if node.action.present && node.action == selected then e"$Reverse($label)" else label

  private def vertexLabel(selected: Optional[Action])(vertex: Block.Vertex): Teletype =
    val label = vertex.tone.lay(phrase(vertex.label))(toned(_)(phrase(vertex.label)))
    if vertex.action.present && vertex.action == selected then e"$Reverse($label)" else label

  // A styled line cut into rows of at most `width` columns, with an empty line kept as one row.
  def hardWrap(line: Teletype, width: Int): List[Teletype] =
    val columns = width.max(1)

    def recur(rest: Teletype, rows: List[Teletype]): List[Teletype] =
      if rest.length > columns then recur(rest.dropChars(columns), rest.takeChars(columns) :: rows)
      else (rest :: rows).reverse

    recur(line, Nil)

  // One band of a ribbon: its text on its ground, in whichever of black and white stands out
  // there, and the arrow which ends it, pointing into the ground of the band after it or, at
  // the ribbon's end, into the terminal's own. It is what escapade's `Ribbon` draws, drawn
  // here because a band's text may be a link, and a link which ends a `Teletype` is not
  // closed when that is set inside another (as of Soundness 0.84.0): so the link is made in
  // the literal which closes it.
  private def band
    ( ground: Chroma,
      text:   Teletype,
      next:   Optional[Chroma] = Unset,
      link:   Optional[Text]   = Unset )
  :   Teletype =

    val bg: Bg = Bg(ground)
    val arrow: Teletype = next.lay(e"${bg.fg}()") { next => e"${bg.fg}(${Bg(next)}())" }

    val body: Teletype = link.lay(e"$bg( ${bg.highContrast}($text) )"): url =>
      e"$bg( ${bg.highContrast}(${Hyperlink(url)}[$text]) )"

    body.append(arrow)

  // The glyph a diagnostic's tone reads as.
  private def severityGlyph(tone: Tone): Glyph = tone match
    case Tone.Failure => Glyph.Cross
    case Tone.Warning => Glyph.Warning
    case Tone.Success => Glyph.Check
    case _            => Glyph.Bullet

  // The tone a note's marks and caption take.
  private def noteTone(style: Block.Note.Style): Tone = style match
    case Block.Note.Style.Erroneous => Tone.Failure
    case Block.Note.Style.Caution   => Tone.Warning
    case Block.Note.Style.Highlight => Tone.Accent
    case Block.Note.Style.Param     => Tone.Info
    case Block.Note.Style.Focus     => Tone.Accent
    case Block.Note.Style.Sound     => Tone.Success

  // A code block's rows. Each line is wrapped hard to the width, as captured output is: code
  // is not prose, so a line is broken exactly at the width rather than clipped or reflowed.
  // When `start` says which line of its source the first is, every line is numbered in a
  // margin, and a wrapped line's later rows and the rows beneath it keep the margin blank.
  // Beneath a line, a row for each note which is a caret, has a caption or marks a fault on
  // that line alone: `╱╲` beneath a caret's position, or `‾` under each column a note of
  // width marks, with the caption after it, wrapped to the room that remains and continued
  // beneath its own first word.
  // A fault is not underlined where it is: a terminal draws an underline in the colour of the
  // text above it, and the mark should be the fault's colour while the code keeps its own. So
  // a fault on one line has its `‾` row whether or not it has a caption, and one which spans
  // lines has no marks beneath it at all: each line it touches, whole, has a stripe in the
  // fault's colour in the column before the code — the space after the margin's rule, or a
  // column of its own when the lines are not numbered — and its caption is beneath the last.
  // A theme with a ground for code has the block painted as a panel upon it: every row is
  // filled to the width, a column in from each edge.
  private def code
    ( lines: List[Block.Line], notes: List[Block.Note], start: Optional[Int], width: Int )
  :   List[Teletype] =

    val ascii: Boolean = glyphs == Gaugeable.Glyphs.Ascii
    val digits: Int = start.lay(0): (first: Int) => (first + lines.size - 1).show.length

    // The notes which stripe the lines they touch, and whether there is a column to stripe.
    val spanning: List[Block.Note] =
      notes.filter { (note: Block.Note) => note.last.present && fault(note) }

    val striped: Boolean = start.absent && !spanning.nil
    val margin: Int = if start.present then digits + 2 else if striped then 1 else 0
    val stripe: Text = if ascii then t"!" else t"▌"
    val ground: Optional[Chroma] = theme.codeBackground
    val padding: Int = if ground.present then 1 else 0
    val inner: Int = (width - margin - 2*padding).max(1)
    val divider: Text = if ascii then t"|" else t"│"

    def panel(row: Teletype): Teletype = ground.lay(row): (ground: Chroma) =>
      val slack: Int = (width - 2*padding - row.length).max(0)

      val filled: Teletype =
        Teletype(t" "*padding).append(row).append(Teletype(t" "*(slack + padding)))

      e"${Bg(ground)}(${tint(theme.codeForeground)(filled)})"

    // The tone of line `index`'s stripe: an error's, where an error and a warning both touch.
    def striping(index: Int): Optional[Tone] =
      val tones: List[Tone] = spanning.filter(_.covers(index)).map { note => noteTone(note.style) }
      if tones.nil then Unset
      else if tones.exists(_ == Tone.Failure) then Tone.Failure
      else Tone.Warning

    def gutter(number: Optional[Int], tone: Optional[Tone] = Unset): Teletype =
      val column: Teletype =
        tone.lay(Teletype(t" ")) { (tone: Tone) => toned(tone)(Teletype(stripe)) }

      if start.absent then (if striped then column else blank)
      else
        val label: Text = number.lay(t" "*digits): (number: Int) => number.show.pad(digits, Rtl)
        faint(Teletype(label+divider)).append(column)

    def marker(note: Block.Note, index: Int, length: Int): List[Teletype] =
      val range: (Int, Int) = note.range(index, length).or((0, 0))
      val tone: Tone = noteTone(note.style)

      // A caret's two strokes meet beneath the column it points at, so it starts one to the
      // left; the marks of a segment lie beneath the segment.
      val pad: Int =
        if spanning.exists(_ eq note) then 0
        else if note.caret then (range(0) - 1).max(0)
        else range(0)

      // What is sound has no place to point at: its caption stands alone. So does that of a
      // fault which spans lines, whose place the stripe beside them has shown.
      val marks: Text =
        if note.style == Block.Note.Style.Sound || spanning.exists(_ eq note) then t""
        else if note.caret then (if ascii then t"/\\" else t"╱╲")
        else (if ascii then t"^" else t"‾")*(range(1) - range(0)).max(1)

      val head: Teletype = Teletype(t" "*pad).append(toned(tone)(Teletype(marks)))

      if note.caption.nil then List(gutter(Unset).append(head)) else
        val lead: Int = if marks.length == 0 then pad else pad + marks.length + 1
        val room: Int = (inner - lead).max(8)

        val caption: List[Teletype] =
          Flow.wrap(phrase(note.caption), room).to[List].map(toned(tone))

        caption.indexed.map: (row: Teletype, index: Ordinal) =>
          val text: Teletype =
            if index.n0 > 0 || marks.length == 0 then Teletype(t" "*lead).append(row)
            else e"$head $row"

          gutter(Unset).append(text)

    lines.indexed.bind: (line: Block.Line, index: Ordinal) =>
      val length: Int = line.tokens.fold(0): (total: Int, token: Token) => total + token.text.length
      val rows: List[Teletype] = hardWrap(codeLine(line, notes, index.n0, false), inner)
      val tone: Optional[Tone] = striping(index.n0)

      val numbered: List[Teletype] =
        rows.indexed.map: (row: Teletype, position: Ordinal) =>
          gutter(if position.n0 == 0 then start.let(_ + index.n0) else Unset, tone).append(row)

      val markers: List[Teletype] =
        notes.filter: (note: Block.Note) =>
          note.lastLine == index.n0 &&
            (note.caret || !note.caption.nil || fault(note) && note.last.absent)

        . bind: (note: Block.Note) => marker(note, index.n0, length)

      (numbered + markers).map(panel)

  // A note which marks a fault, an error or a warning, and not a place of another kind.
  private def fault(note: Block.Note): Boolean =
    note.style == Block.Note.Style.Erroneous || note.style == Block.Note.Style.Caution

  // One line of code, the `index`th of its block: each token coloured by its accent, then the
  // segments of the notes which touch the line laid over it. A caret marks no segment; it is
  // drawn beneath the line, by `code`. A fault's segment is underlined in its tone when
  // `underlined`, as a line with no row beneath it to mark must be (a field being typed in);
  // `code` draws its own marks, and leaves a fault's text as it is.
  def codeLine
    ( line: Block.Line, notes: List[Block.Note], index: Int = 0, underlined: Boolean = true )
  :   Teletype =

    val length: Int = line.tokens.fold(0): (total: Int, token: Token) => total + token.text.length

    val ranges: List[(Int, Int, Block.Note.Style)] =
      notes.bind: (note: Block.Note) =>
        note.range(index, length).lay(Nil): (range: (Int, Int)) =>
          List((range(0), range(1), note.style))

    // Each token, cut at the boundaries where the styling may change within it (the ends of
    // the segments that fall inside it), with a running offset into the line.
    var offset: Int = 0
    var pieces: List[Teletype] = Nil

    line.tokens.each: (token: Token) =>
      val end = offset + token.text.length

      val ends: List[Int] =
        ranges.bind: (range: (Int, Int, Block.Note.Style)) => List(range(0), range(1))

      val cuts: List[Int] =
        (offset :: end :: ends).filter { (cut: Int) => cut >= offset && cut <= end }.distinct.sort

      cuts.zip(cuts.tail.or(Nil)).each: (from: Int, to: Int) =>
        val text = token.text.s.substring(from - offset, to - offset).nn.tt
        val base = this.token(token.copy(text = text))

        val style: Optional[Block.Note.Style] =
          ranges.seek: (range: (Int, Int, Block.Note.Style)) =>
            range(0) <= from && range(1) >= to && range(0) < range(1)

          . let(_(2))

        val styled = style match
          case Block.Note.Style.Erroneous =>
            if underlined then e"$Underline(${toned(Tone.Failure)(base)})" else base

          case Block.Note.Style.Caution =>
            if underlined then e"$Underline(${toned(Tone.Warning)(base)})" else base

          case Block.Note.Style.Highlight => e"${Bg(theme.selection)}($base)"
          case Block.Note.Style.Param     => e"$Italic($base)"
          // The terminal cannot fade the rest of the block, so what is focused is bold instead.
          case Block.Note.Style.Focus     => e"$Bold($base)"
          case _                          => base

        pieces = styled :: pieces

      offset = end

    joined(pieces.reverse)

  // The escritoire columns of a table's columns. A column's own decoration is the row's tone
  // alone: the selection highlight is a render-time decoration (`rowDecorations`), so that a
  // layout — and every row rendered against it — is independent of which row is selected.
  def scaffold(columns: List[Block.Column]): Scaffold[Block.Row, Teletype] =
    def sizing(column: Block.Column): Columnar = column.sizing match
      case Block.Sizing.Stretch               => Stretch
      case Block.Sizing.Rigid                 => Rigid
      case Block.Sizing.Paragraph             => columnar.Paragraph
      case Block.Sizing.Collapsible(priority) => columnar.Collapsible(priority)
      case Block.Sizing.Fixed(_)              => columnar.Paragraph

    def alignment(column: Block.Column): TextAlignment = column.alignment match
      case Block.Alignment.Start   => TextAlignment.Left
      case Block.Alignment.End     => TextAlignment.Right
      case Block.Alignment.Center  => TextAlignment.Center
      case Block.Alignment.Justify => TextAlignment.Justify

    val definitions: List[Column[Block.Row, Teletype]] =
      columns.indexed.map: (column, index) =>
        Column[Block.Row, Teletype, Teletype]
          ( bold(phrase(column.title)),
            alignment(column),
            sizing = sizing(column),
            decorate = (row: Block.Row) =>
              row.tone.let { tone => (line: Teletype) => toned(tone)(line) } ):
          row => row.cells.at(index).lay(blank): cell => phrase(cell.content)

    Scaffold[Block.Row](definitions*)

  // A row's cell decorations, one per column: the selection's background when the row is the
  // selected one, else its tone.
  def rowDecorations(row: Block.Row, columns: Int, selected: Boolean)
  :   List[Optional[Teletype -> Teletype]] =

    val decoration: Optional[Teletype -> Teletype] =
      if selected
      then ((line: Teletype) => e"${Bg(theme.selection)}($line)"): Optional[Teletype -> Teletype]
      else row.tone.let: tone => (line: Teletype) => toned(tone)(line)

    List.fill(columns)(decoration)

  // A row's note, beneath its cells: wrapped to the table's width, inset by two columns and
  // faint, as a line which belongs to the row above it.
  def noteLines(row: Block.Row, width: Int): List[Teletype] =
    if row.note.nil then Nil
    else
      Flow.wrap(phrase(row.note), (width - 2).max(10)).to[List].map: (line: Teletype) =>
        faint(e"  $line")

  def caption(caption: Optional[List[Inline]]): List[Teletype] =
    caption.lay(Nil: List[Teletype]): caption => List(faint(e"$Italic(${phrase(caption)})"))

  // The whole table: a layout admitting every row, then each row rendered against it — the
  // reference a `TableCache` window must match line for line.
  private def table
    ( columns: List[Block.Column], rows: List[Block.Row], caption: Optional[List[Inline]],
      width: Int, selected: Optional[Action] )
  :   List[Teletype] =

    val scaffold0 = scaffold(columns)

    val phrased: List[(Block.Row, escritoire.Cells[Teletype])] =
      rows.map: row => (row, scaffold0.cells(row))

    val layout =
      phrased.fold(scaffold0.layout(width.max(4))): (layout, pair) => layout.extend(pair(1))

    val count: Int = columns.size

    val body: List[Teletype] =
      phrased.bind: (row, cells) =>
        val chosen: Boolean = row.action.present && row.action == selected
        layout.lines(cells, rowDecorations(row, count, chosen)) + noteLines(row, width)

    layout.topRule.let(List(_)).or(Nil) + layout.titleLines + List(layout.titleRule) + body +
      layout.bottomRule.let(List(_)).or(Nil) + this.caption(caption)

  // A stack trace, laid out as digression's terminal rendering lays one out: a headline naming
  // the exception and its message, then a row per frame—`at`, the class with its last segment
  // in the package's accent, the method, the location and the quoted source—and a `↳` row for
  // each level of inlining beneath a frame; `caused by:` introduces each cause. The location is
  // one cell, `File.scala:42`, the file padded on the left to the widest in the stack so that
  // the colons align in a column. A repeated class or file name, and a compiler-synthesised
  // frame, recede toward the background; the source column is the first to go when the width
  // will not hold it.
  private def trace(stacks: List[Block.Trace.Stack], width: Int): List[Teletype] =
    val separator = theme.muted

    def accent(index: Int): Chroma =
      theme.traceAccents.at((index%theme.traceAccents.size.max(1)).z).or(theme.foreground)

    def stack(stack: Block.Trace.Stack): List[Teletype] =
      val accents: Map[Text, Int] = Block.Trace.accents(stack)

      val headline =
        tint(theme.foreground)(e"$Italic(${stack.component}.$Bold(${stack.className}))")

      val init = e"$headline: ${phrase(stack.message)}"

      // A row is a frame, or one level of inlining beneath it.
      case class Row
        ( frame:     Block.Trace.Frame,
          sameClass: Boolean,
          sameFile:  Boolean,
          origin:    Optional[Block.Trace.Origin] = Unset )

      val rows: List[Row] =
        stack.frames.fold((Nil: List[Row], t"", t"")):
          case ((acc, lastClass, lastFile), frame) =>
            val subRows = frame.inlined.map(Row(frame, true, false, _)).reverse
            val row = Row(frame, frame.owner == lastClass, frame.file == lastFile)
            (subRows + (row :: acc), frame.owner, frame.file)

        . _1.reverse

      val fileWidth: Int =
        rows.map { (row: Row) => row.origin.lay(row.frame.file)(_.file).length }.maximum.or(0)

      def at(row: Row): Teletype =
        tint(separator)(Teletype(if row.origin.present then t" ↳" else t"at"))

      def owner(row: Row): Teletype = row.origin match
        case origin: Block.Trace.Origin =>
          origin.owner.lay(blank): owner => tint(theme.subdue(accent(0), 0.85))(Teletype(owner))

        case _ =>
          val frame = row.frame
          val (prefix, segment) = Block.Trace.split(frame.owner)
          val colour = accent(accents(frame.namespace).or(0))

          if row.sameClass || frame.plumbing
          then tint(theme.subdue(colour, 0.85))(Teletype(t"$prefix$segment"))
          else
            val faded = tint(theme.subdue(colour, 0.5))(Teletype(prefix))
            e"$faded${bold(tint(colour)(Teletype(segment)))}"

      def dot(row: Row): Teletype = row.origin match
        case origin: Block.Trace.Origin =>
          origin.owner.lay(blank) { _ => tint(separator)(Teletype(t".")) }

        case _ =>
          tint(separator)(Teletype(if Block.Trace.joined(row.frame) then t"." else t"⌗"))

      def method(row: Row): Teletype = row.origin match
        case origin: Block.Trace.Origin =>
          tint(theme.subdue(theme.traceMethod, 0.85))(Teletype(origin.name.or(t"inlined from")))

        case _ =>
          val colour =
            if row.frame.plumbing then theme.subdue(theme.traceMethod, 0.85) else theme.traceMethod

          tint(colour)(Teletype(row.frame.method))

      def location(row: Row): Teletype =
        val (file, line, fileColour, lineColour) = row.origin match
          case origin: Block.Trace.Origin =>
            ( origin.file,
              origin.line.show,
              theme.subdue(theme.traceFile, 0.5),
              theme.subdue(theme.traceLine, 0.5) )

          case _ =>
            val fileColour =
              if row.sameFile then theme.subdue(theme.traceFile, 0.85) else theme.traceFile

            (row.frame.file, row.frame.line.let(_.show).or(t""), fileColour, theme.traceLine)

        val path = tint(fileColour)(Teletype(file.pad(fileWidth, Rtl)))
        e"$path${tint(separator)(Teletype(t":"))}${tint(lineColour)(Teletype(line))}"

      def code(row: Row): Teletype =
        val code = row.origin.lay(row.frame.code)(_.code).or(t"")
        tint(theme.subdue(theme.traceFile, 0.7))(Teletype(code))

      val scaffold =
        Scaffold[Row]
          ( Column(blank)(at),
            Column(blank, textAlign = TextAlignment.Right)(owner),
            Column(blank)(dot),
            Column(blank)(method),
            Column(blank)(location),
            Column(blank, sizing = columnar.Collapsible(0.5))(code) )

      given style: Table.Style =
        Table.Style
          ( padding    = 0,
            topLine    = Unset,
            bottomLine = Unset,
            titleLine  = Unset,
            sideLines  = BoxLine.Blank,
            innerLines = BoxLine.Blank,
            charset    = LineCharset.Default )

      val grid = scaffold.tabulate(rows).grid(width.max(8))
      val dataOnly = grid.copy(sections = grid.sections.skip(1))

      // A row is words the grid cannot break (a class name, a location), so one wider than the
      // width, once the source column has gone, is wrapped hard as a code line is, rather than
      // clipped.
      Flow.wrap(init, width.max(1)).to[List] +
        dataOnly.render.to[List].bind: (row: Teletype) => hardWrap(row, width)

    stacks.indexed.bind: (stack0: Block.Trace.Stack, index: Ordinal) =>
      val prefix: List[Teletype] =
        if index.n0 == 0 then Nil else List(tint(theme.foreground)(Teletype(t"caused by:")))

      prefix + stack(stack0)

  private def chart(kind: Block.Chart.Kind, series: List[Block.Series], width: Int)
  :   List[Teletype] =

    val labelWidth = series.map(_.label).map(phrase).map(_.length).maximum.or(0)
    val room = (width - labelWidth - 2).max(4)
    val most = series.bind(_.values).maximum.or(1.0).max(1e-9)

    def label(series0: Block.Series): Teletype =
      val text = phrase(series0.label).pad(labelWidth)
      series0.tone.lay(text)(toned(_)(text)).append(Teletype(t"  "))

    kind match
      case Block.Chart.Kind.Sparkline =>
        series.map: (series0: Block.Series) =>
          label(series0).append(gaugeLine(series0.values.to[Sequence], room))

      case Block.Chart.Kind.Bars | Block.Chart.Kind.Histogram =>
        val fill = if glyphs == Gaugeable.Glyphs.Ascii then t"#" else t"█"

        series.bind: (series0: Block.Series) =>
          series0.values.indexed.map: (value: Double, index: Ordinal) =>
            val cells = ((value/most)*(room - 8)).toInt.max(if value > 0 then 1 else 0)
            val filled = Teletype(fill*cells)
            val bar = series0.tone.lay(toned(Tone.Accent)(filled))(toned(_)(filled))
            val prefix = if index.n0 == 0 then label(series0) else Teletype(t" "*(labelWidth + 2))
            prefix.append(bar).append(faint(Teletype(t" ${figure(value)}")))

  private def gauge
    ( status:  Status,
      caption: Optional[List[Inline]],
      width:   Int,
      tick:    Tui.Tick,
      banded:  Boolean = false )
  :   List[Teletype] =

    val text: Optional[Text] = caption.let(Inline.plain(_))

    inline def line[status: Gaugeable](value: status): List[Teletype] =
      text.lay(List(gaugeLine(value, width, tick))): caption =>
        List(gaugeLine(Tui.Captioned(value, caption), width, tick))

    // A bar fills its row, caption and all. Ultimatum's `Tui.Captioned` holds the bar to its
    // design's preferred width, so the caption is laid out here instead, the bar taking what it
    // leaves; or, in a band, half of the row, whatever the caption, which is shortened to the
    // other half if it is longer.
    inline def filled[status: Gaugeable](value: status): List[Teletype] =
      text.lay(List(gaugeLine(value, width, tick))): caption =>
        val layout = summon[Tui.CaptionLayout]
        val room =
          if banded then (width/2).max(1) else layout.gaugeWidth(width, caption, width, gauging)

        List(layout.compose(gaugeLine(value, room, tick), room, caption, width, gauging))

    // Progress of unknown extent is a one-character spinner beside its caption, not a bar
    // sweeping the width: there is no extent to show. Ultimatum's spinners are designs for a
    // `Tui.Fraction` that animate on the tick's frame.
    def spinner: List[Teletype] =
      val mark = gaugeLine(Tui.Fraction(0.0), 1, tick)(using TerminalRenderer.ring)
      List(text.lay(mark) { caption => e"$mark ${caption}" })

    status match
      case Status.Fraction(value)        => filled(Tui.Fraction(value))
      case Status.Indeterminate()        => spinner
      case Status.Reckoning(done, total) => filled(Tui.Reckoning(done, total))
      case Status.Elapsed(seconds)       => line(Duration((seconds*1000).toLong))
      case Status.Remaining(seconds)     => line(Tui.Countdown(Duration((seconds*1000).toLong)))

      case Status.Standing(standing) =>
        val mapped = standing match
          case Standing.Pending   => ultimatum.Tui.Standing.Pending
          case Standing.Running   => ultimatum.Tui.Standing.Running
          case Standing.Succeeded => ultimatum.Tui.Standing.Succeeded
          case Standing.Failed    => ultimatum.Tui.Standing.Failed
          case Standing.Warned    => ultimatum.Tui.Standing.Warned
          case Standing.Skipped   => ultimatum.Tui.Standing.Skipped

        val mark = gaugeLine(mapped, 1, tick)
        List(text.lay(mark) { caption => e"$mark ${caption}" })

      case Status.Steps(steps) =>
        val mapped: Sequence[ultimatum.Tui.Step] =
          steps.map: (step: Step) =>
            val standing = step.standing match
              case Standing.Pending   => ultimatum.Tui.Standing.Pending
              case Standing.Running   => ultimatum.Tui.Standing.Running
              case Standing.Succeeded => ultimatum.Tui.Standing.Succeeded
              case Standing.Failed    => ultimatum.Tui.Standing.Failed
              case Standing.Warned    => ultimatum.Tui.Standing.Warned
              case Standing.Skipped   => ultimatum.Tui.Standing.Skipped

            ultimatum.Tui.Step(Inline.plain(step.name), standing, step.detail.let(Inline.plain(_)))

          . to[Sequence]

        val rows = gaugeRows(mapped, width, tick)
        text.lay(rows): caption => bold(Teletype(caption)) :: rows

  // Plain text, for logs and machine-adjacent output.
  def plain(blocks0: List[Block], width: Int): Text =
    blocks(blocks0, width).map(_.plain).join(t"\n")

  // This renderer for a stream which takes no escape sequences, where a ribbon would be left
  // as its arrows alone.
  private[pyrocosm] def suited(using stdio: Stdio): TerminalRenderer =
    if !ribbons || stdio.termcap.ansi then this
    else TerminalRenderer(theme, justify, purview, editor, false)

  // The blocks, printed on one stream: `print` on the error stream, for what is wrong, and
  // `printOut` on the output stream, for what was asked for. A command's report, which may
  // have both, is printed by `Reports.print`, which sends each block to its own.
  def print(blocks0: List[Block], width: Int)(using Stdio): Unit =
    suited.blocks(blocks0, width).each(Err.println(_))

  def printOut(blocks0: List[Block], width: Int)(using Stdio): Unit =
    suited.blocks(blocks0, width).each(Out.println(_))
