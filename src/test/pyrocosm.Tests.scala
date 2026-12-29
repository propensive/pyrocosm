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
import dysasymptotics.{linearAccess, linearSize}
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

import Fixtures.subdirectory

case class Person(name: Text, age: Int)

// What a cell holds, as a list and as a sequence, to see that each is written as the other is.
case class Listed(blocks: List[Block], history: List[Text], none: List[Block])
case class Sequenced(blocks: Sequence[Block], history: Sequence[Text], none: Sequence[Block])

object Fixtures:
  // A directory `name` made beneath `directory`, by its path: how a suite lays out the several
  // directories it needs inside the one scratch directory, a `Filing.temporary` loan, that holds
  // them all and is deleted when the suite ends.
  def subdirectory(directory: Path on Linux, name: Text): Text =
    val path = java.nio.file.Path.of(directory.encode.s, name.s).nn
    java.nio.file.Files.createDirectories(path).nn.toString.tt

// A kind of metadata, as fume's benchmark summary will be: a record with text that has newlines
// and non-ASCII characters in it, since the note body must survive git's own handling.
object Bench:
  given benchRecordable: Bench is Recordable = Recordable[Bench](t"bench")

case class Bench(name: Text, mean: Double, remark: Text)

// The shape of the model's `Inline` and `Block`: a sum whose variants recurse through a `List` of
// the sum itself. Both codecs must derive it in place, with no hand-anchored instance.
enum Twig derives Discernible:
  case Leaf(text: Text)
  case Branch(children: List[Twig])

enum Direct derives Discernible:
  case Leaf
  case Branch(left: Direct, value: Int, right: Direct)

// Message types for the remote channel tests: two layouts, so a protocol mismatch can be shown.
enum Ping derives Discernible:
  case Hello(text: Text, count: Int)
  case Count(count: Int)

enum Pong derives Discernible:
  case Hello(text: Text)

object Tests extends Suite(m"Pyrocosm tests"):
  // The plain-`java` entry point the release script and CI use (`java -cp <test jar>
  // pyrocosm.Tests`), through the harness every tool's is.
  def main(args: scala.Array[String]): Unit = Harness.main(args, Tests, SwarmTests, ServicesTests, CompilerTests, GraftTests, ActionsTests, ItemTests, ScrollTests, BandTests, DiagnosticTests)

  // The first tests, which share nothing with the rest, are a method of their own: with them,
  // `run` would be larger than the 64 kB the JVM allows a method.
  private def model(): Unit =
    test(m"a live cell's assignment publishes the value"):
      val live = Live(1)
      live() = 2
      live()

    . assert(_ == 2)

    test(m"a live cell's assignment wakes every bound frontend"):
      val live = Live(t"a")
      var wakes = 0
      live.bindWake: () => wakes += 1
      live.bindWake: () => wakes += 1
      live() = t"b"
      wakes

    . assert(_ == 2)

    test(m"append extends a live sequence cell"):
      // `Sequence(1, 2)` is a `Sequence[Int] & Populated`; the cell must be typed as the plain
      // sequence.
      val live = Live(Sequence(1, 2): Sequence[Int])
      live.append(3)
      live()

    . assert(_ == Sequence(1, 2, 3))

    test(m"prepend puts an element before a live sequence cell's others"):
      val live: Live[Sequence[Int]] = Live(Sequence())
      live.prepend(2)
      live.append(3)
      live.prepend(1)
      (live(), live.versioned(1))

    . assert(_ == (Sequence(1, 2, 3), 3))

    // A cell's content is compared with what it held before, to see whether it changed: two
    // sequences of equal elements are equal, though they are not one object, and a sequence is
    // never equal to a list.
    test(m"sequences of equal blocks are equal, and are not the same object"):
      def content: Sequence[Block] =
        Sequence(Block.paragraph(t"one"), Block.Group(List(Block.paragraph(t"two"))))

      val one: Sequence[Block] = content
      val other: Sequence[Block] = content
      val longer: Sequence[Block] = other :+ Block.paragraph(t"three")
      val same: Boolean = one.asInstanceOf[AnyRef] eq other.asInstanceOf[AnyRef]
      (one == other, same, one == longer, longer.keep(2) == one)

    . assert(_ == (true, false, false, true))

    // What a cell holds travels as it did when it was a list: a hub and a leaf either side of
    // the change read each other's.
    val travelling: List[Block] =
      List
        ( Block.Heading(1, Inline.text(t"A heading")),
          Block.paragraph(t"A paragraph"),
          Block.Group(List(Block.paragraph(t"grouped"), Block.Output(t"printed\n"))),
          Block.Gauge(Status.Fraction(0.5), Inline.text(t"half")),
          Block.Paragraph(Nil) )

    val recalled: List[Text] = List(t"val x = 1", t"", t"a \"quoted\" line")
    val listed: Listed = Listed(travelling, recalled, Nil)
    val sequenced: Sequenced = Sequenced(travelling.to[Sequence], recalled.to[Sequence], Sequence())

    test(m"a sequence of blocks is written as TEL exactly as a list of them is"):
      val list: Text = listed.in[Tel].show
      val sequence: Text = sequenced.in[Tel].show
      (list == sequence, list.length > 100)

    . assert(_ == (true, true))

    test(m"a sequence is read from the TEL of a list, and a list from that of a sequence"):
      ( listed.in[Tel].show.read[Tel].as[Sequenced] == sequenced,
        sequenced.in[Tel].show.read[Tel].as[Listed] == listed )

    . assert(_ == (true, true))

    test(m"a sequence is written as JSON exactly as a list is, and each reads the other's"):
      val list: Text = recalled.in[Json].show
      val sequence: Text = recalled.to[Sequence].in[Json].show

      ( list, sequence, list.read[Json].as[Sequence[Text]] == recalled.to[Sequence],
        sequence.read[Json].as[List[Text]] == recalled,
        (Sequence(): Sequence[Text]).in[Json].show )

    . assert(_ == (t"""["val x = 1","","a \\"quoted\\" line"]""",
        t"""["val x = 1","","a \\"quoted\\" line"]""", true, true, t"[]"))

    // A cell's content is a sequence and the content nested in a block a list: what is asked
    // of one is answered as of the other.
    test(m"a sequence of blocks offers the actions, links and animation a list of them does"):
      val press: Action = Action(t"press")
      val follow: Action = Action(t"follow")
      val link: Inline = Inline.Link(Inline.Destination.Internal(follow), Inline.text(t"a link"))
      val item: Block.Item = Block.Item(List(Block.paragraph(t"an item")), action = press)

      val blocks: List[Block] =
        List
          ( Block.Paragraph(List(link)), Block.Listing(false, List(item)),
            Block.Gauge(Status.Indeterminate(), Unset) )

      val cell: Sequence[Block] = blocks.to[Sequence]

      ( Actions.of(cell) == Actions.of(blocks), Actions.of(cell).map(_.label),
        Actions.linked(cell).map(_.label), Actions.linked(cell) == Actions.linked(blocks),
        Actions.animated(cell),
        Actions.animated(cell.keep(2)), Actions.settled(cell), Actions.settled(cell.keep(2)),
        Actions.of(Sequence(): Sequence[Block]), Actions.of(Nil: List[Block]) )

    . assert(_ == (true, List(t"press"), List(t"follow"), true, true, false, 2, 2, Nil, Nil))

    test(m"a sequence of blocks is rendered as a list of them is, for a terminal and a page"):
      val code: Block = Block.Code(Language.Scala, List(Block.Line(List(Token.plain(t"run")))))

      val blocks: List[Block] =
        List
          ( Block.paragraph(t"before"), code, Block.Output(t"printed\n"),
            Block.Output(t"again\n"), code, Block.Output(t"last\n") )

      val cell: Sequence[Block] = blocks.to[Sequence]
      val terminal = TerminalRenderer()
      val html = HtmlRenderer()

      ( terminal.blocks(cell, 40).map(_.plain) == terminal.blocks(blocks, 40).map(_.plain),
        terminal.blocks(cell, 40).size, html.blocks(cell).show == html.blocks(blocks).show,
        html.blocks(cell).show.sub(t"pyro-code-ran", t"").length ==
          html.blocks(cell).show.length - 2*t"pyro-code-ran".length,
        terminal.blocks(Sequence(): Sequence[Block], 40), html.blocks(Nil: List[Block]).show )

    . assert(_ == (true, 11, true, true, Nil, t""))

    test(m"a hint is found by its type"):
      Hints(hints.Proportion(0.3), hints.web.Card)[hints.Proportion]

    . assert(_ == hints.Proportion(0.3))

    test(m"an absent hint is Unset"):
      Hints(hints.Proportion(0.3))[hints.terminal.MaxRows]

    . assert(_ == Unset)

    test(m"a renderer-specific hint is found by that renderer"):
      Hints(hints.web.Card, hints.terminal.Occupancy.Inline)[hints.terminal.Occupancy]

    . assert(_ == hints.terminal.Occupancy.Inline)

    test(m"text exhibits as itself"):
      t"hello".exhibit

    . assert(_ == Inline.Textual(t"hello"))

    test(m"a case class derives a record titled by its type"):
      val exhibit: Inline | Block = Person(t"Simon", 72).exhibit

      exhibit match
        case Block.Record(entries, title) =>
          entries.size == 2 && title == Inline.text(t"Person")

        case _ =>
          false

    . assert(_ == true)

    test(m"a list of values exhibits as a listing"):
      val exhibit: Inline | Block = (List(1, 2, 3): List[Int]).exhibit

      exhibit match
        case Block.Listing(false, items) => items.size == 3
        case _                           => false

    . assert(_ == true)

    // ── Trees of data ─────────────────────────────────────────────────────────────────────

    // A node's label as text, and the open states down the first branch.
    def labels(node: Block.TreeNode): List[Text] =
      Inline.plain(node.label) :: node.children.bind(labels)

    def opens(node: Block.TreeNode): List[Optional[Boolean]] =
      node.open :: node.children.head.lay(Nil: List[Optional[Boolean]])(opens)

    val jsonTree: Block =
      j"""{"name": "Ada", "tags": ["x", "y"], "nested": {"deep": {"n": 1}}}""".exhibit

    test(m"JSON exhibits as a tree of its keys and values"):
      jsonTree match
        case Block.Tree(root :: Nil) => labels(root)
        case _                       => Nil

    . assert: texts =>
        texts.exists(_.contains(t"name")) && texts.exists(_.contains(t"\"Ada\"")) &&
          texts.exists(_.contains(t"[1] ")) && texts.exists(_.contains(t"2 elements"))

    test(m"the root and its children start open, anything deeper closed"):
      jsonTree match
        case Block.Tree(root :: Nil) =>
          val nested = root.children.at(Ter).or(root)
          (root.open, nested.open, nested.children.head.let(_.open), root.children.head.let(_.open))

        case _ =>
          Unset

    . assert(_ == (true, true, false, Unset))

    test(m"YAML exhibits as a tree"):
      val yaml: Yaml =
        y"""
          name: Ada
          tags:
            - x
            - y
        """

      yaml.exhibit match
        case Block.Tree(root :: Nil) => labels(root)
        case _                       => Nil

    . assert: texts =>
        texts.exists(_.contains(t"name: Ada")) && texts.exists(_.contains(t"- y")) &&
          texts.exists(_.contains(t"2 items"))

    test(m"CBOR exhibits as a tree"):
      Person(t"Ada", 36).in[Cbor].exhibit match
        case Block.Tree(root :: Nil) => labels(root)
        case _                       => Nil

    . assert: texts =>
        texts.exists(_.contains(t"\"Ada\"")) && texts.exists(_.contains(t"age: 36")) &&
          texts.exists(_.contains(t"2 entries"))

    test(m"XML exhibits as a tree of its elements"):
      x"""<a b="1"><c>text</c><d><e/></d></a>""".exhibit match
        case Block.Tree(root :: Nil) => (labels(root), opens(root))
        case _                       => (Nil, Nil)

    . assert: (texts, opens) =>
        texts.exists(_.contains(t"<a b=\"1\">")) && texts.exists(_ == t"<c>text</c>") &&
          texts.exists(_ == t"<e/>") && opens == List(true, Unset)

    test(m"TEL exhibits as a tree of its compounds"):
      t"""person Ada\n  age 36\n  address\n    city London\n""".read[Tel].exhibit match
        case Block.Tree(root :: Nil) => (labels(root), opens(root))
        case _                       => (Nil, Nil)

    . assert: (texts, opens) =>
        texts == List(t"person Ada", t"age 36", t"address", t"city London") &&
          opens == List(true, Unset)

    test(m"a collapsible node renders as details named by its path"):
      val text = HtmlRenderer().block(jsonTree).show
      text.contains(t"""<details class="pyro-node" open data-node="0">""") &&
        text.contains(t"""data-node="0.2.0"""") && !text.contains(t"""open data-node="0.2.0"""")

    . assert(_ == true)

    test(m"markdown converts node for node"):
      val exhibit: Block = Parser.parse(t"# Title\n\nSome *emphasis* here.").exhibit

      exhibit match
        case Block.Group(Block.Heading(1, _, _) :: Block.Paragraph(content) :: Nil) =>
          content.exists:
            case Inline.Emphasis(_) => true
            case _                  => false

        case _ =>
          false

    . assert(_ == true)

    test(m"every live cell is reachable from the interface"):
      val run = Action(t"run")

      val panel =
        Panel
          ( Panel.Id(t"main"),
            Panel.Role.Primary,
            Unset,
            Live(Sequence()),
            controls = List(Control.Button(Inline.text(t"Run"), run)) )

      val verbose = Control.Toggle(Toggle(), Inline.text(t"Verbose"))
      val interface = Interface(Inline.text(t"Gallery"), List(panel), List(verbose))
      (interface.cells.size, !interface.cells.filter(_.eq(interface.activities)).nil)

    . assert(_ == (4, true))

  def run(): Unit =
    model()

    val tree: Twig =
      Twig.Branch(List(Twig.Leaf(t"a"), Twig.Branch(List(Twig.Leaf(t"b"), Twig.Leaf(t"c")))))

    test(m"a sum recursive through a list round-trips as JSON"):
      tree.in[Json].show.read[Json].as[Twig]

    . assert(_ == tree)

    test(m"a sum recursive through a list round-trips as TEL"):
      tree.in[Tel].as[Twig]

    . assert(_ == tree)

    test(m"a sum recursive through a list round-trips as TEL text"):
      tree.in[Tel].show.read[Tel].as[Twig]

    . assert(_ == tree)

    // Three frames: a token is added to the first line, then a line is inserted before it and a
    // token of the first line moves to the new line.
    val animatedFrames: List[List[Block.Line]] =
      def line(words: List[Text]): Block.Line = Block.Line(words.map(Token.plain(_)))

      List
        ( List(line(List(t"val", t"x"))),
          List(line(List(t"val", t"x", t"=", t"1"))),
          List(line(List(t"val", t"y")), line(List(t"val", t"x", t"=", t"y"))) )

    val animation: Block.Animation = Block.Animation.of(animatedFrames)

    def atomsIn(f: Int): List[Text] = animation.placements.filter(_.slide == f).map(_.atom)

    // `val x` survives into every frame; frame 1's `1` is replaced by `y` in frame 2.
    test(m"alignment keeps a surviving token's identity across frames"):
      (atomsIn(0).all(atomsIn(1).has(_)), atomsIn(0).all(atomsIn(2).has(_)))

    . assert(_ == (true, true))

    test(m"alignment places an inserted line's tokens on the new line"):
      animation.lines(2).map(_.map(_.text))

    . assert(_ == List(List(t"val", t"y"), List(t"val", t"x", t"=", t"y")))

    test(m"the first frame's lines are the block's lines"):
      animation.lines(0).map(_.map(_.text))

    . assert(_ == List(List(t"val", t"x")))

    // One line spread over three: every token keeps its identity, on a new line.
    test(m"a token moved to another line keeps its identity"):
      def line(words: List[Text]): Block.Line = Block.Line(words.map(Token.plain(_)))
      val joined: List[Block.Line] = List(line(List(t"a", t"b", t"c")))
      val split: List[Block.Line] = List(line(List(t"a")), line(List(t"b")), line(List(t"c")))
      val spread = Block.Animation.of(List(joined, split))
      val before: List[Text] = spread.placements.filter(_.slide == 0).map(_.atom)
      val after: List[Text] = spread.placements.filter(_.slide == 1).map(_.atom)
      (spread.atoms.size, before.all(after.has(_)), spread.lines(1).map(_.map(_.text)))

    . assert(_ == (3, true, List(List(t"a"), List(t"b"), List(t"c"))))

    // Two lists trading shapes: whatever survives, it survives in order — no two kept tokens
    // ever swap.
    test(m"surviving tokens keep their order between frames"):
      def line(words: List[Text]): Block.Line = Block.Line(words.map(Token.plain(_)))

      val first: List[Block.Line] =
        List
          ( line(List(t"List", t"(", t"1", t"2", t"3", t")")),
            line(List(t"List", t"(")),
            line(List(t"4")),
            line(List(t"5")),
            line(List(t"6")),
            line(List(t")")) )

      val second: List[Block.Line] =
        List
          ( line(List(t"List", t"(")),
            line(List(t"1")),
            line(List(t"2")),
            line(List(t"3")),
            line(List(t")")),
            line(List(t"List", t"(", t"4", t"5", t"6", t")")) )

      val traded = Block.Animation.of(List(first, second))

      val before: List[Text] = traded.placements.filter(_.slide == 0).map(_.atom)
      val after: List[Text] = traded.placements.filter(_.slide == 1).map(_.atom)
      val kept: List[Text] = before.filter(after.has(_))
      kept == after.filter(kept.has(_))

    . assert(_ == true)

    val animatedBlock: Block =
      Block.Code(Language.Plain, animatedFrames.head.or(Nil), Nil, Unset, animation)

    test(m"the terminal renders a deck as its slides in sequence, each under a marker"):
      def leaf(text: Text): Block.Leaf = Block.Leaf(List(Block.paragraph(text)))
      val deck: Block = Block.Deck(List(leaf(t"one"), leaf(t"two")))

      TerminalRenderer().block(deck, 40).map(_.plain).filter(_ != t"")

    . assert(_ == List(t"slide 1 of 2", t"one", t"slide 2 of 2", t"two"))

    test(m"the terminal renders an animated block as its slides in sequence"):
      val rows: List[Text] = TerminalRenderer().block(animatedBlock, 60).map(_.plain.trim)
      (rows.count(_.starts(t"step ")), rows.has(t"step 3 of 3"), rows.has(t"valx=y"))

    . assert(_ == (3, true, true))

    test(m"a justifying renderer spreads every row but a paragraph's last to the width"):
      val rest: Text = t"being lazy, lies down again in the sun to sleep."
      val prose: Text = t"The quick brown fox jumps over the lazy dog, and then the dog, $rest"

      val rows: List[Text] =
        TerminalRenderer(justify = true).block(Block.paragraph(prose), 40).map(_.plain)

      val body: List[Text] = rows.keep(rows.size - 1)
      (rows.size > 2, body.all(_.length == 40), rows.last.lay(0)(_.length) <= 40)

    . assert(_ == (true, true, true))

    test(m"a renderer not justifying leaves rows ragged"):
      val rest: Text = t"being lazy, lies down again in the sun to sleep."
      val prose: Text = t"The quick brown fox jumps over the lazy dog, and then the dog, $rest"
      val rows: List[Text] = TerminalRenderer().block(Block.paragraph(prose), 40).map(_.plain)
      rows.keep(rows.size - 1).all(_.length == 40)

    . assert(_ == false)

    test(m"an animated code block round-trips as TEL text"):
      animatedBlock.in[Tel].show.read[Tel].as[Block]

    . assert(_ == animatedBlock)

    test(m"an animated code block renders its first frame with atom ids and its data"):
      val html: Text = HtmlRenderer().block(animatedBlock).show

      ( html.contains(t"data-atom="),
        html.contains(t"pyro-animation-data"),
        html.contains(t"\"placements\"") )

    . assert(_ == (true, true, true))

    // Each slide's details: a label, a hold, a time, a language and a mark, in its own
    // coordinates; the second slide has them all, and the third a mark across its two lines
    // and is arrived at by a fade of a second.
    val detailed: Block.Animation =
      Block.Animation.of(animatedFrames, List
        ( Block.Slide.Detail(),
          Block.Slide.Detail
            ( Inline.text(t"a value"),
              2.0,
              3.0,
              Language.Java,
              List(Block.Note(0, 0, 3, Block.Note.Style.Highlight, Inline.text(t"the keyword"))) ),
          Block.Slide.Detail
            ( notes      =
                List(Block.Note(0, 0, 3, Block.Note.Style.Caution, Inline.text(t"spans"), 1)),
              transition = Block.Transition.Kind.Fade,
              duration   = 1.0 ) ))

    def slide(index: Int): Block.Slide = detailed.slides.skip(index).head.or(Block.Slide(-1))

    def transition(index: Int): Block.Transition =
      detailed.transitions.skip(index).head.or(Block.Transition(-1, -1))

    test(m"a slide's details reach the animation, and the others keep their defaults"):
      ( slide(1).label,
        slide(1).hold,
        slide(1).at,
        slide(1).language,
        slide(1).notes.size,
        slide(0).at,
        slide(2).notes.head.let(_.last) )

    . assert(_ == (Inline.text(t"a value"), 2.0, 3.0, Language.Java, 1, Unset, 1))

    // Into the second slide two tokens arrive and nothing departs or moves; into the third a
    // token departs, a line is inserted before the first, and the slide's detail says how.
    test(m"the transition into each slide says what arrives, departs and is inserted"):
      ( detailed.transitions.map { transition => (transition.from, transition.to) },
        transition(0).arriving.size, transition(0).departing.size, transition(0).moved.size,
        transition(1).departing.size >= 1, transition(1).inserted.size, transition(1).removed.size,
        transition(1).kind, transition(1).duration, transition(0).kind )

    . assert: result =>
        result == (List((0, 1), (1, 2)), 2, 0, 0, true, 1, 0, Block.Transition.Kind.Fade, 1.0,
            Block.Transition.Kind.Morph)

    // A line appended after the first: the first line remains, named by its own end, so
    // nothing moves and one line is inserted — the last line is not a line apart.
    test(m"a line appended is an insertion, and the line before it remains"):
      def line(words: List[Text]): Block.Line = Block.Line(words.map(Token.plain(_)))
      val before: List[Block.Line] = List(line(List(t"a", t"b")))
      val after: List[Block.Line] = List(line(List(t"a", t"b")), line(List(t"c")))
      val appended = Block.Animation.of(List(before, after))

      appended.transitions.head.let: (transition: Block.Transition) =>
        ( transition.moved.size,
          transition.inserted.size,
          transition.arriving.size,
          transition.removed.size )

    . assert(_ == (0, 1, 1, 0))

    test(m"a token moved to another line is a move of the transition"):
      def line(words: List[Text]): Block.Line = Block.Line(words.map(Token.plain(_)))
      val joined: List[Block.Line] = List(line(List(t"a", t"b", t"c")))
      val split: List[Block.Line] = List(line(List(t"a")), line(List(t"b")), line(List(t"c")))
      val spread = Block.Animation.of(List(joined, split))

      spread.transitions.head.let: (transition: Block.Transition) =>
        (transition.moved.size, transition.inserted.size, transition.arriving.size)

    . assert(_ == (2, 2, 0))

    val detailedBlock: Block =
      Block.Code(Language.Plain, animatedFrames.head.or(Nil), Nil, Unset, detailed)

    test(m"an animated block's slide details and transitions round-trip as TEL text"):
      detailedBlock.in[Tel].show.read[Tel].as[Block]

    . assert(_ == detailedBlock)

    test(m"an animated block renders its first slide's marks, steps and language, and its data"):
      val detail =
        Block.Slide.Detail
          ( Inline.text(t"the start"),
            Unset,
            3.0,
            Language.Java,
            List(Block.Note(0, 0, 3, Block.Note.Style.Highlight, Inline.text(t"the keyword"))) )

      val first: Block.Animation = Block.Animation.of(animatedFrames, List(detail))
      val code: Block = Block.Code(Language.Plain, animatedFrames.head.or(Nil), Nil, Unset, first)
      val html: Text = HtmlRenderer().block(code).show

      ( html.contains(t"pyro-marked-highlight"),
        html.contains(t"pyro-marker-highlight"),
        html.contains(t"pyro-animation-steps"),
        html.contains(t"the start"),
        html.contains(t"\"at\":3.0"),
        html.contains(t"\"notes\":[{"),
        html.contains(t"pyro-language-java"),
        html.contains(t"\"transitions\":[{\"from\":0,\"to\":1,\"kind\":\"morph\"") )

    . assert(_ == (true, true, true, true, true, true, true, true))

    test(m"an animated block lists every slide as a numbered step, its label beside it"):
      val details: List[Block.Slide.Detail] =
        List(Block.Slide.Detail(Inline.text(t"the start")), Block.Slide.Detail(Inline.text(t"then")))

      val animation: Block.Animation = Block.Animation.of(animatedFrames, details)
      val code: Block = Block.Code(Language.Plain, animatedFrames.head.or(Nil), Nil, Unset, animation)
      val html: Text = HtmlRenderer().block(code).show
      val pieces = scala.collection.immutable.ArraySeq.unsafeWrapArray(html.s.split("<li ").nn)
      val steps: scala.List[String] = pieces.toList.drop(1).map(_.nn)

      ( steps.size,
        steps.map(_.contains("pyro-current")),
        steps.zipWithIndex.forall: (step, index) =>
          step.contains(s"data-step=\"$index\"") && step.contains(s">${index + 1}</button>"),
        html.contains(t"aria-current=\"step\""),
        steps.headOption.exists(_.contains("the start")),
        html.contains(t"pyro-animation-prev") || html.contains(t"pyro-animation-label") )

    . assert(_ == (3, scala.List(true, false, false), true, true, true, false))

    test(m"a block with a focus note is marked as focusing, plain or animated"):
      val focus: Block.Note = Block.Note(0, 0, 3, Block.Note.Style.Focus)
      val plain: Block = Block.Code(Language.Plain, animatedFrames.head.or(Nil), List(focus))
      val detail: Block.Slide.Detail = Block.Slide.Detail(notes = List(focus))
      val animation: Block.Animation = Block.Animation.of(animatedFrames, List(detail))
      val animated: Block = Block.Code(Language.Plain, animatedFrames.head.or(Nil), Nil, Unset, animation)
      val none: Block = Block.Code(Language.Plain, animatedFrames.head.or(Nil))

      ( HtmlRenderer().block(plain).show.contains(t"pyro-focusing"),
        HtmlRenderer().block(animated).show.contains(t"pyro-focusing"),
        HtmlRenderer().block(animated).show.contains(t"\"style\":\"focus\""),
        HtmlRenderer().block(none).show.contains(t"pyro-focusing") )

    . assert(_ == (true, true, true, false))

    test(m"a comment and a substitute are accents of their own, by name, set in italics"):
      val comment: Token = Token(t"// a comment", Token.Accent.Comment)
      val html: Text = HtmlRenderer().token(comment).show

      ( Token.Accent.parse(t"comment"), Token.Accent.parse(t"substitute"),
        html.contains(t"pyro-accent-comment"),
        WebStyles.css(WebTheme.default).show.contains(t".pyro-accent-comment, .pyro-accent-substitute {"),
        WebStyles.css(WebTheme.default).show.contains(t"h1 code.pyro-code") )

    . assert(_ == (Token.Accent.Comment, Token.Accent.Substitute, true, true, true))

    test(m"a code block's path and alternatives round-trip as TEL text, and render as a header"):
      val first: List[Block.Line] = animatedFrames.head.or(Nil)
      val animation: Block.Animation = Block.Animation.of(animatedFrames)

      val alternatives: List[Block.Alternative] =
        List
          ( Block.Alternative(Inline.text(t"Bash"), Language.Plain, first, Nil, animation),
            Block.Alternative(Inline.text(t"Fish"), Language.Plain, first) )

      val code: Block =
        Block.Code(Language.Plain, first, Nil, Unset, animation, Unset, t"config.json", alternatives)

      val html: Text = HtmlRenderer().block(code).show
      val pieces = scala.collection.immutable.ArraySeq.unsafeWrapArray(html.s.split("class=\"pyro-alternative").nn)

      ( code.in[Tel].show.read[Tel].as[Block] == code,
        html.contains(t"pyro-code-path\">config.json"),
        html.contains(t"<li class=\"pyro-code-tab pyro-current\" data-alternative=\"0\"><button type=\"button\">Bash</button></li>"),
        html.contains(t"data-alternative=\"1\"><button type=\"button\">Fish</button>"),
        pieces.length,
        TerminalRenderer().block(code, 60).map(_.plain).head.let(_.contains(t"config.json")).or(false) )

    . assert(_ == (true, true, true, true, 3, true))

    val emptyToken: Block =
      Block.Code
        ( Language.Plain,
          List(Block.Line(List(Token.plain(t"x"))), Block.Line(List(Token.plain(t"")))) )

    // An empty text is written as a compound with no atom (see `textTelEncodable`).
    test(m"a code line with an empty token round-trips as TEL text"):
      emptyToken.in[Tel].show.read[Tel].as[Block]

    . assert(_ == emptyToken)

    val emptyCells: Block =
      Block.Table
        ( List(Block.Column(Inline.text(t""))),
          List(Block.Row(List(Block.Cell(List(Inline.Textual(t"")))))) )

    test(m"empty phrasing and cells round-trip as TEL text"):
      emptyCells.in[Tel].show.read[Tel].as[Block]

    . assert(_ == emptyCells)

    val annotatedNote: List[Inline] =
      List(Inline.Textual(t"a "), Inline.Emphasis(Inline.text(t"monoid")))

    val annotated: Block =
      Block.Paragraph(List(Inline.Annotated(Inline.text(t"monad"), annotatedNote)))

    test(m"an annotated phrase round-trips as TEL text, and is plain by its content"):
      ( annotated.in[Tel].show.read[Tel].as[Block],
        Inline.plain(List(Inline.Annotated(Inline.text(t"monad"), Inline.text(t"x")))) )

    . assert(_ == (annotated, t"monad"))

    val anchored: Block =
      Block.Code
        ( Language.Plain, List(Block.Line(List(Token.plain(t"x")))), Nil, Unset, Unset, t"setup" )

    test(m"a code block's anchor round-trips as TEL text and is its element's id"):
      ( anchored.in[Tel].show.read[Tel].as[Block],
        HtmlRenderer().block(anchored).show.contains(t"id=\"setup\"") )

    . assert(_ == (anchored, true))

    // The derivation tutorial's own example of a type that "cannot be derived in place": direct
    // recursion, with no collection or `Optional` between the sum and itself.
    val direct: Direct = Direct.Branch(Direct.Leaf, 1, Direct.Branch(Direct.Leaf, 2, Direct.Leaf))

    test(m"a directly-recursive sum round-trips as JSON"):
      direct.in[Json].show.read[Json].as[Direct]

    . assert(_ == direct)

    test(m"a directly-recursive sum round-trips as TEL"):
      direct.in[Tel].show.read[Tel].as[Direct]

    . assert(_ == direct)

    val keypresses: List[Keypress] =
      List
        ( Keypress.CharKey('a'), Keypress.CharKey(' '), Keypress.CharKey('+'), Keypress.Enter,
          Keypress.FunctionKey(12), Keypress.Ctrl('C'), Keypress.Ctrl(Keypress.Left),
          Keypress.Shift(Keypress.Enter), Keypress.Alt(Keypress.Shift(Keypress.Tab)),
          Keypress.Meta(Keypress.Ctrl(Keypress.Alt(Keypress.Up))), Keypress.EscapeSeq('x') )

    test(m"every keypress parses back from its rendering"):
      keypresses.filter: (keypress: Keypress) => Keypresses.parse(keypress.show) != keypress

    . assert(_ == Nil)

    test(m"malformed keypress text does not parse"):
      List(t"", t"a", t"[⌃]", t"[⌃]+[⌃]", t"[⇧]+[a]", t"[⌃]+[é]").map(Keypresses.parse(_))

    . assert(_.all(_ == Unset))

    val run = Action(t"run")

    val drawingOpen: Text = t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 10 10">"""
    val drawingDefs: Text = t"""<defs><linearGradient id="grad"/></defs>"""
    val drawingSeries: Text = t"""<g id="series-0"><rect fill="url(#grad)"/></g>"""
    val drawingTail: Text = t"""<use href="#series-0"/></svg>"""
    val drawing: Text = t"""${drawingOpen}${drawingDefs}${drawingSeries}${drawingTail}"""

    val figure = Figure(Inline.text(t"a chart"), drawing)

    // A trace of two exceptions: a resolved frame with an inlining beneath it, a second frame of
    // the same class and file, a plumbing frame of an object with no line, and a cause.
    val traceInlining =
      Block.Trace.Origin(t"Inline.scala", 7, t"pyrocosm.Inline", t"text", t"List(Textual(text))")

    val traceFrames =
      List
        ( Block.Trace.Frame
            ( t"pyrocosm", t"pyrocosm.Tests", t"run", t"Tests.scala", 42, t"val x = 1", true, false,
              List(traceInlining) ),
          Block.Trace.Frame(t"pyrocosm", t"pyrocosm.Tests", t"main", t"Tests.scala", 1234),
          Block.Trace.Frame
            ( t"scala.runtime", t"scala.runtime.Ξfunction1", t"apply", t"function1.scala", Unset,
              Unset, false, true ) )

    val trace: Block =
      Block.Trace:
        List
          ( Block.Trace.Stack
              ( t"java.lang", t"IllegalStateException", Inline.text(t"bad state"), traceFrames ),
            Block.Trace.Stack
              ( t"java.io", t"IOException", Inline.text(t"disk"),
                List(Block.Trace.Frame(t"java.io", t"java.io.File", t"open", t"File.java", 9)) ) )

    val parseRow =
      Block.Row
        ( List(Block.Cell(Inline.text(t"parse")), Block.Cell(List(Inline.Amount(0.5, t"s")))),
          Tone.Success,
          run )

    val lengthRow =
      Block.Row(List(Block.Cell(Inline.text(t"length")), Block.Cell(Nil)), Unset, Unset, t"length")

    val textDestination = Inline.Destination.Local(t"/api/gossamer.Text")
    val textToken = Token(t"Text", Token.Accent.Typal, Unset, textDestination)

    val rich: Block =
      Block.Group:
        List
          ( Block.Heading(2, Inline.text(t"Results")),
            Block.Paragraph:
              List
                ( Inline.Textual(t"Press "),
                  Inline.Keystroke(Keypress.Ctrl('C')),
                  Inline.Textual(t" to stop; "),
                  Inline.Emphasis(Inline.text(t"emphasis")),
                  Inline.Strong(Inline.text(t"strong")),
                  Inline.Toned(Tone.Success, Inline.text(t"ok")),
                  Inline.Link(Inline.Destination.Internal(run), Inline.text(t"again")),
                  Inline.Link
                    ( Inline.Destination.Local(t"/api/gossamer.Text", t"length"),
                      Inline.text(t"length") ),
                  Inline.Snippet(Language.Scala, List(textToken)),
                  Inline.Math(unsafely(Ergo.parse(t"(x↗2 + y↗2)"))),
                  Inline.Symbol(Glyph.Check),
                  Inline.Reference(t"a1b2c3"),
                  Inline.Amount(0.0123, t"s"),
                  Inline.Numeral(3.5, 2),
                  Inline.Icon(t"/icon.svg", t"an icon"),
                  Inline.Swatch(Block.Rgb(255, 136, 0)),
                  Inline.Import(t"/api/gossamer", t"gossamer"),
                  Inline.Bookmark(t"/api/gossamer.Text", t"gossamer.Text"),
                  Inline.Break() ),
            Block.Table
              ( List
                  ( Block.Column(Inline.text(t"Name")),
                    Block.Column
                      ( Inline.text(t"Time"), Block.Alignment.End, Block.Sizing.Rigid, true ) ),
                List(parseRow, lengthRow),
                Inline.text(t"Benchmarks") ),
            Block.Code
              ( Language.Scala,
                List(Block.Line(List(Token(t"val", Token.Accent.Keyword), Token.plain(t" x")))),
                List(Block.Note(0, 0, 3, Block.Note.Style.Highlight, Inline.text(t"a keyword"), 0)),
                3 ),
            Block.Notice(Tone.Warning, Unset, List(Block.Rule())),
            Block.Diagnostic
              ( Tone.Failure,
                Block.Location(t"Foo.scala", 2, 5),
                List(Block.paragraph(t"Not found: x")),
                List
                  ( Block.Code
                      ( Language.Scala,
                        List(Block.Line(List(Token.plain(t"x")))),
                        List(Block.Note(0, 0, 0, Block.Note.Style.Erroneous)),
                        2 ) ),
                List(Block.paragraph(t"try y")) ),
            Block.Graph
              ( List(Block.Vertex(t"a", Inline.text(t"A")), Block.Vertex(t"b", Inline.text(t"B"))),
                List(Block.Edge(t"b", t"a")) ),
            Block.Gauge(Status.Reckoning(3, 10), Inline.text(t"progress")),
            Block.Gauge(Status.Elapsed.of(1.5*Second)),
            Block.Gauge(Status.Steps(List(Step(Inline.text(t"compile"), Standing.Running)))),
            Block.Listing
              ( true,
                List
                  ( Block.Item(List(Block.paragraph(t"one")), run),
                    Block.Item
                      ( List(Block.paragraph(t"two")),
                        Unset,
                        Inline.Destination.Local(t"/two") ) ) ),
            Block.Heading(3, Inline.text(t"Members"), t"members"),
            Block.Record
              ( List(Block.Entry(Inline.text(t"key"), List(Block.paragraph(t"value")))),
                Inline.text(t"R") ),
            Block.Disclosure
              ( Inline.text(t"more"),
                List(Block.Image(t"x.png", t"an image"), Block.Figure(figure)),
                true ),
            Block.Tree
              ( List
                  ( Block.TreeNode
                      ( Inline.text(t"root"),
                        List
                          ( Block.TreeNode
                              ( Inline.text(t"leaf"),
                                destination = Inline.Destination.Local(t"/leaf") ) ),
                        open = true ) ) ),
            Block.Chart
              ( Block.Chart.Kind.Sparkline, List(Block.Series(Inline.text(t"s"), List(1.0, 2.0))) ),
            trace )

    test(m"a block with every node round-trips as TEL"):
      rich.in[Tel].show.read[Tel].as[Block]

    . assert(_ == rich)

    test(m"a block with every node round-trips as BinTEL, under the schema derived from its type"):
      Pages.roundTrip(Page(List(rich)))

    . assert(_ == Page(List(rich)))

    test(m"a graph converts to a dag and back"):
      val graph: Block.Graph =
        Block.Graph
          ( List(Block.Vertex(t"a", Inline.text(t"A")), Block.Vertex(t"b", Inline.text(t"B"))),
            List(Block.Edge(t"b", t"a")) )

      Block.Graph.of(graph.dag).edges

    . assert(_ == List(Block.Edge(t"b", t"a")))

    test(m"a list of case classes exhibits as a table with a numeric column"):
      val exhibit: Inline | Block =
        (List(Person(t"Simon", 72), Person(t"Ada", 36)): List[Person]).exhibit

      exhibit match
        case Block.Table(columns, rows, _) =>
          columns.map(_.numeric) == List(false, true) && rows.size == 2

        case _ =>
          false

    . assert(_ == true)

    test(m"highlighted source exhibits as a code block"):
      val exhibit: Block = Scala.highlight(t"val x = 1").exhibit

      exhibit match
        case Block.Code(Language.Scala, lines, _, _, _, _, _, _) =>
          lines.at(Prim).let(_.tokens.at(Prim)).let(_.accent) == Token.Accent.Keyword

        case _ =>
          false

    . assert(_ == true)

    test(m"a fragment of highlighted source is numbered from where it came"):
      val code = Scala.highlight(t"val a = 1\nval b = 2\nval c = 3").fragment(1, 2).modelCode()
      (code.start, code.lines.size)

    . assert(_ == (2, 2))

    test(m"a compiler notice exhibits as a diagnostic with an excerpt"):
      val notice =
        anthology.Compiler.Notice
          ( anthology.Compiler.Importance.Error, t"Foo.scala", t"Not found: x", Span.line(1.z, 4.z, 1) )

      val diagnostic = Notices.diagnostic(notice, Notices.lines(t"val a = 1\nval b = x\nval c = 3"))

      diagnostic match
        case Block.Diagnostic(Tone.Failure, location, _, List(excerpt), _, _) =>
          excerpt match
            case Block.Code(_, lines, List(note), start, _, _, _, _) =>
              (location.let(_.text), lines.size, note.line, note.start, note.end, start)

            case _ =>
              Unset

        case _ =>
          Unset

    . assert(_ == (t"Foo.scala:2:5", 3, 1, 4, 5, 1))

    test(m"a compiler notice's bolt code is its diagnostic's"):
      val notice =
        anthology.Compiler.Notice
          ( anthology.Compiler.Importance.Error, t"Foo.scala", t"Not found: x", Unset,
            code = fulminate.Bolt('c', 7, 3) )

      Notices.diagnostic(notice).code.let(_.text)

    . assert(_ == t"↯/c.7.3")

    test(m"a multi-line code sample in a message becomes a code block"):
      val markup: List[Markup] =
        List
          ( Markup.Textual(t"Found:"),
            Markup.Code(delicious.Rendition.Default, List(Markup.Textual(t"val x =\n  1"))) )

      Notices.blocks(markup).map:
        case _: Block.Paragraph => t"paragraph"
        case _: Block.Code      => t"code"
        case _                  => t"other"

    . assert(_ == List(t"paragraph", t"code"))

    // A compiler run with colour colours the sample and the type it quotes; neither escape is
    // the message's.
    test(m"a one-line code sample and a type in a message keep none of the compiler's colour"):
      val markup: List[Markup] =
        List
          ( Markup.Textual(t"Found: "),
            Markup.Code
              ( delicious.Rendition.Default,
                List(Markup.Textual(t"(\u001b[32m\"alas\"\u001b[0m : String)")) ),
            Markup.Textual(t" Required: "),
            Markup.Typed
              ( Unset, Nil, delicious.Rendition.Default,
                List(Markup.Textual(t"\u001b[35mInt\u001b[0m")) ) )

      val said: Text = Notices.blocks(markup).map:
        case Block.Paragraph(content) => Inline.plain(content)
        case _                        => t""

      . join

      (said.contains(t"\u001b"), said.contains(t"\"alas\""), said.contains(t"Int"))

    . assert(_ == (false, true, true))

    // The explanation of a contextual value nobody provides, as frontier writes it under
    // `-Zsemantic-diagnostics`: a tree of marked nodes, with the text that draws it between.
    val resolution: Text =
      def node(role: Text, name: Text, more: List[(Text, Text)], body: Text): Text =
        Markup.wrap(t"node", List(t"role" -> role, t"name" -> name) + more, body)

      val found = node(t"found", t"Fairy", Nil, t" ✓ found Fairy")

      val repeat =
        node(t"requires", t"Wand", List(t"note" -> t"lost", t"repeated" -> t"true"),
            t" ✗ requires Wand (lost, as above)")

      val candidate =
        node(t"candidate", t"puck", Nil, t" ▪ candidate puck\n │  ├─$found\n │  └─$repeat")

      val propose = node(t"propose", t"oberon", Nil, t" ▸ propose oberon")

      val root =
        node(t"resolving", t"Bower", Nil, t" ■ resolving Bower\n ├─$candidate\n └─$propose")

      val tree = Markup.wrap(t"tree", List(t"omitted" -> t"2"), t"$root\n … 2 more")
      t"contextual value not found\n\n$tree\n"

    def outline(node: Block.TreeNode): Text =
      val inner: Text =
        if node.children.nil then t"" else node.children.map(outline).join(t"[", t" ", t"]")

      t"${node.label.map(_.plain).join}$inner"

    test(m"a missing given's tree in a message becomes a tree, after its headline"):
      Notices.blocks(SemanticMessage.parse(resolution).markup).map:
        case Block.Paragraph(content) => content.map(_.plain).join
        case Block.Tree(roots)        => roots.map(outline).join(t"; ")
        case _                        => t"other"

    . assert: blocks =>
        blocks == List
          ( t"contextual value not found",
            t"■ resolving Bower[▪ candidate puck[✓ found Fairy ✗ requires Wand (lost, as above)] " +
              t"▸ propose oberon … 2 more]" )

    test(m"a node of a missing given's tree is collapsible only when it has children"):
      Notices.blocks(SemanticMessage.parse(resolution).markup).bind:
        case Block.Tree(roots) =>
          roots.bind: root =>
            (root :: root.children).map { node => (node.children.nil, node.open.or(false)) }

        case _ =>
          Nil

    . assert(_ == List((false, true), (false, true), (true, false), (true, false)))

    test(m"a missing given's tree renders on the web as a tree, not as text"):
      val notice =
        anthology.Compiler.Notice
          ( anthology.Compiler.Importance.Error, t"", Markup.plain(resolution), Unset, resolution )

      val html: Text = HtmlRenderer().block(Notices.diagnostic(notice)).show
      (html.contains(t"pyro-tree"), html.contains(t"└─"), html.contains(t"├─"))

    . assert(_ == (true, false, false))

    test(m"a diagnostic holding a missing given's tree survives the wire"):
      val notice =
        anthology.Compiler.Notice
          ( anthology.Compiler.Importance.Error, t"", Markup.plain(resolution), Unset, resolution )

      val diagnostic: Block = Notices.diagnostic(notice)
      val page = Page(List(diagnostic))
      (diagnostic.in[Tel].show.read[Tel].as[Block] == diagnostic, Pages.roundTrip(page) == page)

    . assert(_ == (true, true))

    test(m"a TEL error exhibits as a diagnostic with the faulty line marked"):
      val source = t"tel 1.0\n\ncontact alice\n  phone work 123\n  phone home 456\n"
      val error = Tel.Error(Tel.Error.Reason.TooManyAtoms, Tel.Error.spanAt(4, 9, 4))

      Block.Diagnostic.of(error, t"contacts.tel", source) match
        case Block.Diagnostic(Tone.Failure, location, _, List(excerpt), _, _) =>
          excerpt match
            case Block.Code(Language.Tel, lines, List(note), start, _, _, _, _) =>
              (location.let(_.text), lines.size, note.line, note.start, note.end, start)

            case _ =>
              Unset

        case _ =>
          Unset

    . assert(_ == (t"contacts.tel:4:9", 3, 1, 8, 12, 3))

    test(m"a TEL error's diagnostic carries the error's bolt code"):
      val error = Tel.Error(Tel.Error.Reason.TooManyAtoms, Tel.Error.spanAt(4, 9, 4))
      Block.Diagnostic.of(error).code.let(_.text)

    . assert(_ == Tel.Error(Tel.Error.Reason.TooManyAtoms).bolt.text)

    test(m"a diagnostic's bolt code survives a round trip through TEL and BinTEL"):
      val diagnostic: Block =
        Block.Diagnostic
          ( Tone.Warning, Unset, List(Block.paragraph(t"stale")), code = Bolts(Bolts.notes, 1, 2) )

      val page = Page(List(diagnostic))
      (diagnostic.in[Tel].show.read[Tel].as[Block] == diagnostic, Pages.roundTrip(page) == page)

    . assert(_ == (true, true))

    test(m"Pyrocosm's errors have bolt codes, a failed ping's carrying the connection's"):
      val machine = Machine(t"x", List(t"127.0.0.1"), 1, Unset, Unset, Nil)
      val unreachable = Peer.Error.Reason.Unreachable(t"x")

      ( Notes.Error(Notes.Error.Reason.Diverged(t"origin")).bolt.text,
        Peer.Error(unreachable).bolt.text,
        Invitation.Error(Invitation.Error.Reason.Expired).bolt.text,
        Swarm.Error(machine, Swarm.Error.Reason.Connection(unreachable)).bolt.text,
        Swarm.Error(machine, Swarm.Error.Reason.Silent).bolt.text )

    . assert(_ == (t"↯/f.7.1.4", t"↯/f.8.1.3", t"↯/f.8.2.2", t"↯/f.10.1/f.8.1.3", t"↯/f.10.1.3"))

    test(m"TEL highlights a compound's keyword and its numbers"):
      TelSyntax.tokens(t"  phone work 123").map(_.accent)

    . assert: result =>
        result == List(Token.Accent.Unparsed, Token.Accent.Keyword, Token.Accent.Unparsed,
            Token.Accent.Term, Token.Accent.Unparsed, Token.Accent.Number)

    test(m"a note across lines covers the end of the first and the start of the last"):
      val note = Block.Note(0, 1, 2, Block.Note.Style.Erroneous, Nil, 2)
      (note.range(0, 3), note.range(1, 3), note.range(2, 3), note.range(3, 3))

    . assert(_ == ((1, 3), (0, 3), (0, 2), Unset))

    test(m"an excerpt keeps the context around its notes and renumbers them"):
      def line(text: Text): Block.Line = Block.Line(List(Token.plain(text)))
      val lines: List[Block.Line] = List(line(t"a"), line(t"b"), line(t"c"), line(t"d"), line(t"e"))

      val code =
        Block.Code.excerpt
          ( Language.Plain, lines, List(Block.Note(3, 0, 1, Block.Note.Style.Erroneous)) )

      (code.start, code.lines.size, code.notes.map(_.line))

    . assert(_ == (3, 3, List(1)))

    // ── Rich media ────────────────────────────────────────────────────────────────────────

    // A two-by-two raster, red over blue, built without a format: typed by its layout.
    val raster: Raster by Rgb = Raster(2, 2): (x, y) =>
      if y == 0 then Chroma(255, 0, 0) else Chroma(0, 0, 255)

    test(m"a raster exhibits as an image carried in a data: URI"):
      val exhibit: Block = raster.exhibit

      exhibit match
        case Block.Image(source, alt) =>
          source.starts(t"data:image/png;base64,") && alt == t"2×2 PNG"

        case _ =>
          false

    . assert(_ == true)

    test(m"a raster of no particular format exhibits as PNG"):
      val exhibit: Block = (raster: Raster).exhibit

      exhibit match
        case Block.Image(source, _) => source.starts(t"data:image/png;base64,")
        case _                      => false

    . assert(_ == true)

    test(m"a raster in a format exhibits in that format"):
      val exhibit: Block = raster.to[Gif].exhibit

      exhibit match
        case Block.Image(source, alt) =>
          source.starts(t"data:image/gif;base64,") && alt == t"2×2 GIF"

        case _ =>
          false

    . assert(_ == true)

    test(m"an SVG exhibits as a figure carrying its markup"):
      val exhibit: Block = Svg(10, 5).exhibit

      exhibit match
        case Block.Figure(figure) =>
          figure.svg.starts(t"<svg") && Inline.plain(figure.alt) == t"10×5 SVG"

        case _ =>
          false

    . assert(_ == true)

    // ── The terminal renderer ─────────────────────────────────────────────────────────────

    val renderer = TerminalRenderer()

    val image: Block = raster.exhibit

    test(m"a data: image draws in colour, two pixel rows to a line"):
      renderer.block(image, 40).map(_.plain)

    . assert(_ == List(t"▀▀"))

    test(m"a data: image is cropped to the width"):
      renderer.block(image, 1).map(_.plain)

    . assert(_ == List(t"▀"))

    test(m"a data: URI that is not an image falls back to its description"):
      renderer.block(Block.Image(t"data:image/png;base64,AAAA", t"broken"), 40).map(_.plain)

    . assert(_ == List(t"[broken]"))

    test(m"an image elsewhere is described with where it is"):
      renderer.block(Block.Image(t"x.png", t"an image"), 40).map(_.plain)

    . assert(_ == List(t"[an image] x.png"))

    val proseEnd: Text = t"until the line is far too long for forty columns."

    val prose: Block =
      Block.paragraph(t"The quick brown fox jumps over the lazy dog, again and again, $proseEnd")

    test(m"a paragraph wraps within the width"):
      renderer.block(prose, 40).all(_.length <= 40)

    . assert(_ == true)

    test(m"a paragraph wraps onto several lines"):
      renderer.block(prose, 40).size

    . assert(_ > 2)

    val stretched: Block =
      Block.Table
        ( List
            ( Block.Column(Inline.text(t"Name"), sizing = Block.Sizing.Stretch),
              Block.Column(Inline.text(t"Time"), Block.Alignment.End, Block.Sizing.Rigid, true) ),
          List
            ( Block.Row
                ( List
                    ( Block.Cell(Inline.text(t"parse")),
                      Block.Cell(List(Inline.Amount(0.5, t"s"))) ) ) ) )

    test(m"a table with a stretch column spans exactly the width"):
      renderer.block(stretched, 60).filter(_.plain.starts(t"┃")).map(_.length)

    . assert(_.all(_ == 60))

    test(m"a table without a stretch column fits within the width"):
      renderer.block(rich, 60).filter(_.plain.starts(t"┃")).map(_.length)

    . assert(_.all(_ <= 60))

    // ── The table cache ───────────────────────────────────────────────────────────────────

    val bigActions: List[Action] = (0 until 40).map { index => Action(t"row-$index") }.to(List)

    def bigRow(index: Int, name: Text, note: Text, time: Double): Block.Row =
      Block.Row
        ( List
            ( Block.Cell(Inline.text(name)),
              Block.Cell(Inline.text(note)),
              Block.Cell(List(Inline.Amount(time, t"s"))),
              Block.Cell(Inline.text(t"t$index")) ),
          if index%7 == 0 then Tone.Success else Unset,
          bigActions.at(index.z) )

    def bigRows(count: Int): List[Block.Row] =
      (0 until count).map: index =>
        val note =
          if index == 11
          then t"a note long enough that it must wrap onto several lines at this width"
          else t"note $index"

        bigRow(index, t"test number $index", note, index*0.25)

      . to(List)

    val bigColumns: List[Block.Column] =
      List
        ( Block.Column(Inline.text(t"Name"), sizing = Block.Sizing.Stretch),
          Block.Column(Inline.text(t"Note"), sizing = Block.Sizing.Paragraph),
          Block.Column(Inline.text(t"Time"), Block.Alignment.End, Block.Sizing.Rigid, true),
          Block.Column(Inline.text(t"Tag"), sizing = Block.Sizing.Collapsible(0.5)) )

    val big: Block.Table = Block.Table(bigColumns, bigRows(40), Inline.text(t"forty rows"))
    val bigLines: List[Teletype] = renderer.block(big, 60)

    // Teletypes compare by identity; their renderings compare by content.
    def shown(lines: List[Teletype]): List[Text] = lines.map(_.render(xtermTrueColorTermcap))

    def cacheOf(table: Block.Table, width: Int): TableCache =
      val cache = TableCache(renderer, table.columns, table.caption)
      cache.update(table.rows, width)
      cache

    test(m"a fixed column's share is a multiple of five within the table"):
      List(43, 2, 130, 45).map(HtmlRenderer.share(_))

    . assert(_ == List(45, 5, 100, 45))

    test(m"a table with a fixed column round-trips through TEL"):
      val fixed: Block =
        Block.Table
          ( List(Block.Column(Inline.text(t"Name"), sizing = Block.Sizing.Fixed(40))),
            bigRows(2),
            Unset )

      fixed.in[Tel].show.read[Tel].as[Block]

    . assert: result =>
        result ==
          Block.Table
            ( List(Block.Column(Inline.text(t"Name"), sizing = Block.Sizing.Fixed(40))),
              bigRows(2),
              Unset )

    test(m"a table cache's window is the full rendering's slice, wherever it falls"):
      val cache = cacheOf(big, 60)
      val total = bigLines.size

      List((0, 3), (2, 10), (14, 22), (total - 3, total), (0, total)).all: (from, until) =>
        shown(cache.window(from, until, Unset)) == shown(bigLines.skip(from).keep(until - from))

    . assert(_ == true)

    test(m"a table cache knows its height before rendering a row"):
      cacheOf(big, 60).height

    . assert(_ == bigLines.size)

    test(m"a repeated update renders nothing again"):
      val cache = cacheOf(big, 60)
      cache.window(0, bigLines.size, Unset)
      val before = cache.rendered
      cache.update(big.rows, 60)
      cache.window(0, bigLines.size, Unset)
      cache.rendered - before

    . assert(_ == 0)

    test(m"replacing one row renders one row, and the window still matches"):
      val cache = cacheOf(big, 60)
      cache.window(0, bigLines.size, Unset)
      val before = cache.rendered

      val rows = big.rows.indexed.map: (row, index) =>
        if index.n0 == 5 then bigRow(5, t"test number x", t"note x", 1.25) else row

      val table = big.copy(rows = rows)
      cache.update(rows, 60)
      val window = cache.window(0, bigLines.size, Unset)
      (cache.rendered - before, shown(window) == shown(renderer.block(table, 60)))

    . assert(_ == (1, true))

    test(m"a change of selection renders exactly the two rows concerned"):
      val cache = cacheOf(big, 60)
      cache.window(0, bigLines.size, bigActions.at(5.z))
      val before = cache.rendered
      val window = cache.window(0, bigLines.size, bigActions.at(7.z))
      val expected = renderer.block(big, 60, selected = bigActions.at(7.z))
      (cache.rendered - before, shown(window) == shown(expected))

    . assert(_ == (2, true))

    test(m"appending rows renders only the appended rows"):
      val cache = cacheOf(big, 60)
      cache.window(0, bigLines.size, Unset)
      val before = cache.rendered

      val appended =
        List
          ( bigRow(40, t"test number 40", t"note 40", 3.0),
            bigRow(41, t"test number 41", t"note 41", 3.25) )

      val rows = big.rows + appended
      val table = big.copy(rows = rows)
      cache.update(rows, 60)
      val all = renderer.block(table, 60)
      val window = cache.window(0, all.size, Unset)
      (cache.rendered - before, shown(window) == shown(all))

    . assert(_ == (2, true))

    test(m"a resized cache matches the rendering at the new width"):
      val cache = cacheOf(big, 60)
      cache.window(0, bigLines.size, Unset)
      cache.update(big.rows, 50)
      val all = renderer.block(big, 50)
      shown(cache.window(0, all.size, Unset)) == shown(all)

    . assert(_ == true)

    test(m"a row the layout cannot accommodate reflows the table, which still matches"):
      val cache = cacheOf(big, 60)
      cache.window(0, bigLines.size, Unset)
      val rows = big.rows + List(bigRow(40, t"test number 40", t"note 40", 123456.5))
      val table = big.copy(rows = rows)
      cache.update(rows, 60)
      val all = renderer.block(table, 60)
      (cache.reflows, shown(cache.window(0, all.size, Unset)) == shown(all))

    . assert(_ == (1, true))

    test(m"a gauge line is exactly the width"):
      renderer.block(Block.Gauge(Status.Fraction(0.3), Inline.text(t"work")), 50).at(Prim)
      . let(_.length)

    . assert(_ == 50)

    test(m"a captioned bar fills the width, however wide, with its caption at the end"):
      List(50, 160).map: (width: Int) =>
        renderer.block(Block.Gauge(Status.Fraction(0.3), Inline.text(t"work")), width).at(Prim)
        . lay(false): line =>
            line.length == width && line.plain.ends(t" work")

    . assert(_ == List(true, true))

    test(m"an icon says its description, as it cannot be drawn"):
      val icon: Inline = Inline.Icon(t"<svg/>", t"final class")
      renderer.block(Block.Paragraph(List(icon, Inline.Textual(t" name"))), 80).map(_.plain)

    . assert(_ == List(t"final class name"))

    test(m"the plain rendering carries no escape sequences"):
      renderer.plain(List(rich), 80).contains(t"")

    . assert(_ == false)

    // A run of phrasing with no space in it cannot be broken, and is emitted whole (as flame's
    // diagnostic wrapper does for an overlong word); every breakable line must fit.
    test(m"every node renders at a narrow width without overflowing"):
      renderer.blocks(List(rich), 32).map(_.plain).filter: (line: Text) =>
        line.length > 32 && line.contains(t" ")

    . assert(_ == Nil)

    test(m"a settled group renders its result paragraph"):
      val line: Block.Line = Block.Line(List(Token(t"println(1)", Token.Accent.Term)))
      val code = Block.Code(Language.Scala, List(line))
      val result = Block.Paragraph(List(Inline.Toned(Tone.Success, Inline.text(t"res1: Int = 12"))))
      val group = Block.Group(List(code, result))
      renderer.blocks(List(group), 80).map(_.plain).exists(_.contains(t"res1: Int = 12"))

    . assert(_ == true)

    test(m"settled entries precede the first animated one"):
      val code = Block.paragraph(t"x")
      val pending = Block.Group(List(code, Block.Gauge(Status.Indeterminate())))
      (Actions.settled(Sequence(code, pending, code)), Actions.settled(Sequence(code, code)))

    . assert(_ == (1, 2))

    // ── The arrangement solver ────────────────────────────────────────────────────────────

    def panel(name: Text, role: Panel.Role, priority: Panel.Priority): Panel =
      val content: Live[Sequence[Block]] = Live(Sequence(Block.paragraph(name)))
      Panel(Panel.Id(name), role, Inline.text(name), content, priority)

    val arranged: Interface =
      Interface
        ( Inline.text(t"Test"),
          List
            ( panel(t"nav", Panel.Role.Navigation, Panel.Priority.Important),
              panel(t"main", Panel.Role.Primary, Panel.Priority.Essential),
              panel(t"detail", Panel.Role.Detail, Panel.Priority.Peripheral),
              panel(t"log", Panel.Role.Log, Panel.Priority.Important) ) )

    test(m"a narrow terminal drops peripheral panels and keeps essential ones"):
      val plan = TerminalArrangement.plan(arranged, 60, 20)
      (plan.dropped.map(_.id.label), plan.centre.map(_.id.label), plan.rectoBeside)

    . assert(_ == (List(t"detail"), List(t"main"), false))

    test(m"a wide terminal shows every panel with detail beside the centre"):
      val plan = TerminalArrangement.plan(arranged, 120, 40)
      (plan.dropped, plan.recto.map(_.id.label), plan.rectoBeside)

    . assert(_ == (Nil, List(t"detail"), true))

    test(m"a very narrow terminal keeps only the essential panels"):
      TerminalArrangement.plan(arranged, 40, 12).dropped.map(_.id.label)

    . assert(_ == List(t"nav", t"detail", t"log"))

    // ── The web renderer ──────────────────────────────────────────────────────────────────

    val html = HtmlRenderer()

    test(m"every node renders as HTML"):
      html.block(rich).show.length

    . assert(_ > 0)

    test(m"a figure embeds its drawing verbatim, with its ids qualified"):
      val text = html.block(Block.Figure(figure)).show

      ( text.contains(t"<svg xmlns="),
        text.contains(t"""id="${figure.id}-series-0""""),
        text.contains(t"""url(#${figure.id}-grad)"""),
        text.contains(t"""href="#${figure.id}-series-0""""),
        text.contains(t"""<div id="${figure.id}-svg""""),
        text.contains(t"&lt;") )

    . assert(_ == (true, true, true, true, true, false))

    test(m"namespacing leaves text without ids alone"):
      Figure.namespace(t"f1", t"<g><rect width=\"2\"/></g>")

    . assert(_ == t"<g><rect width=\"2\"/></g>")

    test(m"the figures of a run of blocks are found wherever they nest"):
      Figure.of(List(rich)).map(_.id)

    . assert(_ == List(figure.id))

    test(m"replacing a part revises the figure and keeps the whole drawing"):
      val figure2 = Figure(Inline.text(t"a chart"), drawing)
      figure2.replace(t"series-0", t"<g id=\"series-0\"/>", t"<svg><g id=\"series-0\"/></svg>")
      (figure2.svg, figure2.revision())

    . assert: result =>
        result ==
          ( t"<svg><g id=\"series-0\"/></svg>",
            Figure.Revision.Replace(t"series-0", t"<g id=\"series-0\"/>") )

    test(m"a figure round-trips as TEL with its id"):
      (Block.Figure(figure): Block).in[Tel].show.read[Tel].as[Block]

    . assert(_ == Block.Figure(figure))

    test(m"an actionable row carries its action's id"):
      val row: Text = t"""<tr id="${run.id}" class="pyro-action pyro-tone-success">"""
      html.block(rich).show.contains(row)

    . assert(_ == true)

    test(m"the stylesheet carries the three modes' colours"):
      val css: Text = WebTheme.Ember.variables.show

      ( css.contains(t":root {"),
        css.contains(t"""[data-mode="light"] {"""),
        css.contains(t"""[data-mode="dark"] {"""),
        css.contains(t"--pyro-code-bg: #1b0121"),
        css.contains(t"--pyro-code-bg: #bce0dc"),
        css.contains(t"--pyro-bg: #0e1729") )

    . assert(_ == (true, true, true, true, true, true))

    test(m"inline code takes the light ground in mixed and light modes, and the block's in dark"):
      val css: Text = WebTheme.Ember.variables.show
      val dark: Text = css.cut(t"""[data-mode="dark"] {""").at(Sec).or(t"")
      (css.cut(t"--pyro-inline-bg: #bce0dc").size, dark.contains(t"--pyro-inline-bg: #000000"))

    . assert(_ == (3, true))

    test(m"a light mode's code accents keep their hue and read against the light ground"):
      val ground: Chroma = WebTheme.Ember.lightCodeBackground

      Token.Accent.values.foldLeft(true): (acc, accent) =>
        val original: Chroma = WebTheme.Ember.codeAccent(accent)
        val adapted: Chroma = WebTheme.Ember.lightCodeAccent(accent)
        acc && WebTheme.contrast(adapted, ground) >= 4.5 &&
          (WebTheme.contrast(original, ground) >= 4.5 || adapted != original)

    . assert(_ == true)

    test(m"a tone renders as its class"):
      html.phrase(List(Inline.Toned(Tone.Failure, Inline.text(t"no")))).show

    . assert(_ == t"""<span class="pyro-tone-failure">no</span>""")

    test(m"a local link is an anchor to its path and fragment, for the script to follow"):
      val destination = Inline.Destination.Local(t"/api/gossamer.Text", t"length")
      html.phrase(List(Inline.Link(destination, Inline.text(t"length")))).show

    . assert:
        _ == t"""<a href="/api/gossamer.Text#length" class="pyro-link pyro-locate">""" +
          t"""length</a>"""

    test(m"a linked token is an anchor carrying its accent"):
      html.tokens(List(textToken)).show

    . assert:
        _ == t"""<a href="/api/gossamer.Text" class="pyro-accent-typal pyro-locate">""" +
          t"""Text</a>"""

    // `com.example.Foo` as a qualified name, each segment linked, and a trailing space.
    def segment(text: Text, accent: Token.Accent, path: Text, chained: Boolean): Token =
      Token(text, accent, Unset, Inline.Destination.Local(path), chained)

    val dot: Token = Token(t".", Token.Accent.Symbol, Unset, Unset, true)

    val qualifiedName: List[Token] =
      List
        ( segment(t"com", Token.Accent.Term, t"/api/com", false),
          dot,
          segment(t"example", Token.Accent.Term, t"/api/com.example", true),
          dot,
          segment(t"Foo", Token.Accent.Typal, t"/api/com.example.Foo", true),
          Token.plain(t" ") )

    def link(path: Text, accent: Text, text: Text): Text =
      t"""<a href="$path" class="pyro-accent-$accent pyro-locate">$text</a>"""

    val span: Text = t"""<span class="pyro-qualified">"""
    val symbol: Text = t"""<span class="pyro-accent-symbol">.</span>"""
    val space: Text = t"""<span class="pyro-accent-unparsed"> </span>"""

    test(m"a qualified name nests each segment's prefix around it, as Amok's pages did"):
      html.tokens(qualifiedName).show

    . assert:
        _ == span + span + span + link(t"/api/com", t"term", t"com") + t"</span>" + symbol +
          link(t"/api/com.example", t"term", t"example") + t"</span>" + symbol +
          link(t"/api/com.example.Foo", t"typal", t"Foo") + t"</span>" + space

    test(m"a linked token which no other continues is not wrapped"):
      html.tokens(qualifiedName.keep(1) + qualifiedName.skip(5)).show

    . assert(_ == link(t"/api/com", t"term", t"com") + space)

    test(m"a qualified name is nested in a line of code too"):
      val line: Text = html.codeLine(Block.Line(qualifiedName), Nil, true).show
      val opening: Text = t"""<span class="pyro-line">""" + span + span + span
      line.contains(opening + link(t"/api/com", t"term", t"com"))

    . assert(_ == true)

    test(m"a chained token round-trips through TEL and BinTEL"):
      val code: Block = Block.Code(Language.Scala, List(Block.Line(qualifiedName)))
      val page: Page = Page(List(code))
      (code.in[Tel].show.read[Tel].as[Block] == code, Pages.roundTrip(page) == page)

    . assert(_ == (true, true))

    val imported: Purview = Purview(List(Purview.Entry(t"/api/com.example", t"com.example")))

    // What remains of the name hints at the whole of it.
    val elided: List[Token] =
      List
        ( segment(t"Foo", Token.Accent.Typal, t"/api/com.example.Foo", false)
          . copy(hint = t"com.example.Foo"),
          Token.plain(t" ") )

    test(m"an empty purview elides nothing"):
      Purview().elide(qualifiedName)

    . assert(_ == qualifiedName)

    test(m"an imported package's prefix is elided, and what remains begins a run"):
      imported.elide(qualifiedName)

    . assert(_ == elided)

    test(m"the longest imported prefix is elided"):
      val entries: List[Purview.Entry] =
        List(Purview.Entry(t"/api/com", t"com"), Purview.Entry(t"/api/com.example", t"com.example"))

      Purview(entries).elide(qualifiedName)

    . assert(_ == elided)

    test(m"an imported name which ends a run is not elided"):
      Purview(List(Purview.Entry(t"/api/com.example.Foo", t"Foo"))).elide(qualifiedName)

    . assert(_ == qualifiedName)

    test(m"a run without links is as it was"):
      imported.elide(List(Token.plain(t"com"), dot, Token.plain(t"example")))

    . assert(_ == List(Token.plain(t"com"), dot, Token.plain(t"example")))

    test(m"a purview is toggled by path"):
      val once: Purview =
        Purview()
        . toggleImport(Purview.Entry(t"/api/com", t"com"))
        . toggleBookmark(Purview.Entry(t"/api/com.example.Foo", t"Foo"))

      val twice: Purview = once.toggleImport(Purview.Entry(t"/api/com", t"com (again)"))

      ( once.imported(t"/api/com"),
        once.bookmarked(t"/api/com.example.Foo"),
        twice.imported(t"/api/com"),
        twice.bookmarks.size )

    . assert(_ == (true, true, false, 1))

    test(m"the web renders a qualified name short under a purview which imports its package"):
      HtmlRenderer(imported).tokens(qualifiedName).show

    . assert: html =>
        val anchor: Text =
          t"""<a href="/api/com.example.Foo" class="pyro-accent-typal pyro-locate" """ +
            t"""title="com.example.Foo">Foo</a>"""

        html == anchor + space

    test(m"an import toggle is a button carrying its path and label, active when imported"):
      val toggle: Inline = Inline.Import(t"/api/com.example", t"com.example")
      HtmlRenderer(imported).phrase(List(toggle)).show

    . assert: html =>
        List
          ( t"""class="pyro-import pyro-active"""",
            t"""data-path="/api/com.example"""",
            t"""data-label="com.example"""",
            t"""title="Remove the import of com.example.*"""",
            t"""></button>""" )

        . all(html.contains(_))

    test(m"a bookmark button shows its mark alone, not the label it carries"):
      html.phrase(List(Inline.Bookmark(t"/api/com.example.Foo", t"Foo"))).show

    . assert: html =>
        List
          ( t"""class="pyro-bookmark"""",
            t"""data-label="Foo"""",
            t"""title="Bookmark Foo"""",
            t"""M6 3h12v18l-6-5-6 5z""" )

        . all(html.contains(_)) && !html.contains(t">Foo<")

    test(m"the purview panel links its entries under the prefix, and its buttons carry them bare"):
      val purview: Purview = imported.toggleBookmark(Purview.Entry(t"/api/com.example.Foo", t"Foo"))
      HtmlRenderer(purview, t"/fuel").purviewPanel.show

    . assert: html =>
        List
          ( t"""<a href="/fuel/api/com.example" """,
            t"""<a href="/fuel/api/com.example.Foo" """,
            t"""data-path="/api/com.example"""",
            t"""data-path="/api/com.example.Foo"""" )

        . all(html.contains(_)) && !html.contains(t"""href="/api/""")

    test(m"a fixed table's note stands in its last column, the others empty"):
      val columns: List[Block.Column] =
        List
          ( Block.Column(Inline.text(t"a"), sizing = Block.Sizing.Fixed(40)),
            Block.Column(Inline.text(t"b"), sizing = Block.Sizing.Fixed(60)) )

      val cells: List[Block.Cell] = List(Block.Cell(Inline.text(t"x")))
      val row: Block.Row = Block.Row(cells, note = Inline.text(t"one"))
      html.block(Block.Table(columns, List(row), Unset)).show

    . assert: html =>
        html.contains(t"""<td class="pyro-share-40"></td><td class="pyro-share-60">one</td>""")

    test(m"a drawing keeps the parts its purview says to, without their groups"):
      val svg: Text =
        t"""<svg><g data-not-imported="/a"><text>a.B</text></g><g data-imported="/a">""" +
          t"""<text>B</text></g><g><path/></g></svg>"""

      val entry: Purview.Entry = Purview.Entry(t"/a", t"a")
      (Purview().drawing(svg), Purview(List(entry)).drawing(svg))

    . assert: (outside, within) =>
        outside == t"<svg><text>a.B</text><g><path/></g></svg>" &&
          within == t"<svg><text>B</text><g><path/></g></svg>"

    test(m"the purview cookie round-trips, among other cookies, and garbage reads as none"):
      val purview: Purview = imported.toggleBookmark(Purview.Entry(t"/api/com.example.Foo", t"Foo"))
      val cookie = WebFrontend.cookie(purview)
      val header: Text = t"other=1; ${WebFrontend.cookieName}=$cookie; last=2"

      ( WebFrontend.purview(header) == purview,
        WebFrontend.purview(t"${WebFrontend.cookieName}=%7Bnot-json"),
        WebFrontend.purview(t"other=1") )

    . assert(_ == (true, Unset, Unset))

    test(m"a cookie entry whose path is not a page of the application is dropped"):
      val forged: Purview =
        Purview
          ( List(Purview.Entry(t"javascript:alert(1)", t"x"), Purview.Entry(t"/api/com", t"com")) )

      WebFrontend.purview(t"${WebFrontend.cookieName}=${WebFrontend.cookie(forged)}")

    . assert(_ == Purview(List(Purview.Entry(t"/api/com", t"com"))))

    val twoLeaves: List[Block.Leaf] =
      List
        ( Block.Leaf(List(Block.Heading(1, Inline.text(t"Effects")), Block.paragraph(t"so"))),
          Block.Leaf(List(animatedBlock)) )

    val deckOfTwo: Block = Block.Deck(twoLeaves)

    test(m"a deck shows its first slide, its others hidden, with a counter"):
      val shown: Text = html.block(deckOfTwo).show
      val first: Text = t"""<section class="pyro-leaf pyro-current"><h1>Effects</h1>"""

      ( shown.starts(t"""<div class="pyro-deck" tabindex="0">""" + first),
        shown.contains(t"""<section class="pyro-leaf"><div class="pyro-animated""""),
        shown.contains(t"""<span class="pyro-deck-counter">1 / 2</span>""") )

    . assert(_ == (true, true, true))

    test(m"a deck with a schedule carries it, as JSON, for the script to conduct it to"):
      val scheduled: Block = Block.Deck(twoLeaves, List(4.0, 8.0, 12.5))
      val shown: Text = html.block(scheduled).show
      val plain: Text = html.block(deckOfTwo).show

      ( shown.starts(t"""<div class="pyro-deck" tabindex="0" data-schedule="[4.0,8.0,12.5]">"""),
        plain.contains(t"data-schedule") )

    . assert(_ == (true, false))

    test(m"a staged interface's page is its primary panel's content alone"):
      val slides: Live[Sequence[Block]] = Live(Sequence(deckOfTwo))
      val priority: Panel.Priority = Panel.Priority.Essential
      val panel: Panel = Panel(Panel.Id(t"slides"), Panel.Role.Primary, Unset, slides, priority)

      val stageHints: Hints = Hints(hints.web.Stage)
      val staged: Interface = Interface(Inline.text(t"Talk"), List(panel), hints = stageHints)
      val framed: Interface = Interface(Inline.text(t"Talk"), List(panel))
      val page: Text = PyrocosmPage(staged, HtmlRenderer(), WebTheme.default).markup.show
      val usual: Text = PyrocosmPage(framed, HtmlRenderer(), WebTheme.default).markup.show

      val stage: Text = t"""class="pyro-stage"><div class="pyro-stage-content">"""

      ( page.contains(stage + t"""<div id="pyro-panel-slides-content""""),
        page.contains(t"pyro-masthead") || page.contains(t"pyro-menubar"),
        usual.contains(t"pyro-masthead") )

    . assert(_ == (true, false, true))

    test(m"the stylesheet sets a deck on a stage as a 16:9 canvas sized to the window"):
      val canvas: Text = t"--pyro-canvas: min(100vw, calc(100vh * var(--pyro-aspect, 1.7777777778)))"
      WebStyles.css(WebTheme.default).show.contains(canvas)

    . assert(_ == true)

    test(m"a deck round-trips through TEL and BinTEL"):
      val page: Page = Page(List(deckOfTwo))
      (deckOfTwo.in[Tel].show.read[Tel].as[Block] == deckOfTwo, Pages.roundTrip(page) == page)

    . assert(_ == (true, true))

    test(m"a heading with an id is an anchor target"):
      html.block(Block.Heading(3, Inline.text(t"Members"), t"members")).show

    . assert(_ == t"""<h3 id="members">Members</h3>""")

    test(m"a row with an id and no action is an anchor target"):
      html.block(rich).show.contains(t"""<tr id="length">""")

    . assert(_ == true)

    test(m"a row's note is a row beneath it, one cell across the columns"):
      val columns: List[Block.Column] =
        List(Block.Column(Inline.text(t"a")), Block.Column(Inline.text(t"b")))

      val row: Block.Row =
        Block.Row(List(Block.Cell(Inline.text(t"1"))), note = Inline.text(t"one"))

      html.block(Block.Table(columns, List(row))).show

    . assert: html =>
        html.contains(t"""<tr class="pyro-noted">""") &&
          html.contains(t"""<tr class="pyro-note-row"><td colspan="2">one</td></tr>""")

    test(m"an item with a destination leads from its paragraph"):
      val two = Inline.Destination.Local(t"/two")
      val item = Block.Item(List(Block.paragraph(t"two")), Unset, two)
      html.block(Block.Listing(false, List(item))).show

    . assert:
        _ == t"""<ul class="pyro-listing"><li class="pyro-lead"><p>""" +
          t"""<a href="/two" class="pyro-link pyro-locate">two</a></p></li></ul>"""

    test(m"a tree node with a destination links its label"):
      val leaf =
        Block.TreeNode(Inline.text(t"leaf"), destination = Inline.Destination.Local(t"/leaf"))

      val anchor: Text = t"""<a href="/leaf" class="pyro-link pyro-locate">leaf</a>"""
      html.block(Block.Tree(List(leaf))).show.contains(anchor)

    . assert(_ == true)

    test(m"a numbered code block renders its numbers apart from the code"):
      html.block(Block.Code(Language.Plain, List(Block.Line(List(Token.plain(t"a")))), Nil, 7)).show

    . assert(_.contains(t"""<span class="pyro-lineno">7</span>"""))

    test(m"an error without a width has its caption beneath its line, and no pointer"):
      val note = Block.Note(0, 3, 3, Block.Note.Style.Erroneous, Inline.text(t"here"))
      val line: Block.Line = Block.Line(List(Token.plain(t"abcd")))
      html.block(Block.Code(Language.Plain, List(line), List(note))).show

    . assert: html =>
        !html.contains(t"╱╲") &&
          html.contains(t"""<span class="pyro-marker-caption">here</span>""")

    test(m"a diagnostic's span has its caption at the line's indentation, with no marks"):
      val note = Block.Note(0, 6, 7, Block.Note.Style.Erroneous, Inline.text(t"here"))
      val line: Block.Line = Block.Line(List(Token.plain(t"  abc def")))
      html.block(Block.Code(Language.Plain, List(line), List(note))).show

    . assert: html =>
        html.contains(t"""pyro-marker-erroneous">  <span class="pyro-marker-caption">here""") &&
          !html.contains(t"pyro-marks")

    test(m"a highlight keeps its marks and its caption beneath its span"):
      val note = Block.Note(0, 2, 3, Block.Note.Style.Highlight, Inline.text(t"here"))
      val line: Block.Line = Block.Line(List(Token.plain(t"abcd")))
      html.block(Block.Code(Language.Plain, List(line), List(note))).show

    . assert(_.contains(t"""  <span class="pyro-marks">‾</span> here"""))

    test(m"a diagnostic renders as an article in its tone"):
      val location = Block.Location(t"Foo.scala", 2)
      html.block(Block.Diagnostic(Tone.Warning, location, List(Block.paragraph(t"unused")))).show

    . assert(_.contains(t"""<article class="pyro-diagnostic pyro-tone-warning">"""))

    test(m"a diagnostic's bolt code renders in its header"):
      val diagnostic =
        Block.Diagnostic
          ( Tone.Warning, Unset, List(Block.paragraph(t"unused")), code = Bolts(Bolts.notes, 1, 2) )

      html.block(diagnostic).show

    . assert(_.contains(t"""<code class="pyro-code">↯/f.7.1.2</code>"""))

    test(m"a keystroke renders as a kbd element"):
      html.phrase(List(Inline.Keystroke(Keypress.Ctrl('C')))).show

    . assert(_.starts(t"<kbd"))

    test(m"the web arrangement maps every role"):
      val plan = WebArrangement.plan(arranged)

      ( plan.navigation.map(_.id.label),
        plan.primary.map(_.id.label),
        plan.detail.map(_.id.label),
        plan.log.map(_.id.label) )

    . assert(_ == (List(t"nav"), List(t"main"), List(t"detail"), List(t"log")))

    // With a presence of its own: the shared one may hold nodes another suite's swarm started.
    val page = PyrocosmPage(arranged, html, WebTheme.default, Unset, Presence()).markup.show

    test(m"the page has a content element for each panel"):
      arranged.panels.map: (panel: Panel) =>
        page.contains(t"""id="${HtmlRenderer.panelId(panel)}-content"""")

    . assert(_.all(_ == true))

    test(m"the page loads the generic script"):
      page.contains(t"""<script src="/pyrocosm.js" defer""")

    . assert(_ == true)

    test(m"the page is responsive and preconnects to the fonts' origins"):
      val viewport: Text =
        t"""<meta name="viewport" content="width=device-width, initial-scale=1">"""

      val googleapis: Text = t"""<link rel="preconnect" href="https://fonts.googleapis.com">"""

      val gstatic: Text =
        t"""<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin="anonymous">"""

      val propensive: Text =
        t"""<link rel="preconnect" href="https://propensive.dev" crossorigin="anonymous">"""

      ( page.contains(viewport),
        page.contains(googleapis),
        page.contains(gstatic),
        page.contains(propensive) )

    . assert(_ == (true, true, true, true))

    test(m"a menu bar with the wordmark and the configuration link precedes the masthead"):
      val nav = page.s.indexOf("<nav class=\"graffiti-top-menu pyro-menubar\">")
      val config: Text = t"""<a href="/config" class="pyro-menubar-link">Configuration</a>"""
      val wordmark: Text = t"""<a href="/" class="pyro-wordmark">Pyrocosm</a>"""
      (nav >= 0, nav < page.s.indexOf("<header"), page.contains(config), page.contains(wordmark))

    . assert(_ == (true, true, true, true))

    test(m"the mode button ends the menu bar, with an icon for each mode"):
      val button = page.s.indexOf("<button id=\"pyro-mode\"")

      val icons: List[Boolean] =
        List("dark", "light", "mixed").map: mode =>
          page.s.indexOf(s"pyro-mode-icon pyro-mode-$mode") > button

      (button > page.s.indexOf("pyro-menubar-link"), button < page.s.indexOf("<header"), icons)

    . assert(_ == (true, true, List(true, true, true)))

    // A suite of its own, as each is a method of its own, and `run` is as large as one may be.
    suite(m"Thirteen languages"):
      test(m"a page whose matter is in one language still offers Pyrocosm's own languages"):
        val select: Int = page.s.indexOf("<select id=\"pyro-language\"")

        ( select > page.s.indexOf("pyro-menubar-link"), page.contains(t">ko</option>"),
          Tongue.chrome.all { code => page.contains(t"""value="$code"""") },
          page.s.indexOf("selected") > page.s.indexOf("value=\"en\"") )

      . assert(_ == (true, true, true, true))

      test(m"the languages offered are the matter's, then Pyrocosm's own which are not among them"):
        ( Tongue.offered(List(t"en", t"pt-BR", t"nl")).keep(5),
          Tongue.offered(List(t"en", t"pt-BR", t"nl")).has(t"pt"),
          Tongue.offered(Nil) == Tongue.chrome )

      . assert(_ == (List(t"en", t"pt-BR", t"nl", t"fr", t"de"), false, true))

      test(m"the language chosen is the matter's, or the reader's where the matter has none of it"):
        ( Tongue.current(List(t"en", t"fr-CA"), t"fr-CA", t"fr"),
          Tongue.current(List(t"en", t"fr"), t"en", t"ja"),
          Tongue.current(List(t"nl", t"en"), t"nl", t"en"), Tongue.current(Nil, Unset, t"ko") )

      . assert(_ == (t"fr-CA", t"ja", t"nl", t"ko"))

      test(m"a page whose matter is in several languages offers them, the one shown chosen"):
        val several: Interface =
          Interface
            ( Inline.text(t"Docs"), Nil, language = t"fr-CA",
              languages = List(t"en", t"fr", t"fr-CA", t"de") )

        val german: HtmlRenderer = HtmlRenderer(locale = Audience(List(t"de")).locale())
        val shown: Text = PyrocosmPage(several, german, WebTheme.default).markup.show
        val select: Int = shown.s.indexOf("<select id=\"pyro-language\"")

        ( select > shown.s.indexOf("pyro-menubar-link"),
          select < shown.s.indexOf("id=\"pyro-mode\""),
          shown.contains(t">en</option>"), shown.contains(t">fr-CA</option>"),
          shown.contains(t">de</option>"), shown.contains(t"""lang="fr-CA""""),
          shown.s.indexOf("selected") > shown.s.indexOf("value=\"fr-CA\"") )

      . assert(_ == (true, true, true, true, true, true, true))

      test(m"the page's own words are in the reader's language, and the script's are carried"):
        val french: HtmlRenderer = HtmlRenderer(locale = Audience(List(t"fr-CH")).locale())
        val reading: Interface = Interface(Inline.text(t"Docs"), Nil, purview = Purview())
        val shown: Text = PyrocosmPage(reading, french, WebTheme.default).markup.show

        ( shown.contains(t"Signets"), shown.contains(t"""lang="fr""""),
          shown.contains(t"""<meta name="pyro-phrases""""), shown.contains(t"reconnexion"),
          page.contains(t">Configuration</a>") )

      . assert(_ == (true, true, true, true, true))

      test(m"a browser's languages are read most wanted first, without what it refuses"):
        ( Tongue.accepted(t"fr-CH, fr;q=0.9, en;q=0.8, *;q=0.5"),
          Tongue.accepted(t"en;q=0.5, de, es;q=0"), Tongue.accepted(t"?!") )

      . assert(_ == (List(t"fr-CH", t"fr", t"en"), List(t"de", t"en"), Nil))

      test(m"a reader's choice is kept in a cookie among others"):
        (Tongue.kept(t"a=b; pyro-language=fr-CA; c=d"), Tongue.kept(t"pyro-language=<script>"))

      . assert(_ == (t"fr-CA", Unset))

      test(m"a reader is given their language, a variant of it, or what the matter is written in"):
        ( Audience(List(t"fr-CA")).language(List(t"en", t"fr")),
          Audience(List(t"fr")).language(List(t"en", t"fr-CA")),
          Audience(List(t"es", t"de")).language(List(t"en", t"de")),
          Audience(List(t"es")).language(List(t"en", t"fr")), Audience().language(Nil) )

      . assert(_ == (t"fr", t"fr-CA", t"de", t"en", Unset))

      test(m"Pyrocosm's words follow the matter's language where the reader would have it"):
        ( Tongue.code(Audience(List(t"de", t"fr")).locale(t"fr-CA")),
          Tongue.code(Audience(List(t"de")).locale(t"fr-CA")),
          Tongue.code(Audience(List(t"nl", t"de-AT")).locale(t"sv")),
          Tongue.code(Audience(List(t"nl")).locale(t"fr")),
          Tongue.code(Audience(List(t"nl")).locale()) )

      . assert(_ == (t"fr", t"de", t"de", t"fr", t"en"))

      test(m"Pyrocosm has words in each of its languages, and in a region's as its language's"):
        ( Tongue.chrome.map { code => Tongue.code(Audience(List(code)).locale()) },
          List(t"pt-BR", t"es-MX", t"zh-CN", t"ja-JP", t"ru-RU", t"ko-KR", t"tr-TR").map: code =>
            Tongue.code(Audience(List(code)).locale()) )

      . assert:
          _ ==
            ( List
                ( t"en", t"fr", t"de", t"es", t"it", t"pt", t"pl", t"ru", t"zh", t"ja", t"tr", t"id",
                  t"ko" ),
              List(t"pt", t"es", t"zh", t"ja", t"ru", t"ko", t"tr") )

      test(m"a page is in Japanese or Russian for a reader of either, its script's words too"):
        val reading: Interface = Interface(Inline.text(t"Docs"), Nil, purview = Purview())

        List(t"ja", t"ru").map: code =>
          val renderer: HtmlRenderer = HtmlRenderer(locale = Audience(List(code)).locale())
          val shown: Text = PyrocosmPage(reading, renderer, WebTheme.default).markup.show

          ( shown.contains(t"ブックマーク"), shown.contains(t"再接続中"), shown.contains(t"Закладки"),
            shown.contains(t"переподключение"), shown.contains(t"""lang="$code"""") )

      . assert(_ == List((true, true, false, false, true), (false, false, true, true, true)))

      test(m"a phrase which names something names it in every language"):
        Tongue.chrome.map: code =>
          given Locale[Tongue.Chrome] = Tongue.locale(List(code))

          List
            ( Phrases.addImport(t"a.b")(), Phrases.removeImport(t"a.b")(),
              Phrases.addBookmark(t"a.b")(), Phrases.removeBookmark(t"a.b")(),
              Phrases.remove(t"a.b")(), Phrases.on(t"a.b")() )

          . all(_.contains(t"a.b"))

      . assert(_ == List.fill(13)(true))

      test(m"a page is in Turkish, Indonesian or Korean for a reader of each"):
        val reading: Interface = Interface(Inline.text(t"Docs"), Nil, purview = Purview())

        List(t"tr", t"id", t"ko").map: code =>
          val renderer: HtmlRenderer = HtmlRenderer(locale = Audience(List(code)).locale())
          val shown: Text = PyrocosmPage(reading, renderer, WebTheme.default).markup.show

          ( shown.contains(t"Yer imleri"), shown.contains(t"Markah"), shown.contains(t"북마크"),
            shown.contains(t"""lang="$code"""") )

      . assert:
          _ == List((true, false, false, true), (false, true, false, true), (false, false, true, true))

    test(m"a language is named by its two letters, or in full where two share them"):
      ( Tongue.labels(List(t"en-US", t"fr", t"fr-CA")), Tongue.valid(t"pt-BR"),
        Tongue.valid(t"french") )

    . assert(_ == (List((t"en-US", t"en"), (t"fr", t"fr"), (t"fr-CA", t"fr-CA")), true, false))

    test(m"the masthead precedes the main matter, outside it"):
      val header = page.s.indexOf("<header")
      val main = page.s.indexOf("<main")
      val headerEnd = page.s.indexOf("</header>")
      (header >= 0, header < main, headerEnd < main)

    . assert(_ == (true, true, true))

    test(m"a page with navigation and detail has both side columns, and says so"):
      ( page.contains(t"""<aside class="graffiti-verso">"""),
        page.contains(t"""<aside class="graffiti-recto">"""),
        page.contains(t"""<body dir="ltr" lang="en" class="pyro-has-verso pyro-has-recto">""") )

    . assert(_ == (true, true, true))

    test(m"an interface without global controls has no toolbar"):
      page.contains(t"pyro-toolbar")

    . assert(_ == false)

    val primaryOnly: Panel =
      Panel
        ( Panel.Id(t"main"),
          Panel.Role.Primary,
          Unset,
          Live(Sequence()),
          Panel.Priority.Essential )

    test(m"an interface read under a purview has a recto column listing it; one without, neither"):
      val reading: Interface =
        Interface(Inline.text(t"Docs"), List(primaryOnly), purview = Purview())

      val under: Text = PyrocosmPage(reading, html, WebTheme.default, Unset, Presence()).markup.show
      val plain: Interface = Interface(Inline.text(t"Docs"), List(primaryOnly))
      val without: Text = PyrocosmPage(plain, html, WebTheme.default, Unset, Presence()).markup.show
      val purview: Text = t"""<section id="pyro-purview" class="pyro-panel pyro-purview">"""

      ( under.contains(t"""<body dir="ltr" lang="en" class="pyro-has-recto">"""),
        under.contains(purview),
        without.contains(t"pyro-has-recto"),
        without.contains(t"pyro-purview") )

    . assert(_ == (true, true, false, false))

    test(m"a masthead without other nodes' activities holds their empty holder, before the matter"):
      val own = page.s.indexOf("<div id=\"pyro-activities\" class=\"pyro-activities\"></div>")

      val holder: String =
        "<div id=\"pyro-activities-remote\" class=\"pyro-activities pyro-activities-remote\"></div>"

      val remote = page.s.indexOf(holder)
      (own >= 0, remote > own, remote < page.s.indexOf("<main"))

    . assert(_ == (true, true, true))

    test(m"the menu bar holds the running tools' holder between the wordmark and the config link"):
      val wordmark = page.s.indexOf("pyro-wordmark")
      val toolsHolder: String = "<div id=\"pyro-menubar-tools\" class=\"pyro-menubar-tools\"></div>"
      val tools = page.s.indexOf(toolsHolder)
      (tools > wordmark, tools < page.s.indexOf("pyro-menubar-link"))

    . assert(_ == (true, true))

    val opener = Action(t"run-a")

    val fume: Origin =
      Origin(t"fume-abcdef12-1", t"fume", t"linux-box", t"http://linux-box:8090/", false, false)

    val here: Origin =
      Origin(t"gallery-abcdef12-2", t"gallery", t"this-box", t"http://localhost:8081/", true, true)

    val fury: Origin = Origin(t"fury-abcdef12-3", t"fury", t"linux-box", Unset, false, false)

    val presence: Presence =
      val presence = Presence()
      val destination = Inline.Destination.External(t"http://linux-box:8090/open?activity=r1")
      val state = List(Inline.Toned(Tone.Success, Inline.text(t"green so far")))
      val alpha = Activity(t"r1", Inline.text(t"alpha"), Status.Fraction(0.25), destination, state)

      val internal = Inline.Destination.Internal(opener)
      val build = Activity(t"b1", Inline.text(t"build"), Status.Indeterminate(), internal)

      presence.remote() = Sequence((fume, alpha), (fury, build))
      presence.peers() = Sequence(fume, fury, here)
      presence

    val withPresence = PyrocosmPage(arranged, html, WebTheme.default, Unset, presence).markup.show

    test(m"another node's activity is a card labelled with its origin, linking to its view there"):
      val card: Text =
        t"""<a href="http://linux-box:8090/open?activity=r1" """ +
          t"""id="pyro-activity-fume-abcdef12-1-r1" class="pyro-activity pyro-activity-remote">"""

      val state: Text =
        t"""<div class="pyro-activity-state">""" +
          t"""<span class="pyro-tone-success">green so far</span></div>"""

      ( withPresence.contains(card),
        withPresence.contains(t"""<div class="pyro-activity-origin">fume · linux-box</div>"""),
        withPresence.contains(state) )

    . assert(_ == (true, true, true))

    test(m"another node's internal destination is no link, and never an action of this page"):
      val card = withPresence.s.indexOf("id=\"pyro-activity-fury-abcdef12-3-b1\"")

      ( card >= 0,
        withPresence.s.substring(card - 5, card).nn.trim.nn.endsWith("<div"),
        withPresence.contains(t"""data-action="${opener.id}"""") )

    . assert(_ == (true, true, false))

    test(m"running tools are linked: the local by localhost, the current marked, the webless not"):
      val remote: Text =
        t"""<a href="http://linux-box:8090/" class="pyro-menubar-tool" data-local="false">""" +
          t"""fume · linux-box</a>"""

      val current: Text =
        t"""<a href="http://localhost:8081/" class="pyro-menubar-tool pyro-menubar-current" """ +
          t"""data-local="true">gallery</a>"""

      val unlinked: Text =
        t"""<span class="pyro-menubar-tool pyro-menubar-unlinked">fury · linux-box</span>"""

      ( withPresence.contains(remote),
        withPresence.contains(current),
        withPresence.contains(unlinked) )

    . assert(_ == (true, true, true))

    test(m"a presence follows the activities of every interface attached to it, until detached"):
      val presence = Presence()
      val first = Interface(Inline.text(t"one"), Nil)
      val second = Interface(Inline.text(t"two"), Nil)
      presence.attach(first)
      presence.attach(second)
      first.activities() = Sequence(Activity(t"a", Inline.text(t"a"), Status.Indeterminate()))
      second.activities() = Sequence(Activity(t"b", Inline.text(t"b"), Status.Indeterminate()))
      val both = presence.local().map(_.id)
      presence.detach(first)
      (both.stdlib.map(_.s).sorted, presence.local().map(_.id))

    . assert(_ == (scala.Vector("a", "b"), Sequence(t"b")))

    test(m"unbinding one wake leaves the others bound"):
      val live = Live(0)
      var first = 0
      var second = 0
      val wakeFirst = () => first += 1
      val wakeSecond = () => second += 1
      live.bindWake(wakeFirst)
      live.bindWake(wakeSecond)
      live() = 1
      live.unbindWake(wakeFirst)
      live() = 2
      (first, second)

    . assert(_ == (1, 2))

    test(m"a link from another tool's card finds the activity's own action, and nothing else"):
      val internal = Inline.Destination.Internal(opener)
      val external = Inline.Destination.External(t"http://elsewhere/")

      val activities =
        Sequence
          ( Activity(t"r1", Inline.text(t"r1"), Status.Indeterminate(), internal),
            Activity(t"r2", Inline.text(t"r2"), Status.Indeterminate(), external) )

      ( WebFrontend.locate(activities, t"r1"),
        WebFrontend.locate(activities, t"r2"),
        WebFrontend.locate(activities, t"r3") )

    . assert(_ == (opener, Unset, Unset))

    test(m"a masthead without activities still holds their empty holder, before the main matter"):
      val holder = page.s.indexOf("<div id=\"pyro-activities\" class=\"pyro-activities\"></div>")
      (holder >= 0, holder < page.s.indexOf("<main"))

    . assert(_ == (true, true))

    val open = Action(t"run-a")

    val active: Interface =
      val interface = Interface(Inline.text(t"Test"), arranged.panels)
      val state = List(Inline.Toned(Tone.Success, Inline.text(t"green so far")))
      val internal = Inline.Destination.Internal(open)
      val external = Inline.Destination.External(t"https://example.com/b")

      interface.activities() =
        Sequence
          ( Activity(t"a", Inline.text(t"alpha"), Status.Fraction(0.25), internal, state),
            Activity(t"b", Inline.text(t"beta"), Status.Reckoning(3, 10), external),
            Activity(t"c", Inline.text(t"gamma"), Status.Indeterminate()) )

      interface

    val activePage = PyrocosmPage(active, html, WebTheme.default).markup.show

    test(m"an activity with an action is a card which presses it, under an id of its own"):
      val card: Text =
        t"""<a href="#" id="pyro-activity-a" class="pyro-activity pyro-action" """ +
          t"""data-action="${open.id}">"""

      val state: Text =
        t"""<div class="pyro-activity-state">""" +
          t"""<span class="pyro-tone-success">green so far</span></div>"""

      ( activePage.contains(card),
        activePage.contains(t"""<div class="pyro-activity-title">alpha</div>"""),
        activePage.contains(t"""<progress class="pyro-progress" value="250" max="1000">"""),
        activePage.contains(state) )

    . assert(_ == (true, true, true, true))

    test(m"an activity with a URL is a plain link, and one without a destination is no link"):
      val link: Text =
        t"""<a href="https://example.com/b" id="pyro-activity-b" class="pyro-activity">"""

      ( activePage.contains(link),
        activePage.contains(t"""<div id="pyro-activity-c" class="pyro-activity">""") )

    . assert(_ == (true, true))

    test(m"the activities' cards are rendered as one fragment, which a patch replaces"):
      val fragment = html.activities(active.activities()).show

      ( fragment.starts(t"""<a href="#" id="pyro-activity-a""""),
        fragment.contains(t"""id="pyro-activity-b""""),
        fragment.ends(t"</div>") )

    . assert(_ == (true, true, true))

    test(m"global controls are a toolbar of commands in the masthead"):
      val append = Action(t"append")
      val button = Control.Button(Inline.text(t"Append"), append)
      val controlled = Interface(Inline.text(t"Test"), arranged.panels, List(button))
      val markup = PyrocosmPage(controlled, html, WebTheme.default).markup.show
      val toolbar = markup.s.indexOf("<menu class=\"pyro-toolbar\">")

      val control: Text =
        t"""<li class="pyro-control"><button id="${append.id}" class="pyro-button">""" +
          t"""Append</button></li>"""

      (toolbar >= 0, toolbar < markup.s.indexOf("<main"), markup.contains(control))

    . assert(_ == (true, true, true))

    val prompt =
      Control.Field
        ( Input(t"repl"), Control.Field.Kind.Code(Language.Scala), placeholder = t"scala>" )

    val repl: Interface =
      Interface
        ( Inline.text(t"REPL"),
          List
            ( Panel(Panel.Id(t"transcript"), Panel.Role.Transcript, Unset, Live(Sequence())),
              Panel
                ( Panel.Id(t"prompt"),
                  Panel.Role.Prompt,
                  Unset,
                  Live(Sequence()),
                  controls = List(prompt) ) ) )

    test(m"a transcript is main content in both arrangements"):
      ( WebArrangement.plan(repl).primary.map(_.id.label),
        TerminalArrangement.plan(repl, 80, 24).centre.map(_.id.label) )

    . assert(_ == (List(t"transcript"), List(t"transcript")))

    test(m"a page without navigation or detail has no side columns"):
      val page = PyrocosmPage(repl, html, WebTheme.default).markup.show

      ( page.contains(t"""class="graffiti-verso""""),
        page.contains(t"""class="graffiti-recto""""),
        page.contains(t"""<body dir="ltr" lang="en">""") )

    . assert(_ == (false, false, true))

    test(m"a code field is an editable code element with its placeholder"):
      val page = PyrocosmPage(repl, html, WebTheme.default).markup.show
      val code: Text = page.cut(t"<code ").at(Sec).or(t"").cut(t">").at(Prim).or(t"")

      ( code.contains(t"""id="${prompt.input.id}""""),
        code.contains(t"""class="pyro-field pyro-editor""""),
        code.contains(t"""contenteditable="true""""),
        page.contains(t"""<span class="pyro-placeholder">scala&gt;</span>""") )

    . assert(_ == (true, true, true, true))

    test(m"a page with a session of its own names it"):
      val meta: Text = t"""<meta name="pyro-session" content="s1">"""
      PyrocosmPage(repl, html, WebTheme.default, t"s1").markup.show.contains(meta)

    . assert(_ == true)

    test(m"a page at the root names no prefix"):
      PyrocosmPage(repl, html, WebTheme.default).markup.show.contains(t"pyro-prefix")

    . assert(_ == false)

    test(m"a page served under a prefix names it, and puts it before every path it names"):
      val prefixed = HtmlRenderer(prefix = t"/fume")
      val page = PyrocosmPage(repl, prefixed, WebTheme.default, prefix = t"/fume").markup.show

      ( page.contains(t"""<meta name="pyro-prefix" content="/fume">"""),
        page.contains(t"""<script src="/fume/pyrocosm.js" defer"""),
        page.contains(t"""href="/fume/pyrocosm.css""""),
        page.contains(t"""<a href="/fume/" class="pyro-wordmark">Pyrocosm</a>"""),
        page.contains(t"""<a href="/fume/config" class="pyro-menubar-link">Configuration</a>""") )

    . assert(_ == (true, true, true, true, true))

    test(m"a local destination's link is under the prefix, its fragment kept"):
      val destination = Inline.Destination.Local(t"/doc/intro", t"usage")
      val link = Inline.Link(destination, Inline.text(t"intro"))
      HtmlRenderer(prefix = t"/fume").phrase(List(link)).show

    . assert(_.contains(t"""href="/fume/doc/intro#usage""""))

    test(m"a decoration carries its tokens, note, marker, marks, prompt and completions"):
      val completions =
        List
          ( Control.Field.Completion(t"println", t"term", t"…", info = t"prints a line"),
            Control.Field.Completion(t"/session main", t"command", t"", whole = true) )

      prompt.decoration() =
        Control.Field.Decoration
          ( List(Token(t"pri", Token.Accent.Term)),
            completions,
            incomplete = true,
            detail = List(Block.paragraph(t"reads as code")),
            marks = List(Block.Note(0, 0, 3, Block.Note.Style.Erroneous)),
            prompt = List(Inline.Toned(Tone.Accent, Inline.text(t"\ue0b0 "))) )

      val decoration = PyrocosmPage(repl, html, WebTheme.default).decoration(prompt).show

      List
        ( t"""<span class="pyro-tokens" hidden="">""",
          t"pyro-note",
          t"pyro-completions",
          t"println",
          t"""<span class="pyro-info">prints a line</span>""",
          t"reads as code",
          t"""<li class="pyro-replacement">""",
          t"pyro-note-erroneous",
          t"""<span class="pyro-prompt"><span class="pyro-tone-accent">""" +
            t"""<span class="pyro-powerline"></span> </span></span>""" )

      . all(decoration.contains(_))

    . assert(_ == true)

    test(m"a decoration's state carries the version it is for and its verdict"):
      prompt.decoration() = Control.Field.Decoration(incomplete = true, version = 7)
      val decoration = PyrocosmPage(repl, html, WebTheme.default).decoration(prompt).show
      List(t"pyro-state", t"""data-version="7"""", t"""data-incomplete="true"""")
      . all(decoration.contains(_))

    . assert(_ == true)

    test(m"a value a tab published is not sent back to it"):
      val published = Published()
      published.publish(t"repl", t"val x")
      published.fresh(t"repl", t"val x")

    . assert(_ == false)

    test(m"a value the application writes is sent once, and is then what the tabs show"):
      val published = Published()
      published.publish(t"repl", t"val x")
      (published.fresh(t"repl", t""), published.fresh(t"repl", t""))

    . assert(_ == (true, false))

    test(m"a field no tab has published sends its first value"):
      Published().fresh(t"repl", t"1 + 1")

    . assert(_ == true)

    test(m"a page seeds the field's history"):
      prompt.history() = Sequence(t"val x = 1")
      val history: Text = t"""data-history="[&quot;val x = 1&quot;]""""
      PyrocosmPage(repl, html, WebTheme.default).markup.show.contains(history)

    . assert(_ == true)

    test(m"a field whose text is an incomplete prefix carries the state on itself"):
      val field: Text = t"""class="pyro-field pyro-editor pyro-incomplete""""
      PyrocosmPage(repl, html, WebTheme.default).markup.show.contains(field)

    . assert(_ == true)

    test(m"the page links the stylesheet rather than embedding it"):
      val page = PyrocosmPage(repl, html, WebTheme.default).markup.show

      ( page.contains(t"""rel="stylesheet""""),
        page.contains(t"""href="/pyrocosm.css""""),
        page.contains(t"<style") )

    . assert(_ == (true, true, false))

    test(m"nothing carries an inline style"):
      (page.contains(t"style="), html.block(rich).show.contains(t"style="))

    . assert(_ == (false, false))

    test(m"a bar chart is a figure of meters"):
      val series = List(Block.Series(Inline.text(t"s"), List(1.0, 2.0)))
      val chart = html.block(Block.Chart(Block.Chart.Kind.Bars, series)).show

      ( chart.starts(t"""<figure class="pyro-chart pyro-chart-bars"><dl class="pyro-series">"""),
        chart.contains(t"""<dt class="pyro-series-label">s</dt>"""),
        chart.contains(t"""<meter class="pyro-meter" value="1.0" max="2.0">1</meter>""") )

    . assert(_ == (true, true, true))

    test(m"a gauge is a figure with its caption"):
      html.block(Block.Gauge(Status.Fraction(0.3), Inline.text(t"work"))).show

    . assert: markup =>
        markup.starts(t"""<figure class="pyro-gauge"><figcaption>work</figcaption><progress""")

    test(m"a duration is a time element with its machine-readable form"):
      html.block(Block.Gauge(Status.Elapsed(90.0))).show

    . assert(_.contains(t"""<time class="pyro-elapsed" datetime="PT90.000S">"""))

    test(m"a column's default alignment is unmarked"):
      html.block(emptyCells).show.contains(t"pyro-align")

    . assert(_ == false)

    test(m"captured output renders behind a gutter in both media"):
      val output = Block.Output(t"one\ntwo\n", error = true)
      (renderer.plain(List(output), 80), html.block(output).show)

    . assert: (plain, page) =>
        plain == t"░ one\n░ two" && page.contains(t"pyro-output-stderr") && page.contains(t"one\n")

    test(m"output directly after code is joined to it, without a gutter"):
      val code = Block.Code(Language.Scala, List(Block.Line(List(Token.plain(t"run()")))))
      val printed = List(Block.Output(t"one\n"), Block.Output(t"two\n", error = true))
      html.blocks(code :: printed + List(Block.paragraph(t"after"))).show

    . assert: (page: Text) =>
        page.cut(t"pyro-code-ran").size == 2 && !page.contains(t"pyro-gutter")
        && page.contains(t"""<pre class="pyro-output pyro-output-stdout">one</pre>""")
        && page.contains(t"""<pre class="pyro-output pyro-output-stderr">two</pre></div>""")

    test(m"output after plain text, or after no code, keeps its gutter"):
      val plain = Block.Code(Language.Plain, List(Block.Line(List(Token.plain(t"a message")))))
      val output = Block.Output(t"one\n")
      val pages = List(List(plain, output), List(Block.paragraph(t"before"), output))
      pages.map(html.blocks(_).show)

    . assert(_.all { (page: Text) => page.contains(t"pyro-gutter") && !page.contains(t"pyro-code-ran") })

    val captured: Block = Block.Output(t"one\ntwo\n", error = true)

    test(m"captured output round-trips as TEL"):
      captured.in[Tel].show.read[Tel].as[Block]

    . assert(_ == captured)

    val styled: Block =
      Block.Output
        ( t"red plain\n",
          runs = List(Block.Run(3, foreground = Block.Rgb(222, 56, 43), bold = true), Block.Run(7)))

    test(m"a styled run is a span with its colour inline and its weight as a class"):
      html.block(styled).show

    . assert: page =>
        page.contains(t"""<span class="pyro-ansi-bold" style="color:#de382b">red</span> plain""")

    test(m"a run without a colour sets none, and the theme's shows through"):
      html.block(Block.Output(t"plain\n", runs = List(Block.Run(6, italic = true)))).show

    . assert: page =>
        page.contains(t"""<span class="pyro-ansi-italic">plain</span>""")
        && !page.contains(t"style=")

    test(m"styled output round-trips as TEL"):
      styled.in[Tel].show.read[Tel].as[Block]

    . assert(_ == styled)

    test(m"the terminal shows styled output as its text behind the gutter"):
      renderer.plain(List(styled), 80)

    . assert(_ == t"░ red plain")

    test(m"a run which holds newlines is cut at them, and a trailing newline ends the lines"):
      Block.Run.lines(t"a\nb\n", List(Block.Run(4, bold = true)))

    . assert: (lines: List[List[(Text, Block.Run)]]) =>
        lines == List(List((t"a", Block.Run(4, bold = true))), List((t"b", Block.Run(4, bold = true))))

    test(m"an icon which is markup is drawn inline, in a glyph holder"):
      val markup: Text = t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 14 14"><circle cx="7" cy="7" r="5"/></svg>"""
      html.block(Block.Paragraph(List(Inline.Icon(markup, t""), Inline.Textual(t"name")))).show

    . assert: (page: Text) =>
        page.contains(t"""<span class="pyro-glyph"><svg""") && page.contains(t"<circle") && !page.contains(t"<img")

    test(m"an icon with a description is an image named by it, which is its tooltip too"):
      val markup: Text = t"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 14 14"><circle cx="7" cy="7" r="5"/></svg>"""
      html.block(Block.Paragraph(List(Inline.Icon(markup, t"class object")))).show

    . assert: (page: Text) =>
        page.contains(t"""role="img"""") && page.contains(t"""aria-label="class object"""")
        && page.contains(t"""title="class object"""")

    test(m"a glyph in a heading or a table is larger, and a title's qualifier stands against it"):
      val sheet: Text = WebStyles.css(WebTheme.default).show

      ( sheet.contains(t"h1>.pyro-glyph>svg") || sheet.contains(t"h1 > .pyro-glyph > svg"),
        sheet.contains(t"1.25em"),
        sheet.contains(t"p.pyro-solitary:has(") )

    . assert(_ == (true, true, true))

    test(m"an icon by URL is still an image"):
      html.block(Block.Paragraph(List(Inline.Icon(t"/icon.svg", t"an icon")))).show

    . assert(_.contains(t"""<img"""))

    test(m"a minor column marks its cells"):
      val table = Block.Table
        ( List(Block.Column(Inline.text(t""), minor = true)),
          List(Block.Row(List(Block.Cell(Inline.text(t"def"))))) )

      html.block(table).show

    . assert(_.contains(t"""<td class="pyro-minor">def</td>"""))

    // ── Stack traces ──────────────────────────────────────────────────────────────────────

    test(m"a stack trace exhibits as a trace with its cause chain"):
      val exhibit: Block = StackTrace(Exception("outer", Exception("inner"))).exhibit

      exhibit match
        case Block.Trace(stacks) =>
          stacks.map(_.className) == List(t"Exception", t"Exception") &&
            stacks.all(_.frames.size > 0)

        case _ =>
          false

    . assert(_ == true)

    // A suite of its own, as each is a method of its own, and `run` is as large as one may be.
    suite(m"Swatch"):
      test(m"a swatch is a square of its colour in a page, and says which in plain text"):
        val swatch: Inline = Inline.Swatch(Block.Rgb(255, 136, 0))
        val shown: Text = HtmlRenderer().block(Block.Paragraph(List(swatch))).show

        ( shown.contains(t"""class="pyro-swatch""""), shown.contains(t"""fill="#ff8800""""),
          shown.contains(t"""title="#ff8800""""), shown.contains(t"style="), swatch.plain,
          TerminalRenderer().block(Block.Paragraph(List(swatch)), 40).map(_.plain.trim) )

      . assert(_ == (true, true, true, false, t"#ff8800", List(t"■")))

      test(m"a colour is read from hexadecimal of three digits or six, and from nothing else"):
        ( Block.Rgb.hex(t"#f80"), Block.Rgb.hex(t"#FF8800"), Block.Rgb.hex(t"#ff88"),
          Block.Rgb.hex(t"ff8800"), Block.Rgb.hex(t"#ggg") )

      . assert(_ == (Block.Rgb(255, 136, 0), Block.Rgb(255, 136, 0), Unset, Unset, Unset))

      test(m"a colour exhibits as its swatch and its hexadecimal"):
        Chroma(255, 136, 0).exhibit match
          case Inline.Phrase(Inline.Swatch(colour) :: _ :: code :: Nil) => (colour, code.plain)
          case _                                                        => Unset

      . assert(_ == (Block.Rgb(255, 136, 0), t"#ff8800"))

      test(m"a colour of iridescence's, and a daub mixed of two, exhibit as swatches"):
        import mixing.proportionalMixing

        def hex(exhibit: Inline | Block): Text = exhibit match
          case Inline.Phrase(Inline.Swatch(colour) :: _) => colour.hex
          case _                                         => t""

        (hex(WebColors.Red.exhibit), hex((5*WebColors.Red + 3*WebColors.Yellow).exhibit))

      . assert(_ == (t"#ff0000", t"#ff5f00"))

      test(m"a code span naming a colour in markdown has its swatch before it, and no other"):
        Parser.parse(t"From `#f80` to `#1`.").exhibit match
          case Block.Group(Block.Paragraph(content) :: Nil) =>
            content.bind:
              case Inline.Phrase(Inline.Swatch(colour) :: _ :: code :: Nil) =>
                List(t"${colour.hex} ${code.plain}")

              case Inline.Snippet(_, tokens) =>
                List(tokens.map(_.text).join)

              case _ =>
                Nil

          case _ =>
            Nil

      . assert(_ == List(t"#ff8800 #f80", t"#1"))

    test(m"an exception exhibits through its stack trace"):
      val exhibit: Block = (Exception("oops"): Throwable).exhibit

      exhibit match
        case Block.Trace(stack :: Nil) =>
          stack.message == Inline.text(t"oops") && stack.component == t"java.lang"

        case _ =>
          false

    . assert(_ == true)

    val traceLines: List[Text] = renderer.block(trace, 120).map(_.plain)

    test(m"a trace renders a headline, a line per frame and per inlining, and its cause"):
      traceLines.size

    . assert(_ == 8)

    test(m"a trace's headline names the exception and its message"):
      traceLines.at(Prim).or(t"")

    . assert(_ == t"java.lang.IllegalStateException: bad state")

    // A class of the empty package has no package to stand after, and so no dot before it.
    test(m"the headline of an exception in the empty package is its class's name alone"):
      val unpackaged: Block =
        Block.Trace(List(Block.Trace.Stack(t"", t"Failure", Inline.text(t"bad state"), Nil)))

      ( renderer.block(unpackaged, 120).map(_.plain).at(Prim).or(t""),
        html.block(unpackaged).show.contains(t">.<") )

    . assert(_ == (t"Failure: bad state", false))

    test(m"an inlining row follows its frame, and a cause follows the frames"):
      ( traceLines.at(Sec).or(t"").contains(t"run"),
        traceLines.at(Ter).or(t"").trim.starts(t"↳"),
        traceLines.at(Sen).or(t"") )

    . assert(_ == (true, true, t"caused by:"))

    test(m"a location is contiguous text aligned on its colon"):
      val rows: List[Text] = traceLines.skip(1).keep(4)
      val colons: List[Int] = rows.map(_.s.indexOf(":"))
      val contiguous = rows.all: (row: Text) => row.s.matches(".*\\S:\\d*(\\s.*)?")

      (colons.distinct.size, contiguous)

    . assert(_ == (1, true))

    val traceHtml: Text = html.block(trace).show

    // The first stack's two `pyrocosm` frames share the first accent and its `scala.runtime`
    // frame takes the second; the cause's own first package starts again from the first.
    test(m"a trace's packages take accents in order of first appearance"):
      val first = traceHtml.s.indexOf("pyro-trace-accent-1")
      val second = traceHtml.s.indexOf("pyro-trace-accent-2")

      ( first < second,
        traceHtml.s.split("pyro-trace-accent-1").nn.length,
        traceHtml.s.split("pyro-trace-accent-2").nn.length )

    . assert(_ == (true, 4, 2))

    test(m"a plumbing frame, a repeated name, an inlining and a cause are marked"):
      List(t"pyro-plumbing", t"pyro-repeat", t"pyro-inlined", t"pyro-caused-by")
      . all(traceHtml.contains(_))

    . assert(_ == true)

    test(m"a location's file and colon cells are adjacent"):
      val cells: Text =
        t"Tests.scala</td><td class=\"pyro-line\"><span class=\"pyro-colon\">:</span>42</td>"

      traceHtml.contains(cells)

    . assert(_ == true)

    test(m"a trace round-trips as TEL"):
      trace.in[Tel].show.read[Tel].as[Block]

    . assert(_ == trace)

    test(m"a sum without a Showable exhibits as its toString, not a record"):
      val exhibit: Inline | Block = (Twig.Leaf(t"a"): Twig).exhibit
      exhibit == Inline.Textual(t"Leaf(a)")

    . assert(_ == true)

    val stylesheet: Text = WebStyles.css(WebTheme.default).show

    test(m"the stylesheet declares the palette as custom properties"):
      stylesheet.contains(t"--pyro-bg: #f5f5f7") &&
        stylesheet.contains(t"--pyro-tone-accent: #d9480f") &&
        stylesheet.contains(t"--pyro-on-accent: #ffffff") &&
        stylesheet.contains(t"--pyro-code-bg: #1b0121") &&
        stylesheet.contains(t"--pyro-code-accent-keyword: #ff6633") &&
        stylesheet.contains(t"--pyro-button: #f5c518") &&
        stylesheet.contains(t"--pyro-title: #120b08") &&
        stylesheet.contains(t"--pyro-menubar: #16131f") &&
        stylesheet.contains(t"--pyro-on-menubar: #ffffff")

    . assert(_ == true)

    test(m"another theme is another root block"):
      val solarized = WebStyles.css(WebTheme.SolarizedDark).show

      solarized.contains(t"--pyro-bg: #002b36") &&
        solarized.contains(t"--pyro-tone-success: #859900") &&
        solarized.contains(t"--pyro-on-accent: #002b36") &&
        solarized.contains(t"--pyro-code-bg: #073642")

    . assert(_ == true)

    test(m"the stylesheet begins by importing the fonts, and names all three"):
      ( stylesheet.starts(t"@import url(\"https://fonts.googleapis.com/css2?family=Roboto:wdth,wght@90,"),
        stylesheet.contains(t"\"Propensity\""),
        stylesheet.contains(t"\"Roboto\""),
        stylesheet.contains(t"\"Roboto Mono\""),
        stylesheet.contains(t"Marcellus") || stylesheet.contains(t"Arimo"),
        stylesheet.contains(t"Sono"),
        stylesheet.contains(t"font-variation-settings") )

    . assert(_ == (true, true, true, true, false, false, false))

    test(m"Japanese has typefaces of its own, chosen by language and imported with the rest"):
      val japanese = stylesheet.s.indexOf(":lang(ja)")

      val rule: Text =
        if japanese < 0 then t""
        else stylesheet.s.substring(japanese, stylesheet.s.indexOf("}", japanese)).nn.tt

      ( rule.contains(t"--pyro-font-body: \"Noto Sans JP\""),
        rule.contains(t"--pyro-font-title: \"Noto Serif JP\""),
        rule.contains(t"Propensity") || rule.contains(t"\"Roboto\""),
        WebStyles.fontsUrl.contains(t"family=Noto+Sans+JP"),
        WebStyles.fontsUrl.contains(t"family=Noto+Serif+JP") )

    . assert(_ == (true, true, false, true, true))

    test(m"Chinese has typefaces of its own too, at their whole width"):
      val chinese = stylesheet.s.indexOf(":lang(zh)")

      val rule: Text =
        if chinese < 0 then t""
        else stylesheet.s.substring(chinese, stylesheet.s.indexOf("}", chinese)).nn.tt

      ( rule.contains(t"--pyro-font-body: \"Noto Sans SC\""),
        rule.contains(t"--pyro-font-title: \"Noto Serif SC\""),
        rule.contains(t"--pyro-stretch-body: 100%"),
        WebStyles.fontsUrl.contains(t"family=Noto+Sans+SC"),
        WebStyles.fontsUrl.contains(t"family=Noto+Serif+SC") )

    . assert(_ == (true, true, true, true, true))

    test(m"prose is narrowed to nine tenths of its width, but not in Japanese"):
      val japanese = stylesheet.s.indexOf(":lang(ja)")

      ( stylesheet.s.indexOf("--pyro-stretch-body: 90%") < japanese,
        stylesheet.s.indexOf("--pyro-stretch-body: 100%") > japanese,
        stylesheet.contains(t"font-stretch: var(--pyro-stretch-body)") )

    . assert(_ == (true, true, true))

    test(m"the titles' typeface is declared by a font-face, after the import"):
      val face = stylesheet.s.indexOf("@font-face")
      val root = stylesheet.s.indexOf(":root")

      ( face > 0,
        face < root,
        stylesheet.contains(t"https://propensive.dev/propensity.woff2"),
        stylesheet.contains(t"woff2") )

    . assert(_ == (true, true, true, true))

    test(m"the page's whole sheet, graffiti's rules included, still begins with the import"):
      PyrocosmPage(repl, html, WebTheme.default).css.show.starts(t"@import url(")

    . assert(_ == true)

    test(m"the stylesheet adapts to a narrow viewport"):
      stylesheet.contains(t"@media (max-width: 64rem)") &&
        stylesheet.contains(t"@media (max-width: 40rem)")

    . assert(_ == true)

    test(m"the stylesheet lays out an activity's card and hides an empty holder"):
      stylesheet.contains(t".pyro-activity-title") && stylesheet.contains(t".pyro-activities:empty")

    . assert(_ == true)

    test(m"the stylesheet declares a trace's colours and folds its source column when narrow"):
      val narrow = stylesheet.s.indexOf("@media (max-width: 64rem)")
      val folded = narrow >= 0 && stylesheet.s.indexOf(".pyro-frames .pyro-source", narrow) > narrow
      stylesheet.contains(t"--pyro-trace-accent-5") && stylesheet.contains(t"--pyro-trace-file") &&
        folded

    . assert(_ == true)

    test(m"the stylesheet draws a meter in every engine"):
      stylesheet.contains(t".pyro-meter::-webkit-meter-optimum-value") &&
        stylesheet.contains(t".pyro-meter::-moz-meter-bar")

    . assert(_ == true)

    test(m"the stylesheet refers to colours only through variables"):
      stylesheet.contains(t"$$") || stylesheet.contains(t"Chroma")

    . assert(_ == false)

    // The rules alone: cataclysm validates every declaration as a property, so it rejects the
    // `src` and `font-display` descriptors of the fonts' `@font-face`, which are not properties.
    test(m"the stylesheet's rules read back as CSS"):
      try WebStyles.rules(WebTheme.default).show.read[Css].rules.size
      catch case errors: Css.Errors =>
        val described = errors.errors.map: e => s"${e.reason} at ${e.line}:${e.column}"
        java.lang.System.err.nn.println(s"CSS ERRORS: $described")
        0

    . assert(_ > 50)

    // ── On a terminal emulator ────────────────────────────────────────────────────────────

    test(m"rendered lines draw on a terminal emulator as their plain text"):
      val lines = renderer.blocks(List(rich), 80)
      val rendered = lines.map(_.render(xtermTrueColorTermcap)).join(t"\r\n")
      // The emulator is as tall as the rendering, so its first row is still the first line.
      val pty = Pty(80, lines.size + 1).consume(rendered)
      val first = lines.at(Prim).let(_.plain).or(t"")

      (0 until first.length).forall: column =>
        pty.buffer.char(column.z, Prim) == first.s.charAt(column)

    . assert(_ == true)

    editing(renderer)
    services()

  // The tests of the code field and of versioned text, with `run`'s renderer: a method of their
  // own for `run`'s size, as `model` is.
  private def editing(renderer: TerminalRenderer): Unit =
    // ── The code field ────────────────────────────────────────────────────────────────────

    def codeField(value: Text, prompt: List[Inline]): CodeField =
      val field: Control.Field =
        Control.Field
          ( Input(t"code"), Control.Field.Kind.Line, value = Live(value),
            decoration = Live(Control.Field.Decoration(prompt = prompt)) )

      CodeField(field, renderer, (_: Event) => (), _root_.pyrocosm.Session())

    val arrow: List[Inline] = List(Inline.Toned(Tone.Accent, Inline.text(t"\ue0b0 ")))
    val chevron: List[Inline] = Inline.text(t"> ")

    test(m"a prompt is drawn before the text, which starts past it, as does the caret"):
      val fixture = codeField(t"hello", arrow)
      val grid = MemoryBoard(20, 4)
      fixture.measure(20)
      fixture.render(grid, true)
      (grid.line(0).keep(7), grid.caret)

    . assert(_ == (t"\ue0b0 hello", (7, 0)))

    test(m"an empty prompt leaves the text and caret at the first column"):
      val fixture = codeField(t"hello", Nil)
      val grid = MemoryBoard(20, 4)
      val rows = fixture.measure(20)(1)
      fixture.render(grid, true)
      (grid.line(0).keep(5), grid.caret, rows)

    . assert(_ == (t"hello", (5, 0), 1))

    test(m"the text wraps at the width less the prompt and hangs beneath it"):
      val fixture = codeField(t"abcdefg", chevron)
      val grid = MemoryBoard(6, 4)
      val rows = fixture.measure(6)(1)
      fixture.render(grid, true)
      (grid.line(0), grid.line(1), grid.caret, rows)

    . assert(_ == (t"> abcd", t"  efg ", (5, 1), 2))

    test(m"a later line of a multi-line value hangs beneath the prompt"):
      val fixture = codeField(t"ab\ncd", chevron)
      val grid = MemoryBoard(10, 4)
      fixture.measure(10)
      fixture.render(grid, true)
      (grid.line(0), grid.line(1), grid.caret)

    . assert(_ == (t"> ab      ", t"  cd      ", (4, 1)))

    test(m"a caret moved into the text keeps the prompt's offset"):
      val fixture = codeField(t"hello", chevron)
      fixture.handle(Keypress.Left)
      fixture.handle(Keypress.Left)
      val grid = MemoryBoard(20, 4)
      fixture.measure(20)
      fixture.render(grid, true)
      grid.caret

    . assert(_ == (5, 0))

    test(m"a field too narrow for its prompt drops it"):
      val fixture = codeField(t"ab", chevron)
      val grid = MemoryBoard(2, 4)
      val rows = fixture.measure(2)(1)
      fixture.render(grid, true)
      (grid.line(0), rows, grid.caret)

    . assert(_ == (t"ab", 1, (0, 1)))

    // ── Versioned text ────────────────────────────────────────────────────────────────────

    def term(text: Text): Token = Token(text, Token.Accent.Term)
    def sym(text: Text): Token = Token(text, Token.Accent.Symbol)
    def spelt(tokens: List[Token]): Text = tokens.map(_.text).join

    test(m"a splice is the edit between the common prefix and suffix"):
      ( Token.splice(t"print", t"printl"), Token.splice(t"printl", t"print"),
        Token.splice(t"a + b", t"a - b"), Token.splice(t"same", t"same") )

    . assert: result =>
        result ==
          ( Control.Field.Splice(5, 0, t"l"), Control.Field.Splice(5, 1, t""),
            Control.Field.Splice(2, 1, t"-"), Control.Field.Splice(4, 0, t"") )

    // ── Unclosed strings ──────────────────────────────────────────────────────────────────

    def string(text: Text): Token = Token(text, Token.Accent.String)

    test(m"an unclosed string is a string to the end of its line, and the next line is not"):
      val tokens: List[Token] =
        List(term(t"a"), Token.plain(t" "), sym(t"\"ab"), term(t"c"), Token.plain(t"\nd"))

      Token.closeStrings(tokens)

    . assert: result =>
        result ==
          List(term(t"a"), Token.plain(t" "), string(t"\"ab"), string(t"c"), Token.plain(t"\nd"))

    test(m"an unclosed triple-quoted string is a string to the end of the input"):
      Token.closeStrings(List(Token.plain(t"\"\"\"ab\ncd"), term(t"e")))

    . assert(_ == List(string(t"\"\"\"ab\ncd"), string(t"e")))

    test(m"a closed string is left as it is"):
      val tokens: List[Token] = List(string(t"\"ab\""), term(t"c"))
      Token.closeStrings(tokens)

    . assert(_ == List(string(t"\"ab\""), term(t"c")))

    test(m"an identifier character typed at the end of a term extends it"):
      Token.rebase(List(term(t"pri")), Control.Field.Splice(3, 0, t"n"))

    . assert(_ == List(term(t"prin")))

    test(m"a symbol typed after a term stands as plain text of its own"):
      Token.rebase(List(term(t"println")), Control.Field.Splice(7, 0, t"("))

    . assert(_ == List(term(t"println"), Token.plain(t"(")))

    test(m"anything typed inside a string belongs to it"):
      Token.rebase(List(Token(t"\"ab\"", Token.Accent.String)), Control.Field.Splice(2, 0, t" + "))

    . assert(_ == List(Token(t"\"a + b\"", Token.Accent.String)))

    test(m"a symbol typed inside a term splits it"):
      Token.rebase(List(term(t"ab")), Control.Field.Splice(1, 0, t"."))

    . assert(_ == List(term(t"a"), Token.plain(t"."), term(t"b")))

    test(m"a removal spanning two tokens cuts both, and a token wholly removed goes"):
      Token.rebase(List(term(t"abc"), sym(t"+"), term(t"def")), Control.Field.Splice(2, 3, t""))

    . assert(_ == List(term(t"ab"), term(t"ef")))

    test(m"a newline typed at the end of a line is plain text"):
      Token.rebase(List(term(t"abc")), Control.Field.Splice(3, 0, t"\n"))

    . assert(_ == List(term(t"abc"), Token.plain(t"\n")))

    test(m"a rebased token run always spells out the edited text"):
      val tokens: List[Token] =
        List
          ( Token(t"val", Token.Accent.Keyword),
            Token.plain(t" "),
            term(t"x"),
            Token.plain(t" "),
            sym(t"="),
            Token.plain(t" "),
            Token(t"12", Token.Accent.Number) )

      val edits: List[Control.Field.Splice] =
        List
          ( Control.Field.Splice(9, 0, t"3"),
            Control.Field.Splice(4, 1, t"xs"),
            Control.Field.Splice(0, 3, t"def"),
            Control.Field.Splice(11, 0, t"\n  "),
            Control.Field.Splice(2, 5, t""),
            Control.Field.Splice(0, 0, t"  ") )

      var text: Text = spelt(tokens)
      var current: List[Token] = tokens

      edits.all: (splice: Control.Field.Splice) =>
        val rest: Text = text.skip(splice.start + splice.removed)
        text = t"${text.keep(splice.start)}${splice.inserted}$rest"
        current = Token.rebase(current, splice)
        spelt(current) == text

    . assert(_ == true)

    def versionedField(value: Text): (Control.Field, CodeField, () => List[Event]) =
      var events: List[Event] = Nil

      val field: Control.Field =
        Control.Field
          ( Input(t"code"),
            Control.Field.Kind.Line,
            value        = Live(value),
            notification = Control.Field.Notify.Keystrokes )

      val fixture =
        CodeField
          ( field, renderer, (event: Event) => events = event :: events, _root_.pyrocosm.Session() )

      (field, fixture, () => events.reverse)

    def edited(events: List[Event]): List[(Text, Int)] =
      events.map { case Event.Edited(_, text, _, version) => (text, version); case _ => (t"?", -1) }

    test(m"each keystroke reports the text with a new version"):
      val (_, fixture, events) = versionedField(t"")
      fixture.handle(Keypress.CharKey('a'))
      fixture.handle(Keypress.CharKey('b'))
      edited(events())

    . assert(_ == List((t"a", 1), (t"ab", 2)))

    test(m"a revision based on the current version is adopted, and reported as an edit"):
      val (field, fixture, events) = versionedField(t"")
      fixture.handle(Keypress.CharKey('p'))
      field.revise(1, t"println", 7)
      fixture.measure(20)
      (field.value(), field.revision(), edited(events()))

    . assert(_ == (t"println", Unset, List((t"p", 1), (t"println", 2))))

    test(m"a revision based on an older version is dropped"):
      val (field, fixture, events) = versionedField(t"")
      fixture.handle(Keypress.CharKey('p'))
      fixture.handle(Keypress.CharKey('r'))
      field.revise(1, t"println", 7)
      fixture.measure(20)
      (field.value(), field.revision(), edited(events()))

    . assert(_ == (t"pr", Unset, List((t"p", 1), (t"pr", 2))))

    test(m"submitting clears the field as a versioned edit before the submission"):
      val (_, fixture, events) = versionedField(t"")
      fixture.handle(Keypress.CharKey('a'))
      fixture.handle(Keypress.Enter)

      events().map:
        case Event.Edited(_, text, _, version) => t"$text@$version"
        case Event.Submitted(_, text)          => t"submit:$text"
        case _                                 => t"?"

    . assert(_ == List(t"a@1", t"@2", t"submit:a"))

  // The suites of what a tool is given: its notes, its command line, its releases, its
  // credentials and the machines it reaches.
  private def services(): Unit =
    // ── Git notes ─────────────────────────────────────────────────────────────────────────

    suite(m"Notes"):
      // A fresh repository under a temporary directory, driven by the same `git` on the path
      // that `Notes` uses. The identity is set in the repository's own config, since `Notes`
      // itself commits (to the notes refs) and CI has no global identity.
      Filing.temporary: scratch =>
        // Each test here is a `check`, which runs inline, not an `assert`, which a runner with
        // workers may defer until after this loan has deleted its directory.
        val repo: Text = subdirectory(scratch, t"repo")
        given WorkingDirectory = () => repo

        // `git` runs with this process's own environment, as it did before Soundness 0.71.0 made
        // the environment a process inherits explicit.
        import environments.javaBaseEnvironment

        // The scratch repository never signs: a user's global `commit.gpgsign` would otherwise
        // have `git commit` wait on a passphrase the test runner cannot supply.
        def git(arguments: Text*): Text =
          val fixed: List[Text] =
            List(t"git", t"-C", repo, t"-c", t"commit.gpgsign=false", t"-c", t"tag.gpgsign=false")

          Command((fixed + arguments)*).exec[Text]().trim

        def put(path: Text, content: Text): Unit =
          val file = java.nio.file.Path.of(repo.s, path.s).nn
          java.nio.file.Files.createDirectories(file.getParent.nn)
          java.nio.file.Files.writeString(file, content.s)

        git(t"init", t"-q")
        git(t"config", t"user.name", t"Tests")
        git(t"config", t"user.email", t"tests@example.com")
        put(t"src/a.scala", t"object A\n")
        put(t"src/deep/b.scala", t"object B\n")
        put(t"doc/readme.md", t"# Docs\n")
        put(t"README.md", t"# Top\n")
        put(t"out/junk", t"junk\n")
        git(t"add", t"-A")
        git(t"commit", t"-q", t"-m", t"first")
        val first: Text = git(t"rev-parse", t"HEAD")
        val firstTree: Text = git(t"rev-parse", t"HEAD^{tree}")

        put(t"doc/readme.md", t"# Docs, revised\n")
        git(t"add", t"-A")
        git(t"commit", t"-q", t"-m", t"second")
        val second: Text = git(t"rev-parse", t"HEAD")

        put(t"src/a.scala", t"object A2\n")
        git(t"add", t"-A")
        git(t"commit", t"-q", t"-m", t"third")
        val third: Text = git(t"rev-parse", t"HEAD")

        // The tree `first` has once the excluded paths are gone, made by git itself.
        git(t"checkout", t"-q", first)
        git(t"rm", t"-q", t"-r", t"doc", t"README.md", t"out")
        git(t"commit", t"-q", t"-m", t"stripped")
        val strippedTree: Text = git(t"rev-parse", t"HEAD^{tree}")
        git(t"checkout", t"-q", t"-B", t"main", third)

        given notes: Notes = Notes(repo)
        val filter = Filter(List(t"doc/", t"**/*.md", t"out"))
        val bench = Bench(t"sort", 1.5, t"first line\nsecond line with ünïcode ✓")

        test(m"a refspec resolves to its commit"):
          notes.commit(t"HEAD").text

        . check(_ == third)

        test(m"a refspec that names nothing is an error"):
          capture[Notes.Error](notes.commit(t"nonesuch")).reason

        . check(_ == Notes.Error.Reason.BadRef(t"nonesuch"))

        test(m"an empty filter fingerprints the commit's own tree"):
          notes.fingerprint(Commit.unsafe(first), Filter.none).text

        . check(_ == firstTree)

        test(m"a filter removes the excluded paths from the tree"):
          notes.fingerprint(Commit.unsafe(first), filter).text

        . check(_ == strippedTree)

        test(m"commits differing only in excluded files share a fingerprint"):
          notes.fingerprint(Commit.unsafe(second), filter).text

        . check(_ == strippedTree)

        test(m"commits differing in included files do not share a fingerprint"):
          notes.fingerprint(Commit.unsafe(third), filter).text

        . check(_ != strippedTree)

        test(m"a bare name matches at any depth, and everything beneath it"):
          val out = Filter(List(t"out"))

          ( out.excludes(t"out"),
            out.excludes(t"out/x"),
            out.excludes(t"a/out/y"),
            out.excludes(t"output/z") )

        . check(_ == (true, true, true, false))

        test(m"a trailing slash matches a directory and its contents, not a prefix"):
          val doc = Filter(List(t"doc/"))
          (doc.excludes(t"doc/r.md"), doc.excludes(t"doc/a/b"), doc.excludes(t"docs/x"))

        . check(_ == (true, true, false))

        test(m"** spans segments and * stays within one"):
          val globs = Filter(List(t"**/*.md", t"src/*.scala"))

          ( globs.excludes(t"README.md"),
            globs.excludes(t"a/b/c.md"),
            globs.excludes(t"a.mdx"),
            globs.excludes(t"src/a.scala"),
            globs.excludes(t"src/x/b.scala") )

        . check(_ == (true, true, false, true, false))

        test(m"an include overrides an exclude"):
          val kept = Filter(List(t"doc/"), List(t"doc/keep.md"))
          (kept.excludes(t"doc/keep.md"), kept.excludes(t"doc/other.md"))

        . check(_ == (false, true))

        test(m"a filter round-trips as TEL text"):
          filter.in[Tel].show.read[Tel].as[Filter]

        . check(_ == filter)

        val fingerprint: Fingerprint = notes.fingerprint(Commit.unsafe(first), filter)

        test(m"a record is absent before it is written"):
          notes.read[Bench](fingerprint)

        . check(_ == Unset)

        test(m"a record round-trips through a note, newlines and non-ASCII intact"):
          notes.write[Bench](fingerprint, bench)
          notes.read[Bench](fingerprint)

        . check(_ == bench)

        test(m"binding twice leaves one index line"):
          notes.bind(Commit.unsafe(first), fingerprint)
          notes.bind(Commit.unsafe(first), fingerprint)
          notes.fingerprints(Commit.unsafe(first))

        . check(_ == List(fingerprint))

        test(m"a commit's record is found through its index"):
          Commit.unsafe(first).record[Bench]

        . check(_ == bench)

        test(m"a commit with no index has no record"):
          Commit.unsafe(third).record[Bench]

        . check(_ == Unset)

        test(m"recording through a filter writes, binds and returns the fingerprint"):
          Commit.unsafe(second).record[Bench](filter, bench)

        . check(_ == fingerprint)

        test(m"a second commit bound to the same fingerprint reads the same record"):
          Commit.unsafe(second).record[Bench]

        . check(_ == bench)

        test(m"the reverse index lists every commit bound to a fingerprint"):
          notes.commits(fingerprint).map(_.text)

        . assert: commits =>
            commits.has(first) && commits.has(second) && !commits.has(third)

        val otherFingerprint = Fingerprint.unsafe(t"0123456789abcdef0123456789abcdef01234567")
        val newerBench = Bench(t"sort", 2.5, t"newer")

        test(m"the newest fingerprint of a commit is tried first"):
          val other = Fingerprint.unsafe(t"0123456789abcdef0123456789abcdef01234567")
          val newer = Bench(t"sort", 2.5, t"newer")
          Commit.unsafe(first).record[Bench](other, newer)

          ( notes.fingerprints(Commit.unsafe(first)),
            Commit.unsafe(first).record[Bench],
            Commit.unsafe(first).recordings[Bench] )

        . check(_ == (List(otherFingerprint, fingerprint), newerBench, List(newerBench, bench)))

        test(m"a note on a hash with no local object can be written and read"):
          val absent = Fingerprint.unsafe(t"fedcba9876543210fedcba9876543210fedcba98")
          notes.write[Bench](absent, bench)
          notes.read[Bench](absent)

        . check(_ == bench)

        test(m"history walks back from a refspec, newest first"):
          notes.history(t"main", 2).map(_.text)

        . check(_ == List(third, second))

        test(m"published notes are fetched and read by a clone"):
          val remote: Text = subdirectory(scratch, t"remote")
          val clone: Text = t"${scratch.encode}/clone"
          Command(t"git", t"init", t"-q", t"--bare", remote).exec[Text]()
          git(t"remote", t"add", t"origin", remote)
          git(t"push", t"-q", t"origin", t"main")
          notes.publish()
          Command(t"git", t"clone", t"-q", remote, clone).exec[Text]()
          val cloned = Notes(clone)
          cloned.fetch()

          cloned.fingerprints(cloned.commit(second)) match
            case fingerprint :: _ => cloned.read[Bench](fingerprint)
            case _                => Unset

        . check(_ == bench)

    // ── The standard command line ─────────────────────────────────────────────────────────

    suite(m"Tool"):
      // A project directory with a `.pyrocosm/demo/config.tel` at its root, a nested directory
      // to invoke from, and a home for the user's `~/.config/demo/config.tel`, reached through
      // `XDG_CONFIG_HOME` in an environment built for the test.
      Filing.temporary: scratch =>
        // Each test here is a `check`, which runs inline, not an `assert`, which a runner with
        // workers may defer until after this loan has deleted its directory.
        val project: Text = subdirectory(scratch, t"tool")
        val home: Text = subdirectory(scratch, t"config")

        def put(root: Text, path: Text, content: Text): Unit =
          val file = java.nio.file.Path.of(root.s, path.s).nn
          java.nio.file.Files.createDirectories(file.getParent.nn)
          java.nio.file.Files.writeString(file, content.s)

        given Environment = name => if name == t"XDG_CONFIG_HOME" then home else Unset

        val demo: Tool = Tool(t"demo", prose = t"A tool.")
        val nested: Text = t"$project/sub/dir"
        java.nio.file.Files.createDirectories(java.nio.file.Path.of(nested.s))

        test(m"no configuration file is found in an unconfigured project"):
          demo.repoFile(nested)

        . check(_ == Unset)

        test(m"another tool's configuration does not end the search"):
          put(project, t".pyrocosm/other/config.tel", t"tel 1.0\n")
          demo.repoFile(nested)

        . check(_ == Unset)

        test(m"the repository's configuration is found from a nested directory"):
          put(project, t".pyrocosm/demo/config.tel", t"tel 1.0\nport 1\nquiet\npath a\npath b\n")
          demo.repoFile(nested).let(_.encode)

        . check(_ == t"$project/.pyrocosm/demo/config.tel")

        test(m"the user's configuration file is under XDG_CONFIG_HOME"):
          demo.userFile.let(_.encode)

        . check(_ == t"$home/demo/config.tel")

        test(m"a setting reads from the repository's configuration"):
          demo.configurator(nested).read(t"port")

        . check(_ == t"1")

        test(m"a bare keyword reads as true"):
          demo.configurator(nested).read(t"quiet")

        . check(_ == t"true")

        test(m"a repeated keyword joins its atoms"):
          demo.configurator(nested).read(t"path")

        . check(_ == t"a:b")

        test(m"an absent keyword is unset"):
          demo.configurator(nested).read(t"missing")

        . check(_ == Unset)

        test(m"a camelCase setting name reads its kebab-case keyword"):
          put(project, t".pyrocosm/demo/config.tel", t"tel 1.0\nport 1\nfail-fast\n")
          demo.configurator(nested).read(t"failFast")

        . check(_ == t"true")

        test(m"the user's configuration supplies what the repository's does not"):
          put(home, t"demo/config.tel", t"tel 1.0\nport 2\nserve\n")
          demo.configurator(nested).read(t"serve")

        . check(_ == t"true")

        test(m"the repository's configuration takes priority over the user's"):
          demo.configurator(nested).read(t"port")

        . check(_ == t"1")

        test(m"the user's configuration alone is read outside any project"):
          demo.configurator(home).read(t"port")

        . check(_ == t"2")

        test(m"an edit to a configuration file is honoured by the next read"):
          put(project, t".pyrocosm/demo/config.tel", t"tel 1.0\nport 3000\n")
          demo.configurator(nested).read(t"port")

        . check(_ == t"3000")

        // A `machine` block declares a machine; it is not the value of a setting called `machine`.
        test(m"a block is not read as the setting of its keyword"):
          put(project, t".pyrocosm/demo/config.tel", t"tel 1.0\nmachine farm\n  port 1\n")
          demo.configurator(nested).read(t"machine")

        . check(_ == Unset)

        test(m"a keyword with an atom and no children is still a setting"):
          put(project, t".pyrocosm/demo/config.tel", t"tel 1.0\nmachine farm\n")
          demo.configurator(nested).read(t"machine")

        . check(_ == t"farm")

        test(m"a block beside a setting of its keyword leaves the setting its value"):
          val content: Text = t"tel 1.0\nmachine farm\n  port 1\n\nmachine barn\n"
          put(project, t".pyrocosm/demo/config.tel", content)
          demo.configurator(nested).read(t"machine")

        . check(_ == t"barn")

        test(m"a bare keyword beside a block still reads as true"):
          val content: Text = t"tel 1.0\nmachine farm\n  port 1\n\nlisten\n"
          put(project, t".pyrocosm/demo/config.tel", content)
          demo.configurator(nested).read(t"listen")

        . check(_ == t"true")

        test(m"two fields without children still join their atoms"):
          val content: Text = t"tel 1.0\nmachine farm\n  port 1\n\nmachine barn\nmachine byre\n"
          put(project, t".pyrocosm/demo/config.tel", content)
          demo.configurator(nested).read(t"machine")

        . check(_ == t"barn:byre")

        test(m"the status of a command the user interrupted is the one a shell reports"):
          Tool.Aborted.code

        . check(_ == 130)

        test(m"a build that wrote no version resource has an unknown version"):
          demo.version

        . check(_ == t"unknown")

    suite(m"Release"):
      val manifest: Text = t"""# the newest release
version\t0.6.0
build\t6000
signed-by\t
linux-x64\thttps://example.com/fume-linux-x64\taaaa
macos-arm64\thttps://example.com/fume-macos-arm64\tbbbb
windows-x64\thttps://example.com/fume-windows-x64.exe\tcccc
"""

      test(m"a manifest parses to its version, build and executables"):
        Release.parse(manifest).let: release =>
          (release.version, release.build, release.executables.size)

      . assert(_ == (t"0.6.0", 6000L, 3))

      test(m"an empty signed-by reads as unset"):
        Release.parse(manifest).let(_.signedBy)

      . assert(_ == Unset)

      test(m"a signed-by key is kept"):
        Release.parse(t"version\t1.0.0\nbuild\t1\nsigned-by\tdeadbeef\n").let(_.signedBy)

      . assert(_ == t"deadbeef")

      test(m"an executable is found by its platform label"):
        Release.parse(manifest).let(_.executable(t"macos-arm64")).let(_.sha256)

      . assert(_ == t"bbbb")

      test(m"an unpublished platform has no executable"):
        Release.parse(manifest).let(_.executable(t"linux-arm64"))

      . assert(_ == Unset)

      test(m"a manifest without a build does not parse"):
        Release.parse(t"version\t1.0.0\n")

      . assert(_ == Unset)

      test(m"a manifest whose build is not a number does not parse"):
        Release.parse(t"version\t1.0.0\nbuild\tsoon\n")

      . assert(_ == Unset)

      test(m"the running platform has a label"):
        import systems.javaBaseSystem
        Release.platform

      . assert(_ != Unset)

    // ── Remote machines ───────────────────────────────────────────────────────────────────

    suite(m"Credential"):
      Filing.temporary: scratch =>
        // Each test here is a `check`, which runs inline, not an `assert`, which a runner with
        // workers may defer until after this loan has deleted its directory.
        val home: Text = subdirectory(scratch, t"credentials")

        val keyFile = java.nio.file.Path.of(home.s, "key").nn
        java.nio.file.Files.writeString(keyFile, "  sk-from-file\n")
        val empty = java.nio.file.Path.of(home.s, "empty").nn
        java.nio.file.Files.writeString(empty, "")

        val document: Tel = unsafely(t"""tel 1.0

credential anthropic
  env ANTHROPIC_API_KEY
  file ${keyFile.toString.tt}
  command echo sk-from-command

credential empty
  file ${empty.toString.tt}

credential nameless
  env NOTHING
""".read[Tel])

        given WorkingDirectory = () => home
        given Environment = name => if name == t"ANTHROPIC_API_KEY" then t"sk-from-env" else Unset

        test(m"credential blocks parse with their sources in order"):
          Credential.parse(document).map: credential =>
            (credential.name, credential.sources.size)

        . check(_ == List((t"anthropic", 3), (t"empty", 1), (t"nameless", 1)))

        test(m"the first source that yields a value wins"):
          Credential.parse(document).head.let(_.obtain())

        . check(_ == t"sk-from-env")

        test(m"an unset variable falls through to the file"):
          given Environment = _ => Unset
          Credential.parse(document).head.let(_.obtain())

        . check(_ == t"sk-from-file")

        test(m"an empty file falls through to the command"):
          given Environment = _ => Unset
          val command = Credential.Source.Command(List(t"echo", t"sk-from-command"))
          val sources = List(Credential.Source.File(empty.toString.tt), command)
          Credential(t"x", sources).obtain()

        . check(_ == t"sk-from-command")

        test(m"a failing command yields nothing"):
          Credential(t"x", List(Credential.Source.Command(List(t"false")))).obtain()

        . check(_ == Unset)

        test(m"an empty file yields nothing"):
          Credential.parse(document).at(Prim + 1).let(_.obtain())

        . check(_ == Unset)

        test(m"an earlier document overrides a later one by name"):
          val override0: Tel =
            unsafely(t"tel 1.0\n\ncredential anthropic\n  env OTHER_KEY\n".read[Tel])

          Credential.resolve(List(override0, document)).map: credential =>
            (credential.name, credential.sources.size)

        . check(_ == List((t"anthropic", 1), (t"empty", 1), (t"nameless", 1)))

        test(m"a tool resolves a well-known credential by default"):
          val demo: Tool = Tool(t"demo", prose = t"A tool.")

          given Environment = name =>
            if name == t"ANTHROPIC_API_KEY" then t"sk-default"
            else if name == t"XDG_CONFIG_HOME" then home
            else Unset

          demo.credential(t"anthropic", home)

        . check(_ == t"sk-default")

        test(m"a tool prefers the shared credentials file to the default"):
          val demo: Tool = Tool(t"demo", prose = t"A tool.")
          val shared = java.nio.file.Path.of(home.s, "pyrocosm", "credentials.tel").nn
          java.nio.file.Files.createDirectories(shared.getParent.nn)
          val credentials = s"tel 1.0\n\ncredential anthropic\n  file ${keyFile.toString}\n"
          java.nio.file.Files.writeString(shared, credentials)

          given Environment = name =>
            if name == t"ANTHROPIC_API_KEY" then t"sk-default"
            else if name == t"XDG_CONFIG_HOME" then home
            else Unset

          demo.credential(t"anthropic", home)

        . check(_ == t"sk-from-file")

    suite(m"Remote"):
      import probates.cancelProbate
      import alphabets.hexLowerCase

      def ascii(text: Text): Data = Array.unsafeFrozen(text.s.getBytes("US-ASCII").nn)
      def bytes(data: Data): List[Byte] = data.to[List]

      // Codecs made as a tool makes its own: at the concrete type, with the throwing tactics.
      def pingCodec(name: Text): Channel.Codec[Ping] =
        import Channel.derivation.throwing
        val schema: Tels = Tels.tels[Ping](name)

        Channel.Codec
          ( name,
            schema,
            { message => Channel.encode(message, schema) },
            { data => Channel.decode[Ping](data) } )

      def pongCodec(name: Text): Channel.Codec[Pong] =
        import Channel.derivation.throwing
        val schema: Tels = Tels.tels[Pong](name)

        Channel.Codec
          ( name,
            schema,
            { message => Channel.encode(message, schema) },
            { data => Channel.decode[Pong](data) } )

      val codec: Channel.Codec[Ping] = pingCodec(t"ping")

      suite(m"Channel"):
        test(m"a codec's fingerprint is 32 bytes and stable"):
          (codec.fingerprint.length, codec.protocol == pingCodec(t"ping").protocol)

        . assert(_ == (32, true))

        test(m"a different message layout has a different fingerprint"):
          pongCodec(t"ping").protocol == codec.protocol

        . assert(_ == false)

        test(m"messages, raw bytes and handshake frames round-trip in order"):
          val (left, right) = Duplex.pair()
          val sender = Channel(codec, left)
          val receiver = Channel(codec, right)
          sender.send(Ping.Hello(t"hi", 3))
          sender.sendRaw(ascii(t"payload"))
          sender.sendHandshake(Data.fill(32) { i => i.toByte }, ascii(t"doc"))
          sender.send(Ping.Count(7))

          val first = receiver.receive()
          val second = receiver.receive()
          val third = receiver.receive()
          val fourth = receiver.receive()

          val raw: List[Byte] = second match
            case Channel.Frame.Raw(data) => bytes(data)
            case _                       => Nil

          val handshake: (Int, List[Byte]) = third match
            case Channel.Frame.Handshake(fingerprint, document) =>
              (fingerprint.length, bytes(document))

            case _ =>
              (0, Nil)

          (first, raw, handshake, fourth)

        . assert: result =>
            result ==
              ( Channel.Frame.Message(Ping.Hello(t"hi", 3)),
                bytes(ascii(t"payload")),
                (32, bytes(ascii(t"doc"))),
                Channel.Frame.Message(Ping.Count(7)) )

        test(m"a large raw frame crosses chunk boundaries intact"):
          val (left, right) = Duplex.pair()
          val sender = Channel(codec, left)
          val receiver = Channel(codec, right)
          val big: Data = Data.fill(300000): i => (i%251).toByte
          sender.sendRaw(big)

          receiver.receive() match
            case Channel.Frame.Raw(data) => data.length == big.length && Channel.same(data, big)
            case _                       => false

        . assert(_ == true)

        test(m"a closed duplex reads as Closed"):
          val (left, right) = Duplex.pair()
          left.close()
          Channel(codec, right).receive()

        . assert(_ == Channel.Frame.Closed)

      suite(m"Blobs"):
        Filing.temporary: scratch =>
          // Each test here is a `check`, which runs inline, not an `assert`, which a runner with
          // workers may defer until after this loan has deleted its directory.
          val root: Text = subdirectory(scratch, t"blobs")

          def put(path: Text, content: Text): Unit =
            val file = java.nio.file.Path.of(root.s, path.s).nn
            java.nio.file.Files.createDirectories(file.getParent.nn)
            java.nio.file.Files.writeString(file, content.s)

          put(t"classes/a/One.class", t"one")
          put(t"classes/b/Two.class", t"two")
          put(t"copy/b/Two.class", t"two")
          put(t"copy/a/One.class", t"one")
          put(t"lib.jar", t"not really a jar")

          def path(relative: Text): Path on Linux = unsafely(t"$root/$relative".as[Path on Linux])

          test(m"digests are Blake3, as 64 hex characters"):
            Blobs.digest(ascii(t"abc"))

          . check(_ == t"6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85")

          test(m"a directory bundles deterministically whatever the order it was written"):
            val (first, _) = unsafely(Blobs.prepare(path(t"classes"), t"classes"))
            val (second, _) = unsafely(Blobs.prepare(path(t"copy"), t"copy"))
            (first.digest == second.digest, first.directory)

          . check(_ == (true, true))

          test(m"a bundle contains every file under its relative path"):
            val (_, data) = unsafely(Blobs.prepare(path(t"classes"), t"classes"))
            val zipfile = unsafely(Zipfile.read(data))
            zipfile.entries.map(_.ref.encode.s.stripPrefix("/")).stdlib.sorted.to(List)

          . check(_ == List("a/One.class", "b/Two.class"))

          test(m"a jar is digested as it is"):
            val (entry, data) = unsafely(Blobs.prepare(path(t"lib.jar"), t"lib.jar"))
            (entry.directory, entry.digest == Blobs.digest(ascii(t"not really a jar")), data.length)

          . check(_ == (false, true, 16))

          test(m"chunks partition the data and an empty blob is one chunk"):
            val data: Data = Data.fill(Blobs.chunk*2 + 5): i => i.toByte
            val chunks = Blobs.chunks(data)
            (chunks.map(_(0)), chunks.map(_(1).length), Blobs.chunks(Data()).size)

          . check(_ == (List(0, Blobs.chunk, Blobs.chunk*2), List(Blobs.chunk, Blobs.chunk, 5), 1))

          test(m"a store keeps what it is given under its digest, and rejects a lie"):
            java.nio.file.Files.createDirectories(java.nio.file.Path.of(root.s, "store"))
            val store = ObjectStore(path(t"store"), t".jar")
            val data = ascii(t"blob")
            val digest = Blobs.digest(data)
            val stored = store.put(digest, data)
            val lied = store.put(t"0"*64, data)
            (stored, lied, store.has(digest), store.missing(List(digest, t"0"*64)))

          . check(_ == (true, false, true, List(t"0"*64)))

          test(m"an assembly stores a blob once its last chunk arrives"):
            val store = ObjectStore(path(t"store"), t".jar")
            val data: Data = Data.fill(3000): i => (i*7).toByte
            val digest = Blobs.digest(data)
            val assembly = Blobs.Assembly(store)
            val first = assembly.receive(digest, Frames.slice(data, 0, 1000), false)
            val second = assembly.receive(digest, Frames.slice(data, 1000, 3000), true)
            (first, second, store.has(digest))

          . check(_ == (Unset, true, true))

      suite(m"Machine"):
        val document: Tel = unsafely(t"""tel 1.0

machine linux-box
  host build.example.org
  port 8091
  identity sha256:${t"ab"*32}
  token not-a-file
  capability linux x86-64
  capability quiet

machine nameless
  port 1

machine mac-mini
  host 10.0.0.7
  host mac-mini.example.org
""".read[Tel])

        val machines: List[Machine] = Machine.parse(document)

        test(m"machine blocks parse, and one without a host is skipped"):
          machines.map(_.name)

        . assert(_ == List(t"linux-box", t"mac-mini"))

        test(m"a machine's fields are read"):
          machines.head.let: machine =>
            ( machine.hosts,
              machine.port,
              machine.identity.let(Peer.render(_)),
              machine.token,
              machine.capabilities )

        . assert: result =>
            result ==
              ( List(t"build.example.org"),
                8091,
                t"sha256:${t"ab"*32}",
                t"not-a-file",
                List(t"linux", t"x86-64", t"quiet") )

        test(m"a missing port takes the tool's default"):
          machines.map(_.portOr(9000))

        . assert(_ == List(8091, 9000))

        test(m"an earlier document overrides a later one by name"):
          val override0: Tel = unsafely(t"tel 1.0\n\nmachine mac-mini\n  host 10.0.0.8\n".read[Tel])
          Machine.resolve(List(override0, document)).map: machine => (machine.name, machine.hosts)

        . assert: result =>
            result ==
              List((t"mac-mini", List(t"10.0.0.8")), (t"linux-box", List(t"build.example.org")))

        test(m"a machine may have several hosts, in the order declared"):
          machines.map(_.hosts)

        . assert(_ == List(List(t"build.example.org"), List(t"10.0.0.7", t"mac-mini.example.org")))

        test(m"hosts are tried nearest first: private and .local, then names, then public ones"):
          Machine.ordered:
            List
              ( t"203.0.113.9", t"build.example.org", t"192.168.1.20", t"2001:db8::1", t"fd00::7",
                t"mac-mini.local", t"10.1.2.3", t"100.119.0.4", t"172.20.0.1", t"172.32.0.1" )

        . assert: result =>
            result ==
              List
                ( t"192.168.1.20", t"fd00::7", t"mac-mini.local", t"10.1.2.3", t"172.20.0.1",
                  t"build.example.org", t"100.119.0.4", t"203.0.113.9", t"2001:db8::1",
                  t"172.32.0.1" )

        test(m"this machine's addresses end with its hostname, and include no loopback address"):
          val addresses = Machine.addresses

          ( addresses.stdlib.lastOption.map(_ == Machine.Identity.local.hostname),
            addresses.exists(_.starts(t"127.")) )

        . assert(_ == (Some(true), false))

        test(m"a token that names no file is the secret itself"):
          Machine.secret(t"not-a-file")

        . assert(_ == t"not-a-file")

        test(m"a token that names a file is the file's trimmed content"):
          Filing.temporary: scratch =>
            val file = java.nio.file.Path.of(scratch.encode.s, "token").nn
            java.nio.file.Files.writeString(file, "  s3cret\n")
            Machine.secret(file.toString.tt)

        . assert(_ == t"s3cret")

        test(m"fingerprints parse in every rendering"):
          val expected: Data = Data.fill(32): i => (i + 1).toByte
          val hex: Text = expected.serialize[Hex]
          val colons: Text = hex.s.toUpperCase.nn.grouped(2).mkString(":").tt

          List(t"sha256:$hex", hex, colons, t"SHA256:$colons", t"sha256:abc")
          . map(Peer.parseFingerprint(_) == Unset)

        . assert(_ == List(false, false, false, false, true))

      suite(m"A machine's identity"):
        // A daemon and the hub it starts each reach for the identity and the token as they
        // start, which on a machine with neither is in the same moment.
        test(m"processes which make the identity and the token at once all have the one"):
          Filing.temporary: scratch =>
            val state: Text = subdirectory(scratch, t"state")
            val config: Text = subdirectory(scratch, t"config")
            val runtime: String = java.lang.System.getProperty("java.home").nn + "/bin/java"

            val classpath: String =
              pyrocosm.classpath(Optional(IdentityProbe.getClass.getClassLoader.nn))
              . join(java.io.File.pathSeparator.nn.tt).s

            val processes: List[java.lang.Process] = List(1, 2, 3, 4).map: _ =>
              val builder = ProcessBuilder(runtime, "-cp", classpath, "pyrocosm.IdentityProbe")
              builder.environment.nn.put("XDG_STATE_HOME", state.s)
              builder.environment.nn.put("XDG_CONFIG_HOME", config.s)
              builder.redirectError(ProcessBuilder.Redirect.DISCARD)
              builder.start().nn

            // What each says is the last line it prints.
            val said: List[Text] = processes.map: process =>
              val output: String = String(process.getInputStream.nn.readAllBytes(), "UTF-8")
              process.waitFor()
              output.trim.nn.linesIterator.toList.lastOption.getOrElse("").trim.nn.tt

            given Environment = name =>
              if name == t"XDG_STATE_HOME" then state
              else if name == t"XDG_CONFIG_HOME" then config
              else Unset

            // What is kept, as a process which comes to it afterwards finds it.
            val fingerprint: Text =
              safely(Peer.identity).let(_.fingerprint.serialize[Hex]).or(t"none")

            val kept: Text = t"$fingerprint ${Peer.token.or(t"none")}"

            (said.to[Set].to[List].join(t" | "), kept)

        . assert: (said, kept) =>
            said == kept && !kept.contains(t"none")

      suite(m"Peer"):
        Filing.temporary: scratch =>
          // Each test here is a `check`, which runs inline, not an `assert`, which a runner with
          // workers may defer until after this loan has deleted its directory.
          val state: Text = subdirectory(scratch, t"state")
          val config: Text = subdirectory(scratch, t"config")

          given Environment = name =>
            if name == t"XDG_STATE_HOME" then state
            else if name == t"XDG_CONFIG_HOME" then config
            else Unset

          val identity: Peer.Identity = unsafely(Peer.identity)
          val token: Text = Peer.token.or(t"")

          test(m"an identity is generated once and read back thereafter"):
            val again = unsafely(Peer.identity)

            ( identity.fingerprint.length,
              Channel.same(again.fingerprint, identity.fingerprint),
              token.s.length )

          . check(_ == (32, true, 64))

          // A worker that echoes each message's text back, reversed, until the client closes.
          def echo(session: Peer.Session[Ping]): Unit =
            def recur(): Unit = session.receive() match
              case Channel.Frame.Message(Ping.Hello(text, count)) =>
                session.send(Ping.Hello(text.s.reverse.tt, count + 1))
                recur()

              case Channel.Frame.Raw(data) =>
                session.sendRaw(data)
                recur()

              case _ =>
                ()

            recur()

          val idle: () => Optional[Text] = () => Unset
          val busy: () => Optional[Text] = () => Peer.Refusal.busy

          def worker(gate: () => Optional[Text]): Peer.Listener[Ping] =
            Peer.Listener(t"demo", t"1.0", codec, token, identity, List(t"quiet"), gate)(echo)

          def machine(fingerprint: Data, secret: Text, port: Int): Machine =
            Machine(t"worker", List(t"127.0.0.1"), port, fingerprint, secret, Nil)

          def serving[result](listener: Peer.Listener[Ping])(block: Int => result): result =
            import threads.platformThreads

            supervise:
              val port: Int = Port[Tcp]().number
              val task = async(listener.serve(port))

              // Until the listener has bound its port: a fixed pause races the bind on a loaded
              // machine, and a caller arriving first is told `unreachable`, not `refused`.
              def bound(attempts: Int): Unit =
                val accepted: Boolean =
                  try
                    val socket = java.net.Socket("127.0.0.1", port)
                    socket.close()
                    true
                  catch case _: Exception => false

                if !accepted && attempts > 0 then
                  Thread.sleep(100)
                  bound(attempts - 1)

              bound(50)

              try block(port) finally
                listener.stop()
                safely(task.await())

          test(m"a pinned client with the right token is welcomed and exchanges messages"):
            serving(worker(idle)): port =>
              unsafely:
                val target = machine(identity.fingerprint, token, port)

                Peer.connect(target, t"demo", t"1.0", codec, 1): session =>
                  session.send(Ping.Hello(t"abc", 1))
                  val reply = session.receive()
                  session.sendRaw(ascii(t"raw"))

                  val echoed = session.receive() match
                    case Channel.Frame.Raw(data) => bytes(data)
                    case _                       => Nil

                  ( reply,
                    echoed,
                    session.peer.tool,
                    session.peer.capabilities,
                    session.peer.identity.cores > 0 )

          . assert: result =>
              result ==
                ( Channel.Frame.Message(Ping.Hello(t"cba", 2)),
                  bytes(ascii(t"raw")),
                  t"demo",
                  List(t"quiet"),
                  true )

          test(m"a wrong token is refused"):
            serving(worker(idle)): port =>
              try
                val target = machine(identity.fingerprint, t"wrong", port)
                unsafely(Peer.connect(target, t"demo", t"1.0", codec, 1) { _ => t"welcomed" })
              catch case error: Peer.Error => error.reason match
                case Peer.Error.Reason.Refused(reason) => reason
                case other                             => other.toString.tt

          . check(_ == Peer.Refusal.token)

          test(m"a busy worker refuses"):
            serving(worker(busy)): port =>
              try
                val target = machine(identity.fingerprint, token, port)
                unsafely(Peer.connect(target, t"demo", t"1.0", codec, 1) { _ => t"welcomed" })
              catch case error: Peer.Error => error.reason match
                case Peer.Error.Reason.Refused(reason) => reason
                case other                             => other.toString.tt

          . check(_ == Peer.Refusal.busy)

          test(m"another tool's protocol is refused"):
            serving(worker(idle)): port =>
              try
                val target = machine(identity.fingerprint, token, port)
                val pong = pongCodec(t"pong")
                unsafely(Peer.connect(target, t"demo", t"1.0", pong, 1) { _ => t"welcomed" })
              catch case error: Peer.Error => error.reason match
                case Peer.Error.Reason.Refused(reason) => reason
                case other                             => other.toString.tt

          . check(_ == Peer.Refusal.protocol)

          test(m"a client pinning the wrong identity cannot connect"):
            serving(worker(idle)): port =>
              val wrong: Data = Data.fill(32): i => i.toByte

              val target = machine(wrong, token, port)

              try unsafely(Peer.connect(target, t"demo", t"1.0", codec, 1) { _ => t"welcomed" })
              catch case error: Peer.Error => error.reason match
                case Peer.Error.Reason.Unreachable(_) => t"unreachable"
                case other                            => other.toString.tt

          . check(_ == t"unreachable")

          test(m"a machine declaring no identity is refused before connecting"):
            try
              val target = Machine(t"x", List(t"127.0.0.1"), 1, Unset, token, Nil)
              unsafely(Peer.connect(target, t"demo", t"1.0", codec, 1) { _ => t"welcomed" })
            catch case error: Peer.Error => error.reason match
              case Peer.Error.Reason.NoIdentity(name) => name
              case other                              => other.toString.tt

          . check(_ == t"x")

          // An address in TEST-NET-1 (RFC 5737), which nothing answers, listed first and on a
          // private network, so that it is tried first: the connection is made to the next.
          test(m"an address which never answers does not keep the connection from the next"):
            serving(worker(idle)): port =>
              val hosts = List(t"10.255.255.1", t"127.0.0.1")
              val machine = Machine(t"worker", hosts, port, identity.fingerprint, token, Nil)
              val started: Instant over Unix = now()
              val address = unsafely(Peer.connect(machine, t"demo", t"1.0", codec, 1)(_.address))
              (address, now() - started < 5.0*Second)

          . check(_ == (t"127.0.0.1", true))

          test(m"a machine none of whose addresses answers is unreachable"):
            val port: Int = Port[Tcp]().number

            val machine =
              Machine(t"nowhere", List(t"127.0.0.1"), port, identity.fingerprint, token, Nil)

            try unsafely(Peer.connect(machine, t"demo", t"1.0", codec, 1) { _ => t"welcomed" })
            catch case error: Peer.Error => error.reason match
              case Peer.Error.Reason.Unreachable(name) => name
              case other                               => other.toString.tt

          . check(_ == t"nowhere")

          def invitation(lifetime: Duration = 60.0*Second, tool: Text = t"demo"): Invitation =
            unsafely(Peer.invite(tool, 1, lifetime))

          test(m"an invitation survives being written as one word"):
            val original = invitation()
            val word = Invitation.encode(original)
            val read = unsafely(Invitation.parse(word))

            // A fingerprint is bytes, which compare by reference, so the rest are compared alone.
            val none: Data = Data()

            val same: Boolean =
              read.copy(identity = none) == original.copy(identity = none) &&
                Channel.same(read.identity, original.identity)

            (same, word.cut(t" ").stdlib.length, word.length < 400)

          . check(_ == (true, 1, true))

          test(m"an invitation names this machine, its addresses and its certificate"):
            val made = invitation()

            ( made.name,
              made.hosts == Machine.addresses,
              Channel.same(made.identity, identity.fingerprint),
              made.token.length )

          . check(_ == (Machine.Identity.local.hostname, true, true, 64))

          test(m"a word which is not an invitation is refused"):
            capture[Invitation.Error](Invitation.parse(t"hello")).reason

          . check(_ == Invitation.Error.Reason.Malformed)

          test(m"an expired invitation is refused"):
            val word = Invitation.encode(invitation(lifetime = -1.0*Second))
            capture[Invitation.Error](Invitation.parse(word)).reason

          . check(_ == Invitation.Error.Reason.Expired)

          // Joining over a real connection: the token the invitation carried admits the joiner
          // once, and is exchanged for one of its own, which goes on admitting it until it is
          // revoked.
          def joining(name: Text, made: Invitation, port: Int): Optional[Machine] =
            val machine = made.copy(port = port, hosts = List(t"127.0.0.1"))
            safely(unsafely(Peer.join(machine, name, t"demo", t"1.0", codec) { _ => () })(0))

          test(m"an invitation admits its bearer once, and is exchanged for a token of its own"):
            serving(worker(idle)): port =>
              val made = invitation()
              val joined: Optional[Machine] = joining(t"inviter", made, port)
              val again: Optional[Machine] = joining(t"inviter2", made, port)

              val reconnected: Optional[Text] = joined.let: machine =>
                safely:
                  unsafely(Peer.connect(machine, t"demo", t"1.0", codec, 1) { _ => t"welcomed" })

              val exchanged: Boolean = joined.let(_.token).let(Machine.secret(_)) != made.token
              (joined.present, again.absent, reconnected, exchanged)

          . check(_ == (true, true, t"welcomed", true))

          test(m"an invitation used already is refused as used"):
            serving(worker(idle)): port =>
              val made = invitation().copy(port = port, hosts = List(t"127.0.0.1"))
              joining(t"first", made, port)

              capture[Invitation.Error]:
                Peer.join(made, t"second", t"demo", t"1.0", codec) { _ => () }

              . reason

          . check(_ == Invitation.Error.Reason.Used)

          test(m"a joined machine is declared in the shared file, with all its hosts"):
            val shared: Optional[Tel] = Machine.shared
            shared.let(Machine.parse(_).filter(_.name == t"inviter").map(_.hosts))

          . check(_ == List(List(t"127.0.0.1")))

          test(m"joining again under the same name replaces the declaration"):
            serving(worker(idle)): port =>
              joining(t"inviter", invitation(), port)
              Machine.shared.let(Machine.parse(_).stdlib.count(_.name == t"inviter"))

          . check(_ == 1)

          test(m"an invitation to another tool is refused before connecting"):
            val made = invitation(tool = t"other")

            capture[Invitation.Error]:
              Peer.join(made, t"x", t"demo", t"1.0", codec) { _ => () }

            . reason

          . check(_ == Invitation.Error.Reason.Tool(t"other"))

          test(m"a machine admitted by invitation is listed, and once revoked is refused"):
            serving(worker(idle)): port =>
              val joined: Optional[Machine] = joining(t"revocable", invitation(), port)
              val listed: Boolean = Peer.peers.exists(_(1) == t"demo")
              val revoked: Int = Peer.revoke(Machine.Identity.local.hostname, t"demo")

              val after: Text = joined.lay(t"not joined"): machine =>
                try unsafely(Peer.connect(machine, t"demo", t"1.0", codec, 1) { _ => t"welcomed" })
                catch case error: Peer.Error => error.reason match
                  case Peer.Error.Reason.Refused(reason) => reason
                  case other                             => other.toString.tt

              (listed, revoked >= 1, after)

          . check(_ == (true, true, Peer.Refusal.token))

// Counts the outcomes for the summary line. A class rather than local `var's, because the event
// sink is a pure `TestEvent -> Unit` and may capture nothing tracked.
private final class Tally:
  private var passes: Int = 0
  private var failures: Int = 0
  def passed: Int = passes
  def failed: Int = failures
  def record(pass: Boolean): Unit = if pass then passes += 1 else failures += 1
