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

import java.util.concurrent as juc
import java.util.concurrent.atomic as juca

import soundness.*

import proscenium.List

// What one end of a link hears, read on a thread of its own, so that a test which hears
// nothing fails, and does not wait for ever.
class Hearing(liaison: Liaison):
  private val queue: juc.LinkedBlockingQueue[Liaison.Parcel] = juc.LinkedBlockingQueue()

  // A beat is never passed on, so this one stands for the link's having closed.
  private val last: Liaison.Parcel = Liaison.Parcel(Counsel.Beat(-1L))

  private val thread: Thread = Thread(new Runnable:
    def run(): Unit =
      var reading: Boolean = true

      while reading do liaison.receive() match
        case parcel: Liaison.Parcel => queue.put(parcel)

        case _ =>
          queue.put(last)
          reading = false)

  thread.setDaemon(true)
  thread.start()

  // The next thing heard, within five seconds; nothing if nothing came, or the link closed.
  def next(): Optional[Liaison.Parcel] =
    Optional(queue.poll(5L, juc.TimeUnit.SECONDS)).let: parcel =>
      if parcel eq last then Unset else parcel

  def message(): Optional[Counsel] = next().let(_.message)

  // Whether the next thing heard, within five seconds, is that the link has closed.
  def ended(): Boolean = Optional(queue.poll(5L, juc.TimeUnit.SECONDS)).lay(false)(_ eq last)

// A link's carrier which says what it was made to say, and then that it has closed.
class Canned(frames: List[Liaison.Frame]) extends Liaison.Carrier:
  private val queue: juc.LinkedBlockingQueue[Liaison.Frame] = juc.LinkedBlockingQueue()
  val closed: juca.AtomicBoolean = juca.AtomicBoolean(false)

  frames.each(queue.put(_))
  queue.put(Liaison.Frame.Closed)

  def send(document: Data): Unit = ()
  def send(document: Data, raw: Data): Unit = ()
  def more(raw: Data): Unit = ()
  def receive(): Liaison.Frame = Optional(queue.poll()).or(Liaison.Frame.Closed)
  def close(): Unit = closed.set(true)

// The vocabulary of the language server (doc/lsp.md §4): that each message of the channel, and
// each payload, is read as it was written; and the link the messages are said over (§3.4).
object CounselTests extends Suite(m"Pyrocosm counsel tests"):
  private def sent(message: Counsel): Optional[Counsel] =
    Counsels.write(message, Counsels.acceptance).let(Counsels.read(_))

  private val edits: List[Edit] = List(Edit(7, 10, t"Two"), Edit(0, 0, t"// one\n"))

  private val interest: Interest =
    Interest(t"textDocument/documentSymbol", t"primary", List(t"scala"), Nil, false, 200)

  private val configured: Counsel =
    Counsel.Configured
      ( session   = t"brave-otter",
        path      = t"/work/example/src/core/example.One.scala",
        build     = t"/work/example",
        module    = t"example/core",
        universe  = t"main",
        compiler  = t"3.11.0",
        release   = t"21",
        options   = List(t"-experimental", t"-Yexplicit-nulls"),
        classpath = List(t"/cache/a.jar", t"/cache/b.jar"),
        sources   = List(t"/work/example/src/core/example.One.scala"),
        output    = Unset,
        ready     = true,
        stamp     = t"5f2a" )

  private val elsewhere: Bearing =
    Bearing(t"/work/example/src/core/example.Two.scala", t"defined here", line = 4)

  private val registered: Counsel =
    Counsel.Register(t"fever", t"0.9.0", List(t"fever", t"lsp"), List(interest, interest))

  private val hinted: Findings = Findings(List(finding, finding.copy(gravity = Gravity.Hint)))

  private val detail: List[Block] =
    List(Block.Paragraph(Inline.text(t"Not found: ")), Block.Paragraph(Inline.text(t"nme")))

  private val path: Text = t"/work/example/src/core/example.One.scala"
  private val source: Text = t"package example\n\nobject One:\n  val π = \"𝔘\"\n"
  private val shut: Counsel = Counsel.Closed(t"brave-otter", path)
  private val saved: Counsel = Counsel.Saved(t"brave-otter", path, 3, t"5f2a")
  private val junk: Data = t"not a document".sysData

  private val outline: Symbols =
    Symbols
      ( List
          ( Landmark(0, t"example", Sort.Package, 0, 80, 8, 15),
            Landmark(1, t"Colour", Sort.Enum, 17, 80, 22, 28, 0, t"derives Eq", t"example.Colour"),
            Landmark(2, t"Red", Sort.EnumCase, 40, 43, 40, 43, 1, key = t"example.Colour.Red"),
            Landmark(3, t"Shade", Sort.OpaqueType, 50, 70, 62, 67, 1, deprecated = true),
            Landmark(4, t"T", Sort.TypeParameter, 68, 69, 68, 69, 3) ) )

  private val folds: Folds =
    Folds
      ( List
          ( Fold(0, 12, Folding.Comment), Fold(13, 60, Folding.Imports),
            Fold(61, 90, Folding.Region) ) )

  private val chains: Chains =
    Chains(List(Nest(List(Extent(4, 7), Extent(0, 20), Extent(0, 90))), Nest(Nil)))

  private val greet: Subject =
    Subject(0, Sort.Def, Role.Use, t"example.One.greet", t"3fa9c2d1", start = 120, end = 125)

  private val local: Subject = Subject(1, Sort.Val, Role.Definition, name = t"count")

  private val hover: Hover =
    Hover
      ( List(greet), t"def greet(name: Text): Text", t"Text", 120, 125, t"example/core" )

  private val sites: Sites =
    Sites
      ( List(greet, local),
        List
          ( Site(0, 40, 90, 44, 49, t"/work/example/src/core/example.Two.scala", digest = t"5f2a"),
            Site(1, 10, 25, 14, 19),
            Site(0, url = t"https://example.com/api/example.One") ),
        120,
        125 )

  private val marks: Marks =
    Marks(List(Mark(14, 19, Access.Write), Mark(60, 65, Access.Read), Mark(80, 85)))

  private val candidates: Candidates =
    Candidates
      ( start      = 130,
        end        = 132,
        partial    = true,
        candidates =
          List
            ( Candidate
                ( label     = t"greet",
                  sort      = Sort.Def,
                  insert    = t"greet($$1)",
                  rank      = 0,
                  ordinal   = 0,
                  signature = t"(name: Text): Text",
                  key       = t"example.One.greet",
                  overload  = t"3fa9c2d1",
                  snippet   = true,
                  imports   = List(Edit(16, 16, t"import example.One.greet\n")),
                  reference = t"c0" ),
              Candidate(t"given", Sort.Given, t"given", 1, deprecated = true, filter = t"giv") ),
        subjects   = List(greet),
        receiver   = 0,
        importsAt  = 16 )

  private val alternatives: Alternatives =
    Alternatives
      ( List(greet, greet.copy(ordinal = 1, overload = t"77b0e4aa")),
        List
          ( Alternative(0, t"greet(name: Text): Text", List(Slot(t"name", 6, 16))),
            Alternative
              ( 1,
                t"greet(name: Text, loud: Boolean): Text",
                List(Slot(t"name", 6, 16), Slot(t"loud", 18, 31)) ),
            Alternative(1, t"greet(): Text", Nil) ),
        1,
        1 )

  private val inlays: Inlays =
    Inlays
      ( List(greet),
        List
          ( Inlay(19, t": Text", t"type", ordinal = 0, reference = t"h0"),
            Inlay(126, t"name = ", t"parameter", true) ) )

  private val quads: Array[Int] =
    Array.gather[Int]: quads =>
      val numbers: List[Int] =
        List(0, 7, 0, 0, 8, 7, 9, 1, 300, 1, 2, -2147483648, 70000, 65536, 24, 131073)

      numbers.each(quads.add(_))

  private def numbered(numbers: Optional[Array[Int]]): Optional[scala.List[Int]] =
    numbers.let: numbers => scala.List.tabulate(numbers.length)(numbers.readUnchecked(_))

  private def opened(size: Optional[Int]): Counsel =
    Counsel.Opened(t"brave-otter", path, t"scala", 1, size)

  private def finding: Finding =
    Finding
      ( gravity  = Gravity.Error,
        message  = t"Not found: nme",
        start    = 120,
        end      = 123,
        code     = t"↯/p.1.7",
        unused   = true,
        bearings = List(elsewhere),
        within   = t"example.One.greet" )

  def run(): Unit =
    suite(m"The channel's messages"):
      test(m"a document which is opened says its kind, its version and how long its text is"):
        sent(Counsel.Opened(t"brave-otter", t"/work/One.scala", t"scala", 1, 2048))

      . assert(_ == Counsel.Opened(t"brave-otter", t"/work/One.scala", t"scala", 1, 2048))

      test(m"a change has its edits, in order, each with its text"):
        sent(Counsel.Changed(t"brave-otter", t"/work/One.scala", 2, edits))

      . assert(_ == Counsel.Changed(t"brave-otter", t"/work/One.scala", 2, edits))

      test(m"a change sent to an observer which takes no text has no edits"):
        sent(Counsel.Changed(t"brave-otter", t"/work/One.scala", 2, Nil))

      . assert(_ == Counsel.Changed(t"brave-otter", t"/work/One.scala", 2, Nil))

      test(m"a save and a close name their document"):
        ( sent(Counsel.Saved(t"brave-otter", t"/work/One.scala", 3, t"9c1d")),
          sent(Counsel.Closed(t"brave-otter", t"/work/One.scala")) )

      . assert:
          _ ==
            ( Counsel.Saved(t"brave-otter", t"/work/One.scala", 3, t"9c1d"),
              Counsel.Closed(t"brave-otter", t"/work/One.scala") )

      test(m"a configuration has its lists, and an output which is not given is not"):
        sent(configured)

      . assert(_ == configured)

      test(m"a request has a basis which is a version, or one which is a digest"):
        val path = t"/work/One.scala"
        val folds = t"textDocument/foldingRange"
        val versioned = Counsel.Ask(t"q1", folds, t"brave-otter", path, 4, Unset, 200, Unset)
        val saved = Counsel.Ask(t"q2", folds, t"brave-otter", path, Unset, t"9c1d", 500, 12)

        (sent(versioned) == versioned, sent(saved) == saved)

      . assert(_ == (true, true))

      test(m"a registration has the command which starts the tool, and each interest"):
        sent(registered)

      . assert(_ == registered)

      test(m"a level names its grade"):
        sent(Counsel.Level(t"brave-otter", t"/work/One.scala", Grade.Typer, 7))

      . assert(_ == Counsel.Level(t"brave-otter", t"/work/One.scala", Grade.Typer, 7))

      test(m"an answer, a failure and a progress bear the request's id"):
        ( sent(Counsel.Answer(t"q1", 4, Unset, 96)), sent(Counsel.Failed(t"q1", t"stale", t"")),
          sent(Counsel.Progress(t"q1", 500, t"typing")), sent(Counsel.Cancel(t"q1")) )

      . assert:
          _ ==
            ( Counsel.Answer(t"q1", 4, Unset, 96), Counsel.Failed(t"q1", t"stale", t""),
              Counsel.Progress(t"q1", 500, t"typing"), Counsel.Cancel(t"q1") )

      test(m"a slice of the saved text is published with no session"):
        sent(Counsel.Publish(Unset, t"/work/One.scala", Grade.Full, Unset, t"9c1d", 300))

      . assert(_ == Counsel.Publish(Unset, t"/work/One.scala", Grade.Full, Unset, t"9c1d", 300))

      test(m"an activity, a notice and a beat"):
        ( sent(Counsel.Activity(t"build-3", t"Building example/core", Unset, t"compiling", false)),
          sent(Counsel.Notice(t"warning", t"Fume is not running", true)), sent(Counsel.Beat(12L)) )

      . assert:
          _ ==
            ( Counsel.Activity(t"build-3", t"Building example/core", Unset, t"compiling", false),
              Counsel.Notice(t"warning", t"Fume is not running", true), Counsel.Beat(12L) )

      test(m"an acceptance names the channel's one form, and survives being sent"):
        val offered = Counsels.offered(Counsels.offer).or(panic(m"the offer is no acceptance"))

        ( Counsels.acceptance.alternatives.stdlib.length,
          summon[Tel.Acceptance is Discernible].equal(offered, Counsels.acceptance) )

      . assert(_ == (1, true))

      test(m"a message is not an acceptance, and is not taken for one"):
        Counsels.write(Counsel.Beat(1L), Counsels.acceptance).let(Counsels.offered(_))

      . assert(_ == Unset)

      test(m"what is no message is read as none"):
        Counsels.read(t"not a document".sysData)

      . assert(_ == Unset)

    suite(m"Payloads"):
      test(m"a slice is read as it was written: each finding, its place and what it bears on"):
        Counsels.findings(Counsels.payload(hinted))

      . assert(_ == hinted)

      test(m"a finding's detail is blocks, as the tools make them for a terminal or a page"):
        val marked = finding.copy(detail = detail)
        Counsels.findings(Counsels.payload(Findings(List(marked)))).let(_.findings.map(_.detail))

      . assert(_ == List(detail))

      test(m"a slice with no findings, which withdraws what was published, is read as one"):
        Counsels.findings(Counsels.payload(Findings(Nil)))

      . assert(_ == Findings(Nil))

      test(m"what is no slice is read as none"):
        Counsels.findings(t"not a document".sysData)

      . assert(_ == Unset)

    suite(m"The payloads of the parse"):
      test(m"an outline is read as it was written: each symbol, its parent, sort and address"):
        Counsels.symbols(Counsels.payload(outline))

      . assert(_ == outline)

      test(m"a sort of two words is one word on the wire, with a hyphen"):
        (Counsels.word(Sort.EnumCase), Counsels.word(Sort.TypeParameter), Counsels.word(Grade.Full))

      . assert(_ == (t"enum-case", t"type-parameter", t"full"))

      test(m"folds are read as they were written, each with what it is of"):
        Counsels.folds(Counsels.payload(folds))

      . assert(_ == folds)

      test(m"the offsets a selection is asked about, and none"):
        ( Counsels.offsets(Counsels.payload(Offsets(List(4, 70, 0)))),
          Counsels.offsets(Counsels.payload(Offsets(Nil))) )

      . assert(_ == (Offsets(List(4, 70, 0)), Offsets(Nil)))

      test(m"a chain for each offset, the innermost extent first, and one which is empty"):
        Counsels.chains(Counsels.payload(chains))

      . assert(_ == chains)

      test(m"the part of the tokens wanted, and all of them"):
        ( Counsels.portion(Counsels.payload(Portion(10, 400, t"a81c"))),
          Counsels.portion(Counsels.payload(Portion())) )

      . assert(_ == (Portion(10, 400, t"a81c"), Portion()))

      test(m"what is said of the tokens which follow"):
        Counsels.tokens(Counsels.payload(Tokens(t"a81d", 4)))

      . assert(_ == Tokens(t"a81d", 4))

      test(m"tokens are integers, four bytes each, and are read as they were written"):
        val bulk: Data = Counsels.bulk(quads)
        (bulk.length, numbered(Counsels.numbers(bulk)) == numbered(quads))

      . assert(_ == (64, true))

      test(m"what is not whole integers is not tokens"):
        Counsels.numbers(t"seven..".sysData)

      . assert(_ == Unset)

      test(m"one payload is not read as another"):
        Counsels.folds(Counsels.payload(outline))

      . assert(_ == Unset)

      test(m"a refresh, and an answer which announces a second frame, are read as written"):
        ( sent(Counsel.Refresh(t"tokens", t"brave-otter", path)),
          sent(Counsel.Refresh(t"lenses", Unset, Unset)),
          sent(Counsel.Answer(t"7", 3, Unset, 12, 64)) )

      . assert:
          _ == ( Counsel.Refresh(t"tokens", t"brave-otter", path),
                 Counsel.Refresh(t"lenses", Unset, Unset), Counsel.Answer(t"7", 3, Unset, 12, 64) )

      test(m"a tool's asking for a document to be opened to it again is read as written"):
        sent(Counsel.Reopen(t"brave-otter", path))

      . assert(_ == Counsel.Reopen(t"brave-otter", path))

    suite(m"The payloads of the typer"):
      test(m"a subject has its address and which declaration it is, or only its name"):
        Counsels.hover(Counsels.payload(Hover(List(greet, local)))).let(_.subjects)

      . assert(_ == List(greet, local))

      test(m"a role and an access are each one word on the wire"):
        (Counsels.word(Role.Definition), Counsels.word(Role.Use), Counsels.word(Access.Plain))

      . assert(_ == (t"definition", t"use", t"plain"))

      test(m"the offset asked about, and which definition is wanted of it"):
        ( Counsels.spot(Counsels.payload(Spot(123))),
          Counsels.spot(Counsels.payload(Spot(123, t"typeDefinition"))) )

      . assert(_ == (Spot(123), Spot(123, t"typeDefinition")))

      test(m"what is at an offset is read as it was written, and so is nothing's being there"):
        (Counsels.hover(Counsels.payload(hover)), Counsels.hover(Counsels.payload(Hover(Nil))))

      . assert(_ == (hover, Hover(Nil)))

      test(m"where a symbol is defined: in another file, in the document, and on a page"):
        Counsels.sites(Counsels.payload(sites))

      . assert(_ == sites)

      test(m"each place a symbol is named, and how it is used there"):
        (Counsels.marks(Counsels.payload(marks)), Counsels.marks(Counsels.payload(Marks(Nil))))

      . assert(_ == (marks, Marks(Nil)))

      test(m"a prompt says what asked, and one which says nothing more was asked by the user"):
        ( Counsels.prompt(Counsels.payload(Prompt(132, t".", false))),
          Counsels.prompt(Counsels.payload(Prompt(132, again = true))) )

      . assert(_ == (Prompt(132, t".", false, false), Prompt(132, Unset, true, true)))

      test(m"candidates are read as they were written, each with the edits which import it"):
        Counsels.candidates(Counsels.payload(candidates))

      . assert(_ == candidates)

      test(m"a candidate is asked about by its reference"):
        Counsels.pick(Counsels.payload(Pick(t"c0")))

      . assert(_ == Pick(t"c0"))

      test(m"the declarations a call may be of, each with its parameters, and one with none"):
        Counsels.alternatives(Counsels.payload(alternatives))

      . assert(_ == alternatives)

      test(m"what is shown but not written is read as it was written"):
        Counsels.inlays(Counsels.payload(inlays))

      . assert(_ == inlays)

      test(m"and more of it, in parts, with where what a part names is defined, and an edit"):
        val named: Subject = Subject(0, Sort.Class, Role.Use, t"gossamer.Text")

        val inlaid: Inlaid =
          Inlaid
            ( List(named),
              List(Part(t": "), Part(t"Text", 0)),
              List(Site(0, 4, 20, 10, 14, t"/work/gossamer.Text.scala", Unset, t"a81d")),
              List(Edit(19, 19, t": Text")) )

        Counsels.inlaid(Counsels.payload(inlaid)) == inlaid

      . assert(_ == true)

      test(m"one of the typer's payloads is not read as another"):
        (Counsels.sites(Counsels.payload(hover)), Counsels.marks(Counsels.payload(candidates)))

      . assert(_ == (Unset, Unset))

    suite(m"The legend"):
      test(m"a token is a word, a name of which no more is known, or a sort of symbol"):
        ( Legend.kinds.stdlib.length, Legend.kind(t"keyword"), Legend.kind(t"typal"),
          Legend.kind(Sort.Package) )

      . assert(_ == (25, 0, 7, 8))

      test(m"a test and a suite are sorts of symbol, and not kinds of token"):
        ( Legend.kind(Sort.Test), Legend.kind(Sort.Suite), Legend.kind(Sort.EnumCase),
          Legend.kind(Sort.Field) )

      . assert(_ == (Unset, Unset, 13, 24))

      test(m"a keyword is a sort of what may be written, and the first kind of token"):
        val word: Candidate = Candidate(t"match", Sort.Keyword, t"match", 0)
        val sent: Data = Counsels.payload(Candidates(0, 1, false, List(word)))

        ( Legend.kind(Sort.Keyword), Legend.sorts.has(Sort.Keyword),
          Counsels.candidates(sent).let(_.candidates.map(_.sort)) )

      . assert(_ == (0, false, List(Sort.Keyword)))

      test(m"a modifier is a bit, and there are no more than an integer has"):
        ( Legend.modifiers.stdlib.length, Legend.bit(t"definition"), Legend.bit(t"capture"),
          Legend.bit(t"library"), Legend.bit(t"private") )

      . assert(_ == (18, 1, 2, 131072, Unset))

    suite(m"A link"):
      test(m"an answer bears a payload and a second frame, and announces the length of each"):
        val (near, far) = Liaison.pair()
        val hearing: Hearing = Hearing(far)
        val said: Data = Counsels.payload(Tokens(t"a81d", 4))
        near.post(Counsel.Answer(t"7", 3, Unset, Unset), said, Counsels.bulk(quads))
        near.post(saved, Unset, Counsels.bulk(quads))
        val heard: Optional[Liaison.Parcel] = hearing.next()
        val after: Optional[Liaison.Parcel] = hearing.next()
        near.close()

        ( heard.let(_.message), heard.let(_.payload).let(Counsels.tokens(_)),
          numbered(heard.let(_.bulk).let(Counsels.numbers(_))) == numbered(quads), after )

      . assert:
          _ == ( Counsel.Answer(t"7", 3, Unset, Counsels.payload(Tokens(t"a81d", 4)).length, 64),
                 Tokens(t"a81d", 4), true, Liaison.Parcel(saved) )

      test(m"a second frame is borne without a payload before it"):
        val (near, far) = Liaison.pair()
        near.post(Counsel.Answer(t"7", 3, Unset, Unset), Unset, Counsels.bulk(quads))
        val heard: Optional[Liaison.Parcel] = Hearing(far).next()
        near.close()
        (heard.let(_.message), heard.let(_.payload), heard.let(_.bulk).let(_.length))

      . assert(_ == (Counsel.Answer(t"7", 3, Unset, Unset, 64), Unset, 64))

      test(m"what one end says the other hears"):
        val (near, far) = Liaison.pair()
        near.post(shut)
        val heard: Optional[Counsel] = Hearing(far).message()
        near.close()
        heard

      . assert(_ == shut)

      test(m"a payload follows the message which announces it, which is made to say its length"):
        val (near, far) = Liaison.pair()
        near.post(opened(Unset), Counsels.payload(source))
        val heard: Optional[Liaison.Parcel] = Hearing(far).next()
        near.close()
        (heard.let(_.message), heard.let(_.payload).let(Counsels.text(_)))

      . assert(_ == (opened(Counsels.payload(source).length), source))

      test(m"a message which says it has a payload, and is given none, is said without one"):
        val (near, far) = Liaison.pair()
        near.post(opened(99))
        val heard: Optional[Liaison.Parcel] = Hearing(far).next()
        near.close()
        (heard.let(_.message), heard.let(_.payload))

      . assert(_ == (opened(Unset), Unset))

      test(m"a payload given to a message which bears none is not said"):
        val (near, far) = Liaison.pair()
        val hearing: Hearing = Hearing(far)
        near.post(shut, Counsels.payload(source))
        near.post(saved)
        val heard = (hearing.next(), hearing.next())
        near.close()
        heard

      . assert(_ == (Liaison.Parcel(shut), Liaison.Parcel(saved)))

      test(m"what is said is heard in the order it was said, from either end"):
        val (near, far) = Liaison.pair()
        val hearing: Hearing = Hearing(far)
        val back: Hearing = Hearing(near)
        val count: scala.List[Int] = scala.List.range(0, 500)
        count.foreach: number => near.post(Counsel.Cancel(number.toString.tt))
        far.post(saved)
        val heard: scala.List[Optional[Counsel]] = count.map { _ => hearing.message() }
        val answer: Optional[Counsel] = back.message()
        near.close()
        (heard == count.map { number => Counsel.Cancel(number.toString.tt) }, answer)

      . assert(_ == (true, saved))

      test(m"a document's text is read as it was written, with what is beyond the basic plane"):
        Counsels.text(Counsels.payload(source))

      . assert(_ == source)

      test(m"a surrogate with no partner moves no offset after it"):
        val lone: Text = "val a = '\ud835'; val b = 1".tt
        val read: Text = Counsels.text(Counsels.payload(lone))
        (read.s.length == lone.s.length, read.s.indexOf("b") == lone.s.indexOf("b"))

      . assert(_ == (true, true))

      test(m"closing one end closes the other, and nothing more is said at either"):
        val (near, far) = Liaison.pair()
        val hearing: Hearing = Hearing(far)
        near.close()
        val ended: Boolean = hearing.ended()
        (ended, near.open, far.open, near.post(shut), far.post(shut))

      . assert(_ == (true, false, false, false, false))

      test(m"an end which hears nothing for too long gives the link up"):
        val (near, far) = Liaison.pair(patience = 200L)
        var waits: Int = 0

        while near.open && waits < 60 do
          Thread.sleep(50L)
          waits += 1

        (near.open, far.open)

      . assert(_ == (false, false))

      test(m"an idle link is kept, by each end's saying each second that it is there"):
        val (near, far) = Liaison.pair()
        val hearing: Hearing = Hearing(far)
        val back: Hearing = Hearing(near)
        Thread.sleep(3600L)
        val kept = (near.open, far.open, near.silence < 2000L, far.silence < 2000L)
        near.post(shut)
        val heard: Optional[Counsel] = hearing.message()
        near.close()
        (kept, heard)

      . assert(_ == ((true, true, true, true), shut))

      test(m"a link is refused, and closed, where the other end says nothing this build reads"):
        val carrier: Canned = Canned(List(Liaison.Frame.Document(junk)))
        (Liaison.make(carrier).absent, carrier.closed.get)

      . assert(_ == (true, true))

      test(m"what cannot be read is passed over, with its payload, and counted"):
        val frames: List[Liaison.Frame] =
          List
            ( Liaison.Frame.Document(Counsels.offer),
              Liaison.Frame.Document(junk),
              Liaison.Frame.Raw(junk),
              Liaison.Frame.Document(Counsels.write(saved, Counsels.acceptance).or(junk)) )

        val link: Optional[Liaison] = Liaison.make(Canned(frames))
        val first: Optional[Counsel] = link.let(_.receive()).let(_.message)
        val heard = (first, link.let(_.unsaid), link.let(_.receive()))
        link.let(_.close())
        heard

      . assert(_ == (saved, 1L, Unset))

      test(m"a message which announces a payload that does not follow closes the link"):
        val frames: List[Liaison.Frame] =
          List
            ( Liaison.Frame.Document(Counsels.offer),
              Liaison.Frame.Document(Counsels.write(opened(4), Counsels.acceptance).or(junk)),
              Liaison.Frame.Document(Counsels.write(saved, Counsels.acceptance).or(junk)) )

        val link: Optional[Liaison] = Liaison.make(Canned(frames))
        (link.let(_.receive()), link.let(_.open))

      . assert(_ == (Unset, false))
