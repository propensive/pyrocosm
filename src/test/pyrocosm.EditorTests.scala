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

import java.io as ji
import java.util.concurrent as juc

import soundness.*

import Fixtures.subdirectory
import environments.javaBaseEnvironment
import errorDiagnostics.stackTracesDiagnostics
import probates.cancelProbate
import proscenium.List
import strategies.throwUnsafely
import threads.platformThreads
import workingDirectories.javaBaseWorkingDirectory

// The language server as an editor has it (doc/lsp.md §3.3, §3.8): an editor which is
// scripted, speaking LSP over a pair of pipes to the front of a hub in this JVM, and a tool
// which is scripted, linked to that hub's port in memory, which answers what it is asked
// with what it was made to say.
object EditorTests extends Suite(m"Pyrocosm language server front tests"):
  // Offsets:      0               16 17     24  28 29 31  35  39 41 43 45  49    55 57
  private val source: Text = t"package example\n\nobject One:\n  val two = 2\n  def three = two\n"
  private val prefix: Text = t"// note\n"
  private val elsewhere: Text = t"val four = 4\n"
  private val publishing: Text = t"textDocument/publishDiagnostics"

  private val answered: List[Text] =
    List
      ( Editors.Methods.symbols, Editors.Methods.folds, Editors.Methods.selections,
        Editors.Methods.tokens, Editors.Methods.hover, Editors.Methods.definition,
        Editors.Methods.highlight, Editors.Methods.completion, Editors.Methods.inlay,
        Editors.Methods.resolve, Editors.Methods.inlaid )

  private val publisher: Interest =
    Interest(publishing, t"publisher", List(t"scala"), Nil, false, 0)

  private val interests: List[Interest] =
    answered.map(Interest(_, t"primary", List(t"scala"), Nil, false, 50)) + List(publisher)

  private val outline: Symbols =
    Symbols
      ( List
          ( Landmark(0, t"One", Sort.Object, 17, 60, 24, 27),
            Landmark(1, t"two", Sort.Val, 31, 42, 35, 38, 0, t": Int"),
            Landmark(2, t"three", Sort.Def, 45, 60, 49, 54, 0) ) )

  private val foldable: Folds =
    Folds(List(Fold(17, 60, Folding.Region), Fold(31, 42, Folding.Region)))

  // `package`, a keyword; `One`, an object being defined; and a token of no real text, which
  // runs from the `=` of one line to the `de` of the next.
  private val coloured: Array[Int] =
    val definition: Int = Legend.bit(t"definition").or(0)
    val name: Int = Legend.kind(Sort.Object).or(0)
    val value: Int = Legend.kind(Sort.Val).or(0)

    Array.gather[Int]: numbers =>
      List(0, 7, 0, 0, 24, 3, name, definition, 15, 8, value, 0).each(numbers.add(_))

  private val subject: Subject = Subject(0, Sort.Val, Role.Use, t"example.One.two")

  private val hovered: Hover =
    Hover(List(subject), t"val two: Int", t"Int", 57, 60, t"example/core")

  private val picked: Hover =
    Hover
      ( List(Subject(0, Sort.Def, Role.Use, t"example.One.three")), t"def three: Int", t"Int",
        origin = t"example/core" )

  private val around: Chains =
    Chains(List(Nest(List(Extent(57, 60), Extent(45, 60), Extent(17, 60)))))

  private val marked: Marks = Marks(List(Mark(35, 38, Access.Write), Mark(57, 60, Access.Read)))

  private val hinted: Inlays =
    Inlays
      ( Nil,
        List
          ( Inlay(38, t": Int", t"type", reference = t"h0"),
            Inlay(57, t"x = ", t"parameter", true) ) )

  // The type which is shown names a class, which is here taken to be defined where `two`
  // is.
  private val detailed: Inlaid =
    Inlaid
      ( List(Subject(0, Sort.Class, Role.Use, t"scala.Int")),
        List(Part(t": "), Part(t"Int", 0)),
        List(Site(0, 31, 42, 35, 38)) )

  private val found: Findings =
    Findings
      ( List
          ( Finding
              ( Gravity.Warning, t"two is never used", start = 35, end = 38, code = t"p.1.7",
                unused = true ) ) )

  private val slots: List[Slot] = List(Slot(t"a", 6, 12), Slot(t"b", 14, 21))

  private val calls: Alternatives =
    Alternatives
      ( List(subject),
        List(Alternative(0, t"three(a: Int, b: Text): Unit", slots)),
        0,
        1 )

  private object Names:
    val fixed: () => Text = () => t"otter"

  private def eventually(condition: => Boolean): Boolean =
    var waits: Int = 0

    while !condition && waits < 100 do
      Thread.sleep(50L)
      waits += 1

    condition

  // A tool which records what it is told, and answers what it is asked by its method, with
  // what it was made to say, as of the version it was asked about, or of `basis` if it has
  // one. While it is `behind`, it says that it was asked about a text which is not its
  // newest.
  private class Scripted(liaison: Liaison, other: Text, digest: Text):
    private val events: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    @volatile
    var basis: Optional[Int] = Unset

    @volatile
    var behind: Boolean = false

    def event(): Optional[Text] = Optional(events.poll(5L, juc.TimeUnit.SECONDS))

    private def answer(ask: Counsel.Ask, query: Optional[Data])
    :   (Optional[Data], Optional[Data]) =

      if ask.method == Editors.Methods.symbols then
        (Counsels.payload(outline), Unset)
      else if ask.method == Editors.Methods.folds then
        (Counsels.payload(foldable), Unset)
      else if ask.method == Editors.Methods.selections then
        val offsets: List[Int] = query.let(Counsels.offsets(_)).lay(Nil)(_.offsets)
        events.put(t"selections ${offsets.stdlib.mkString(",").tt}")
        (Counsels.payload(around), Unset)
      else if ask.method == Editors.Methods.tokens then
        (Counsels.payload(Tokens(t"a81d", 3)), Counsels.bulk(coloured))
      else if ask.method == Editors.Methods.hover then
        val offset: Int = query.let(Counsels.spot(_)).lay(-1)(_.offset)
        events.put(t"hover ${offset.toString.tt}")
        (Counsels.payload(hovered), Unset)
      else if ask.method == Editors.Methods.definition then
        val sites: List[Site] =
          List
            ( Site(0, 31, 42, 35, 38),
              Site(0, 0, 12, 4, 8, other, Unset, digest),
              Site(0, 0, 12, 4, 8, other, Unset, t"0000"),
              Site(0, 0, 12, 4, 8, other, 7, Unset) )

        (Counsels.payload(Sites(List(subject), sites, 57, 60)), Unset)
      else if ask.method == Editors.Methods.highlight then
        (Counsels.payload(marked), Unset)
      else if ask.method == Editors.Methods.completion then
        val prompt: Optional[Prompt] = query.let(Counsels.prompt(_))
        val offset: Int = prompt.lay(0)(_.offset)
        events.put(t"prompt ${offset.toString.tt} ${prompt.let(_.trigger).or(t"-")}")

        val candidates: List[Candidate] =
          List
            ( Candidate
                ( t"three", Sort.Def, t"three", 0, signature = t"def three: Int",
                  reference = t"7.0" ),
              Candidate
                ( t"two", Sort.Val, t"two", 1, deprecated = true,
                  imports = List(Edit(17, 17, t"import example.two\n")) ),
              Candidate(t"then", Sort.Keyword, t"then", 2) )

        (Counsels.payload(Candidates(offset - 2, offset, false, candidates)), Unset)
      else if ask.method == Editors.Methods.resolve then
        val reference: Text = query.let(Counsels.pick(_)).lay(t"-")(_.reference)
        events.put(t"pick $reference")
        if reference == t"7.0" then (Counsels.payload(picked), Unset) else (Unset, Unset)
      else if ask.method == Editors.Methods.inlay then
        (Counsels.payload(hinted), Unset)
      else if ask.method == Editors.Methods.inlaid then
        val reference: Text = query.let(Counsels.pick(_)).lay(t"-")(_.reference)
        events.put(t"detail $reference")
        if reference == t"h0" then (Counsels.payload(detailed), Unset) else (Unset, Unset)
      else
        (Unset, Unset)

    private val thread: Thread = Thread(new Runnable:
      def run(): Unit =
        var reading: Boolean = true

        while reading do liaison.receive() match
          case parcel: Liaison.Parcel => parcel.message match
            case Counsel.Opened(session, path, kind, version, _) =>
              val length: Int = parcel.payload.lay(-1)(Counsels.text(_).length)
              events.put(t"opened $session $kind ${version.toString.tt} ${length.toString.tt}")

            case Counsel.Changed(_, _, version, edits) =>
              val made: List[Text] = edits.map: edit =>
                t"${edit.start.toString.tt}-${edit.end.toString.tt}"

              events.put(t"changed ${version.toString.tt} ${made.join(t",")}")

            case Counsel.Saved(_, _, version, _) =>
              events.put(t"saved ${version.toString.tt}")

            case Counsel.Closed(session, _) =>
              events.put(t"closed $session")

            case ask: Counsel.Ask =>
              if behind then liaison.post(Counsel.Failed(ask.id, t"stale", t"")).unit else
                val (payload, bulk) = answer(ask, parcel.payload)

                val version: Optional[Int] = basis.or(ask.version)
                val reply: Counsel = Counsel.Answer(ask.id, version, Unset, Unset)

                if payload.absent then liaison.post(Counsel.Failed(ask.id, t"unknown", t"")).unit
                else liaison.post(reply, payload, bulk).unit

            case _ =>
              ()

          case _ =>
            reading = false)

    thread.setDaemon(true)
    thread.start()

  // What an editor is told unasked.
  private class Shown() extends Lsp.Listener:
    val reports: juc.LinkedBlockingQueue[(Text, Optional[Int], List[Lsp.Diagnostic])] =
      juc.LinkedBlockingQueue()

    val refreshes: juc.LinkedBlockingQueue[Text] = juc.LinkedBlockingQueue()

    def report(): Optional[(Text, Optional[Int], List[Lsp.Diagnostic])] =
      Optional(reports.poll(5L, juc.TimeUnit.SECONDS))

    def refreshed(): Optional[Text] = Optional(refreshes.poll(5L, juc.TimeUnit.SECONDS))

    override def diagnostics(uri: Text, version: Optional[Int], reports0: List[Lsp.Diagnostic])
    :   Unit =

      reports.put((uri, version, reports0))

    override def refresh(shown: Text): Unit = refreshes.put(shown)

  // What an editor was seen to be told.
  private case class Seen
    ( able:       Lsp.ServerCapabilities,
      opened:     Optional[Text],
      symbols:    List[Lsp.DocumentSymbol],
      folds:      List[Lsp.FoldingRange],
      tokens:     Lsp.SemanticTokens,
      hover:      Optional[Lsp.Hover],
      asked:      Optional[Text],
      links:      List[Lsp.Target],
      marks:      List[Lsp.DocumentHighlight],
      items:      Lsp.CompletionList,
      prompted:   Optional[Text],
      chosen:     List[Lsp.CompletionItem],
      picks:      List[Optional[Text]],
      hints:      List[Lsp.InlayHint],
      shown:      List[Lsp.InlayHint],
      detailed:   Optional[Text],
      first:      Optional[(Text, Optional[Int], List[Lsp.Diagnostic])],
      changed:    Optional[Text],
      moved:      Optional[(Text, Optional[Int], List[Lsp.Diagnostic])],
      later:      Optional[Lsp.Hover],
      outline:    List[Lsp.DocumentSymbol],
      refreshed:  Optional[Text],
      stale:      Text,
      saved:      Optional[Text],
      withdrawn:  Optional[(Text, Optional[Int], List[Lsp.Diagnostic])],
      nobody:     List[Lsp.DocumentSymbol],
      cleared:    Optional[(Text, Optional[Int], List[Lsp.Diagnostic])],
      left:       Int )

  private def range(line: Int, start: Int, end: Int): Lsp.Range =
    Lsp.Range(Lsp.Position(line, start), Lsp.Position(line, end))

  private def position(hint: Lsp.InlayHint): (Int, Int, Text) =
    (hint.position.line, hint.position.character, hint.label)

  def run(): Unit =
    suite(m"An editor and the front"):
      val seen: Seen = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"front")
          val work: Text = subdirectory(scratch, t"work")
          val file: java.nio.file.Path = java.nio.file.Path.of(work.s, "example.One.scala").nn
          val other: java.nio.file.Path = java.nio.file.Path.of(work.s, "example.Two.scala").nn
          java.nio.file.Files.writeString(file, source.s)
          java.nio.file.Files.writeString(other, elsewhere.s)
          val uri: Text = file.toUri.nn.toString.tt

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          val front: Front = Front(Names.fixed)
          val counsels: Counselway = Counselway(hub, front.hearing)
          front.attach(counsels)

          val (near, far) = Liaison.pair()
          val tool: Scripted = Scripted(near, other.toString.tt, Front.digest(elsewhere))
          async(counsels.attend(far))
          near.post(Counsel.Register(t"fever", t"0.1.0", List(t"fever", t"daemon"), interests))
          eventually(counsels.registration(t"fever").present)

          val toServer: ji.PipedOutputStream = ji.PipedOutputStream()
          val serverIn: ji.PipedInputStream = ji.PipedInputStream(toServer, 65536)
          val toClient: ji.PipedOutputStream = ji.PipedOutputStream()
          val clientIn: ji.PipedInputStream = ji.PipedInputStream(toClient, 65536)
          val attending = async(Editors.attend(front, serverIn, toClient, t"0.1.0"))
          val shown: Shown = Shown()
          given Lsp.Listener = shown

          val supported: Json = Map(t"refreshSupport" -> true.in[Json]).in[Json]
          val linked: Json = Map(t"linkSupport" -> true.in[Json]).in[Json]

          val able: Json =
            Map
              ( t"workspace"    -> Map(t"semanticTokens" -> supported).in[Json],
                t"textDocument" -> Map(t"definition" -> linked).in[Json] )

            . in[Json]

          val seen: Seen = Lsp.Server.streams(clientIn, toServer).session: connection ?=>
            val initial: Lsp.InitializeResult = connection.initialize(capabilities = able)
            connection.initialized()
            connection.open(uri, t"scala", source)
            val opened: Optional[Text] = tool.event()
            val symbols: List[Lsp.DocumentSymbol] = connection.symbols(uri)
            val folds: List[Lsp.FoldingRange] = connection.foldingRanges(uri)
            val tokens: Lsp.SemanticTokens = connection.semanticTokens(uri)
            val hover: Optional[Lsp.Hover] = connection.hover(uri, Lsp.Position(4, 15))
            val asked: Optional[Text] = tool.event()
            val links: List[Lsp.Target] = connection.definitionLinks(uri, Lsp.Position(4, 15))

            val marks: List[Lsp.DocumentHighlight] =
              connection.highlights(uri, Lsp.Position(4, 15))

            val items: Lsp.CompletionList =
              connection.complete(uri, Lsp.Position(4, 16), Lsp.CompletionContext(2, t"."))

            val prompted: Optional[Text] = tool.event()

            // The first candidate is one the tool can say more of, and the second is not;
            // the third is the first again, by a name the tool does not know.
            val unknown: List[Lsp.CompletionItem] =
              items.items.stdlib.take(1).map(_.copy(data = Editors.Kept(uri, t"7.9").in[Json]))
              . to(List)

            val chosen: List[Lsp.CompletionItem] =
              (items.items.stdlib.take(2).to(List) + unknown).map: item =>
                connection.resolve.`completionItem/resolve`(item)

            val picks: List[Optional[Text]] = List(tool.event(), tool.event())

            val hints: List[Lsp.InlayHint] =
              connection.inlayHints(uri, Lsp.Range(Lsp.Position(0, 0), Lsp.Position(5, 0)))

            // The first is one the tool can say more of, and the second is not.
            val more: List[Lsp.InlayHint] = hints.map: hint =>
              connection.resolve.`inlayHint/resolve`(hint)

            val detailed: Optional[Text] = tool.event()

            // What a tool says of the first version is shown there, and moves with a change
            // which the tool has not yet heard of.
            val said: Counsel =
              Counsel.Publish(t"otter", file.toString.tt, Grade.Typer, 1, Unset, Unset)

            near.post(said, Counsels.payload(found))
            val first = shown.report()
            tool.basis = 1

            val insertion: Lsp.TextDocumentContentChangeEvent =
              Lsp.TextDocumentContentChangeEvent(range(0, 0, 0), prefix)

            connection.edit(uri, 2, List(insertion))
            val changed: Optional[Text] = tool.event()
            val moved = shown.report()
            val later: Optional[Lsp.Hover] = connection.hover(uri, Lsp.Position(5, 15))
            tool.event()
            val outline: List[Lsp.DocumentSymbol] = connection.symbols(uri)

            near.post(Counsel.Refresh(t"tokens", Unset, Unset))
            val refreshed: Optional[Text] = shown.refreshed()

            // The tool says it was asked about a text which is not its newest.
            tool.behind = true

            val stale: Text =
              try connection.hover(uri, Lsp.Position(5, 15)).lay(t"nothing")(_ => t"answered")
              catch case error: Lsp.Error => error.reason.toString.tt

            tool.behind = false
            connection.save(uri)
            val saved: Optional[Text] = tool.event()

            // The tool's link goes: what it said is withdrawn, and nobody answers.
            near.close()
            eventually(counsels.registration(t"fever").absent)
            val withdrawn = shown.report()
            val nobody: List[Lsp.DocumentSymbol] = connection.symbols(uri)
            connection.close(uri)
            val cleared = shown.report()
            connection.shutdown()
            connection.exit()
            safely(attending.await(5.0*Second))

            Seen
              ( initial.capabilities, opened, symbols, folds, tokens, hover, asked, links, marks,
                items, prompted, chosen, picks, hints, more, detailed, first, changed, moved,
                later, outline,
                refreshed, stale, saved, withdrawn, nobody, cleared, front.attended )

          counsels.stop()
          hub.stop()
          seen

      val uri: Optional[Text] = seen.first.let(_(0))
      val second: Text = uri.lay(t"")(_.sub(t"example.One.scala", t"example.Two.scala"))

      test(m"an editor is told what the tools which have registered answer, and no more"):
        ( seen.able.hoverProvider, seen.able.documentSymbolProvider, seen.able.inlayHintProvider,
          seen.able.signatureHelpProvider.present, seen.able.declarationProvider,
          seen.able.semanticTokensProvider.let(_.range),
          seen.able.completionProvider.let(_.resolveProvider),
          seen.able.inlayHintOptions.let(_.resolveProvider) )

      . assert(_ == (true, true, true, false, Unset, Unset, true, true))

      test(m"the legend an editor is given has LSP's names where one fits, each once"):
        val kinds: List[Text] = seen.able.semanticTokensProvider.lay(Nil)(_.legend.tokenTypes)
        val bits: List[Text] = seen.able.semanticTokensProvider.lay(Nil)(_.legend.tokenModifiers)

        ( kinds.stdlib.take(8), kinds.stdlib.count(_ == t"variable"), kinds.has(t"given"),
          bits.has(t"defaultLibrary"), bits.stdlib.last )

      . assert: result =>
          val words: scala.List[Text] =
            scala.List
              ( t"keyword", t"modifier", t"operator", t"string", t"number", t"comment",
                t"variable", t"type" )

          result == (words, 1, true, true, t"readonly")

      test(m"a document which is opened is opened to the tool, with its text"):
        seen.opened

      . assert(_ == t"opened otter scala 1 ${source.length.toString.tt}")

      test(m"an outline is a tree, each symbol with its extent and its name's"):
        seen.symbols.map: symbol =>
          val within: List[(Text, Lsp.Range, Optional[Text])] =
            symbol.children.or(Nil).map: child => (child.name, child.selectionRange, child.detail)

          (symbol.name, symbol.kind, symbol.range, symbol.selectionRange, within)

      . assert: result =>
          val whole: Lsp.Range = Lsp.Range(Lsp.Position(2, 0), Lsp.Position(4, 17))

          val within: List[(Text, Lsp.Range, Optional[Text])] =
            List((t"two", range(3, 6, 9), t": Int"), (t"three", range(4, 6, 11), Unset))

          result == List((t"One", Lsp.SymbolKind.`Object`, whole, range(2, 7, 10), within))

      test(m"what folds away is more than a line"):
        seen.folds.map: fold => (fold.startLine, fold.endLine, fold.kind)

      . assert(_ == List((2, 4, t"region")))

      test(m"tokens are by line and character, and one over a line's end is one for each line"):
        val variable: Int = Rendering.kinds.stdlib.indexOf(t"variable")
        val name: Int = Rendering.kinds.stdlib.indexOf(t"object")
        val readonly: Int = 1 << (Rendering.modifiers.stdlib.length - 1)

        val expected: List[Int] =
          List
            ( 0, 0, 7, 0, 0, 2, 7, 3, name, 1 | readonly, 1, 10, 3, variable, readonly, 1, 0, 4,
              variable, readonly )

        (seen.tokens.resultId, seen.tokens.data == expected)

      . assert(_ == (t"a81d", true))

      test(m"a hover is asked for by offset, and is code with where it is from"):
        (seen.asked, seen.hover.let(_.contents.value), seen.hover.let(_.range))

      . assert: result =>
          result == (t"hover 58", t"```scala\nval two: Int\n```\n\nexample/core", range(4, 14, 17))

      test(m"a definition here or in another file is linked to; one which may have moved is not"):
        seen.links

      . assert: result =>
          val here: Lsp.Target =
            Lsp.LocationLink(uri.or(t""), range(3, 2, 13), range(3, 6, 9), range(4, 14, 17))

          val there: Lsp.Target =
            Lsp.LocationLink(second, range(0, 0, 12), range(0, 4, 8), range(4, 14, 17))

          result == List(here, there)

      test(m"each mark is how the name is used there"):
        seen.marks

      . assert: result =>
          val written: Lsp.DocumentHighlight =
            Lsp.DocumentHighlight(range(3, 6, 9), Lsp.DocumentHighlightKind.Write)

          val read: Lsp.DocumentHighlight =
            Lsp.DocumentHighlight(range(4, 14, 17), Lsp.DocumentHighlightKind.Read)

          result == List(written, read)

      test(m"a candidate replaces what was typed, in its rank, with what it imports, word or name"):
        ( seen.prompted, seen.items.isIncomplete,
          seen.items.items.map: item =>
            ( item.label, item.kind, item.detail, item.textEdit, item.sortText,
              item.additionalTextEdits, item.tags.present ) )

      . assert: result =>
          result ==
            ( t"prompt 59 .", false,
              List
                ( ( t"three", Lsp.CompletionItemKind.Method, t"def three: Int",
                    Lsp.TextEdit(range(4, 14, 16), t"three"), t"00000000", Unset, false ),
                  ( t"two", Lsp.CompletionItemKind.Value, Unset,
                    Lsp.TextEdit(range(4, 14, 16), t"two"), t"00000001",
                    List(Lsp.TextEdit(range(2, 0, 0), t"import example.two\n")), true ),
                  ( t"then", Lsp.CompletionItemKind.Keyword, Unset,
                    Lsp.TextEdit(range(4, 14, 16), t"then"), t"00000002", Unset, false ) ) )

      test(m"a candidate the tool knows is said more of when it is chosen, and no other is"):
        ( seen.picks,
          seen.chosen.map: item =>
            (item.label, item.detail, item.documentation.let(_.value), item.textEdit) )

      . assert: result =>
          val replaced: Lsp.TextEdit = Lsp.TextEdit(range(4, 14, 16), t"three")
          val more: Text = t"```scala\ndef three: Int\n```\n\nexample/core"

          result ==
            ( List(t"pick 7.0", t"pick 7.9"),
              List
                ( (t"three", t"def three: Int", more, replaced),
                  (t"two", Unset, Unset, Lsp.TextEdit(range(4, 14, 16), t"two")),
                  (t"three", t"def three: Int", Unset, replaced) ) )

      test(m"what is shown which is not written is where the tool put it"):
        (seen.hints.map(position(_)), seen.hints.map(_.kind))

      . assert: result =>
          result ==
            ( List((3, 9, t": Int"), (4, 14, t"x = ")),
              List(Lsp.InlayHintKind.Type, Lsp.InlayHintKind.Parameter) )

      test(m"more is said of what is shown, in parts, one of which leads to what it names"):
        ( seen.detailed, seen.shown.map(position(_)),
          seen.shown.map: hint =>
            hint.parts.let(_.map { part => (part.value, part.location) }) )

      . assert: result =>
          val named: Lsp.Location =
            Lsp.Location(seen.first.lay(t"")(_(0)), range(3, 6, 9))

          result ==
            ( t"detail h0", List((3, 9, t": Int"), (4, 14, t"x = ")),
              List(List((t": ", Unset), (t"Int", named)), Unset) )

      test(m"what a tool publishes is shown, with the tool as its source"):
        seen.first.let: (_, version, reports) =>
          ( version,
            reports.map: report =>
              ( report.range, report.severity, report.code, report.source, report.message,
                report.tags ) )

      . assert: result =>
          result ==
            ( 1,
              List
                ( ( range(3, 6, 9), Lsp.DiagnosticSeverity.Warning, t"p.1.7", t"fever",
                    t"two is never used", List(Lsp.DiagnosticTag.Unnecessary) ) ) )

      test(m"a change is told to the tool by its offsets, and what was published moves with it"):
        (seen.changed, seen.moved.let { (_, version, reports) => (version, reports.map(_.range)) })

      . assert(_ == (t"changed 2 0-0", (2, List(range(4, 6, 9)))))

      test(m"an answer for an earlier text is moved to the text which was asked about"):
        ( seen.later.let(_.range), seen.outline.map(_.range),
          seen.outline.bind(_.children.or(Nil)).map(_.selectionRange) )

      . assert: result =>
          result ==
            ( range(5, 14, 17), List(Lsp.Range(Lsp.Position(3, 0), Lsp.Position(5, 17))),
              List(range(4, 6, 9), range(5, 6, 11)) )

      test(m"an editor which says it can be is asked to ask again for what has changed"):
        seen.refreshed

      . assert(_ == t"semanticTokens")

      test(m"an editor which asked about a text the tool has moved on from is told it changed"):
        seen.stale

      . assert(_ == t"ContentModified")

      test(m"a save is told to the tool"):
        seen.saved

      . assert(_ == t"saved 2")

      test(m"what a tool said is withdrawn when its link goes, and nobody answers for it"):
        (seen.withdrawn.let(_(2)), seen.nobody)

      . assert(_ == (Nil, Nil))

      test(m"a document which is closed has nothing said of it, and an editor which left is gone"):
        (seen.cleared.let(_(2)), seen.left)

      . assert(_ == (Nil, 0))

    suite(m"The hub's door for editors"):
      val through: (Boolean, List[Text], Int, Boolean, Boolean) = Filing.temporary: scratch =>
        supervise:
          val runtime: Text = subdirectory(scratch, t"door")
          val work: Text = subdirectory(scratch, t"work")
          val file: java.nio.file.Path = java.nio.file.Path.of(work.s, "example.One.scala").nn
          java.nio.file.Files.writeString(file, source.s)
          val uri: Text = file.toUri.nn.toString.tt

          given Environment = name =>
            if name == t"XDG_RUNTIME_DIR" then runtime
            else Optional(java.lang.System.getenv(name.s)).let(_.tt)

          val port: Int = Port[Tcp]().number
          val hub: Hub = Swarm.hub(t"0.1.0", Nil, port).or(panic(m"another process is the hub"))
          val front: Front = Front(Names.fixed)
          val counsels: Counselway = Counselway(hub, front.hearing)
          front.attach(counsels)
          val door: Editorway = Editorway(hub, front)
          door.serve()

          val (near, far) = Liaison.pair()
          val tool: Scripted = Scripted(near, t"", t"")
          async(counsels.attend(far))
          near.post(Counsel.Register(t"fever", t"0.1.0", List(t"fever", t"daemon"), interests))
          eventually(counsels.registration(t"fever").present)

          // A tool's daemon, whose node finds the door in the hub's advert, and carries an
          // editor's bytes to it and back.
          val gamma: Swarm = Swarm.start(t"gamma", t"0.1.0", () => Nil, Nil, port)
          val toBridge: ji.PipedOutputStream = ji.PipedOutputStream()
          val bridgeIn: ji.PipedInputStream = ji.PipedInputStream(toBridge, 65536)
          val toEditor: ji.PipedOutputStream = ji.PipedOutputStream()
          val editorIn: ji.PipedInputStream = ji.PipedInputStream(toEditor, 65536)
          val bridging = async(Editorway.bridge(gamma, bridgeIn, toEditor))

          val (names, attended) =
            Lsp.Server.streams(editorIn, toBridge).session: connection ?=>
              connection.initialize()
              connection.initialized()
              connection.open(uri, t"scala", source)
              val names: List[Text] = connection.symbols(uri).map(_.name)
              val attended: Int = door.attended
              connection.shutdown()
              connection.exit()
              (names, attended)

          val bridged: Boolean = safely(bridging.await(10.0*Second)).or(false)
          val left: Boolean = eventually(door.attended == 0 && front.attended == 0)
          val advertised: Boolean = hub.self.services.exists(_.name == Editorway.service)
          near.close()
          Swarm.stop(t"gamma")
          door.stop()
          counsels.stop()
          hub.stop()
          (advertised, names, attended, bridged, left)

      test(m"the hub advertises the door, and an editor's bytes are carried through a daemon"):
        through

      . assert(_ == (true, List(t"One"), 1, true, true))

    suite(m"What a tool answers, as an editor has it"):
      val mirror: Mirror = Mirror(source, 1)
      val placing: Placing = Placing(mirror, Shift.none)

      test(m"the extents around a position are each within the next, the innermost first"):
        val asked: List[Lsp.Position] = List(Lsp.Position(4, 15), Lsp.Position(0, 0))

        Rendering.selections(around, asked, placing).map: selection =>
          ( selection.range, selection.parent.let(_.range),
            selection.parent.let(_.parent).let(_.range) )

      . assert: result =>
          val whole: Lsp.Range = Lsp.Range(Lsp.Position(2, 0), Lsp.Position(4, 17))

          val nowhere: Lsp.Range = range(0, 0, 0)
          result == List((range(4, 14, 17), range(4, 2, 17), whole), (nowhere, Unset, Unset))

      test(m"a call's declarations are told with each parameter's place in its signature"):
        Rendering.alternatives(calls).let: help =>
          val signatures: List[(Text, List[Optional[(Int, Int)]])] =
            help.signatures.map: signature =>
              (signature.label, signature.parameters.lay(Nil)(_.map(_.offsets)))

          (help.activeSignature, help.activeParameter, signatures)

      . assert: result =>
          result == (0, 1, List((t"three(a: Int, b: Text): Unit", List((6, 12), (14, 21)))))

      test(m"what a change has touched is left out, and what it has not is moved"):
        val edited: Mirror = mirror.changed(2, List(Edit(35, 38, t"deux\n"))).or(mirror)
        val shift: Shift = edited.shift(1).or(Shift.none)
        val moved: Placing = Placing(edited, shift)

        ( Rendering.marks(marked, moved).map(_.range),
          Rendering.hover(hovered, moved).let(_.range),
          Rendering.inlays(hinted, moved).map(position(_)) )

      . assert(_ == (List(range(5, 14, 17)), range(5, 14, 17), List((5, 14, t"x = "))))

      test(m"code which has backticks in it is fenced by more of them"):
        Rendering.fenced(t"val `a```b` = 1")

      . assert(_ == t"````scala\nval `a```b` = 1\n````")

      test(m"plain text is not taken for markup"):
        Rendering.plain(t"a_b [c] 1.0")

      . assert(_ == t"a\\_b \\[c\\] 1\\.0")
