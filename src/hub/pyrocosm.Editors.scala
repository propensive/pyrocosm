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

import soundness.{Service as _, *}

// The language server as an editor has it (doc/lsp.md §3.3, §3.8): LSP's messages, read and
// written with Exegesis, each made a call of the front's and each answer of the front's made
// LSP's. Nothing here is asked of a tool, and nothing of LSP's is known beyond here.
//
// Every place a tool gives is an offset of the text it answered for. It is moved to the text
// the editor asked about, and becomes a line and a character there; one which a change has
// touched is left out, and none is guessed (§5).
//
// **Not as the design has it yet.** What an editor is told can be answered is what is
// registered when it first asks, and is not added to when a tool registers later; if nothing
// is registered then, it is told of everything, and what nobody answers is answered with
// nothing. A token's delta, a finding's other places and its detail, and a definition which
// is a page are not written.

// Where what was said of one text is in another: `shift` takes an offset of the text a tool
// answered for to the text of `mirror`, whose lines give its position.
final class Placing(mirror: Mirror, shift: Shift):
  def position(offset: Int): Lsp.Position =
    val (line, character) = mirror.position(offset)
    Lsp.Position(line, character)

  def range(extent: Extent): Lsp.Range = Lsp.Range(position(extent.start), position(extent.end))
  def point(offset: Int): Optional[Lsp.Position] = shift.forward(offset).let(position(_))
  def exact(start: Int, end: Int): Optional[Extent] = shift.strict(Extent(start, end))
  def strict(start: Int, end: Int): Optional[Lsp.Range] = exact(start, end).let(range(_))

  def elastic(start: Int, end: Int): Optional[Lsp.Range] =
    shift.elastic(Extent(start, end)).let(range(_))

  def line(offset: Int): Int = mirror.line(offset)
  def span(line: Int): Optional[Extent] = mirror.span(line)

// What a tool answers, as LSP has it.
object Rendering:
  // ── the legend ───────────────────────────────────────────────────────────────────────────

  // The legend an editor is given (§4.8): LSP's own name for a kind where one fits, which a
  // theme colours unasked, and the legend's where none does. Two kinds with one name there
  // are one kind to an editor, so a token's kind is its name's place among these.
  private def standard(kind: Text): Text = kind.s match
    case "term" | "val" | "var" => t"variable"
    case "typal"                => t"type"
    case "package"              => t"namespace"
    case "trait"                => t"interface"
    case "enum-case"            => t"enumMember"
    case "opaque-type"          => t"opaqueType"
    case "type-parameter"       => t"typeParameter"
    case "def"                  => t"method"
    case "field"                => t"property"
    case _                      => kind

  val kinds: List[Text] = Legend.kinds.stdlib.map(standard(_)).distinct.to(List)

  private val places: scala.collection.immutable.Vector[Int] =
    Legend.kinds.stdlib.map { kind => kinds.stdlib.indexOf(standard(kind)) }.toVector

  // A modifier's bit is the legend's. A value which is never assigned to is `readonly` to an
  // editor, which the legend has as a kind: that is one bit more.
  private def conventional(modifier: Text): Text =
    if modifier == t"library" then t"defaultLibrary" else modifier

  val modifiers: List[Text] = Legend.modifiers.map(conventional(_)) + List(t"readonly")
  private val fixed: Int = 1 << Legend.modifiers.stdlib.length

  private val constant: scala.collection.immutable.Set[Int] =
    scala.collection.immutable.Set(Sort.Val, Sort.Given, Sort.EnumCase, Sort.Object).flatMap:
      sort => Legend.kind(sort).lay(scala.Nil: scala.List[Int])(scala.List(_))

  val legend: Lsp.SemanticTokensLegend = Lsp.SemanticTokensLegend(kinds, modifiers)

  // ── what a symbol is ─────────────────────────────────────────────────────────────────────

  def symbol(sort: Sort): Lsp.SymbolKind = sort match
    case Sort.Package       => Lsp.SymbolKind.Package
    case Sort.Class         => Lsp.SymbolKind.Class
    case Sort.Trait         => Lsp.SymbolKind.Interface
    case Sort.Object        => Lsp.SymbolKind.`Object`
    case Sort.Enum          => Lsp.SymbolKind.Enum
    case Sort.EnumCase      => Lsp.SymbolKind.EnumMember
    case Sort.Type          => Lsp.SymbolKind.TypeParameter
    case Sort.OpaqueType    => Lsp.SymbolKind.TypeParameter
    case Sort.TypeParameter => Lsp.SymbolKind.TypeParameter
    case Sort.Val           => Lsp.SymbolKind.Constant
    case Sort.Var           => Lsp.SymbolKind.Variable
    case Sort.Def           => Lsp.SymbolKind.Method
    case Sort.Given         => Lsp.SymbolKind.Constant
    case Sort.Extension     => Lsp.SymbolKind.Function
    case Sort.Constructor   => Lsp.SymbolKind.Constructor
    case Sort.Parameter     => Lsp.SymbolKind.Variable
    case Sort.Field         => Lsp.SymbolKind.Field
    case Sort.Test          => Lsp.SymbolKind.Method
    case Sort.Suite         => Lsp.SymbolKind.Class
    case Sort.Keyword       => Lsp.SymbolKind.Key

  def completion(sort: Sort): Lsp.CompletionItemKind = sort match
    case Sort.Package       => Lsp.CompletionItemKind.Module
    case Sort.Class         => Lsp.CompletionItemKind.Class
    case Sort.Trait         => Lsp.CompletionItemKind.Interface
    case Sort.Object        => Lsp.CompletionItemKind.Module
    case Sort.Enum          => Lsp.CompletionItemKind.Enum
    case Sort.EnumCase      => Lsp.CompletionItemKind.EnumMember
    case Sort.Type          => Lsp.CompletionItemKind.Class
    case Sort.OpaqueType    => Lsp.CompletionItemKind.Class
    case Sort.TypeParameter => Lsp.CompletionItemKind.TypeParameter
    case Sort.Val           => Lsp.CompletionItemKind.Value
    case Sort.Var           => Lsp.CompletionItemKind.Variable
    case Sort.Def           => Lsp.CompletionItemKind.Method
    case Sort.Given         => Lsp.CompletionItemKind.Value
    case Sort.Extension     => Lsp.CompletionItemKind.Method
    case Sort.Constructor   => Lsp.CompletionItemKind.Constructor
    case Sort.Parameter     => Lsp.CompletionItemKind.Variable
    case Sort.Field         => Lsp.CompletionItemKind.Field
    case Sort.Test          => Lsp.CompletionItemKind.Method
    case Sort.Suite         => Lsp.CompletionItemKind.Class
    case Sort.Keyword       => Lsp.CompletionItemKind.Keyword

  // ── from the parser ──────────────────────────────────────────────────────────────────────

  // The outline, as a tree. A symbol's extent moves with what is typed within it; its name
  // is where it was, or is not known apart from the whole. One whose text is all gone is
  // left out, with everything within it.
  def symbols(symbols: Symbols, placing: Placing): List[Lsp.DocumentSymbol] =
    val within: scala.collection.immutable.Map[Optional[Int], scala.List[Landmark]] =
      symbols.symbols.stdlib.groupBy(_.parent)

    def below(parent: Optional[Int]): scala.List[Lsp.DocumentSymbol] =
      within.getOrElse(parent, scala.Nil).flatMap: landmark =>
        placing.elastic(landmark.start, landmark.end).lay(scala.Nil): range =>
          val name: Lsp.Range = placing.strict(landmark.nameStart, landmark.nameEnd).or(range)
          val children: scala.List[Lsp.DocumentSymbol] = below(landmark.ordinal)

          scala.List:
            Lsp.DocumentSymbol
              ( name           = if landmark.name == t"" then t"_" else landmark.name,
                kind           = symbol(landmark.sort),
                range          = range,
                selectionRange = name,
                detail         = if landmark.detail == t"" then Unset else landmark.detail,
                children       = if children.isEmpty then Unset else children.to(List) )

    below(Unset).to(List)

  private def folding(sort: Folding): Text = sort match
    case Folding.Comment => t"comment"
    case Folding.Imports => t"imports"
    case Folding.Region  => t"region"

  // What folds away is whole lines: a fold which is on one line now is none.
  def folds(folds: Folds, placing: Placing): List[Lsp.FoldingRange] =
    folds.folds.bind: fold =>
      placing.elastic(fold.start, fold.end).lay(Nil): range =>
        if range.end.line <= range.start.line then Nil else
          List:
            Lsp.FoldingRange
              ( startLine      = range.start.line,
                startCharacter = range.start.character,
                endLine        = range.end.line,
                endCharacter   = range.end.character,
                kind           = folding(fold.sort) )

  // For each position asked about, the extents around it, each within the next: an editor
  // must be given one for each, so a position nothing is known of is given itself.
  def selections(chains: Chains, asked: List[Lsp.Position], placing: Placing)
  :   List[Lsp.SelectionRange] =

    val nests: scala.List[Nest] = chains.chains.stdlib

    asked.stdlib.zipWithIndex.map: (position, index) =>
      val extents: scala.List[Extent] =
        if index < nests.length then nests(index).extents.stdlib else scala.Nil

      val outward: scala.List[Lsp.Range] = extents.flatMap: extent =>
        placing.elastic(extent.start, extent.end).lay(scala.Nil)(scala.List(_))

      val around: Optional[Lsp.SelectionRange] =
        outward.foldRight(Unset: Optional[Lsp.SelectionRange]): (range, parent) =>
          Lsp.SelectionRange(range, parent)

      around.or(Lsp.SelectionRange(Lsp.Range(position, position)))

    . to(List)

  // The tokens (§4.8), from four integers each, the first a distance from the token before,
  // to LSP's five, by line and character. A token is exactly its text, so one a change has
  // touched is left out; and an editor need not take one which runs over a line's end, so
  // one which does is a token for each of its lines.
  def tokens(tokens: Tokens, numbers: Array[Int], placing: Placing): Lsp.SemanticTokens =
    val data: scala.collection.mutable.ArrayBuffer[Int] = scala.collection.mutable.ArrayBuffer()
    var start: Int = 0
    var index: Int = 0
    var lastLine: Int = 0
    var lastCharacter: Int = 0

    def put(line: Int, character: Int, length: Int, kind: Int, modifiers: Int): Unit =
      data += line - lastLine
      data += (if line == lastLine then character - lastCharacter else character)
      data += length
      data += kind
      data += modifiers
      lastLine = line
      lastCharacter = character

    while index + 3 < numbers.length do
      // `index` and the three after it are within the array
      start += numbers.readUnchecked(index)
      val length: Int = numbers.readUnchecked(index + 1)
      val kind: Int = numbers.readUnchecked(index + 2)
      val bits: Int = numbers.readUnchecked(index + 3)

      if kind >= 0 && kind < places.length then
        val shown: Int = places(kind)
        val marked: Int = if constant.contains(kind) then bits | fixed else bits

        placing.exact(start, start + length).let: extent =>
          var from: Int = extent.start
          var line: Int = placing.line(from)

          while from < extent.end do
            val span: Extent = placing.span(line).or(Extent(from, extent.end))
            val until: Int = extent.end.min(span.end)
            if until > from then put(line, from - span.start, until - from, shown, marked)
            line += 1
            from = placing.span(line).lay(extent.end)(_.start).max(until)

      index += 4

    Lsp.SemanticTokens(tokens.stamp, data.to(List))

  // ── from the typer ───────────────────────────────────────────────────────────────────────

  // Code, as Markdown shows it: within a fence longer than any run of backticks in it.
  def fenced(code: Text): Text =
    var longest: Int = 0
    var run: Int = 0

    code.s.foreach: char =>
      run = if char == '`' then run + 1 else 0
      longest = longest.max(run)

    val fence: String = "`".repeat((longest + 1).max(3)).nn
    s"${fence}scala\n${code.s}\n$fence".tt

  // Plain text, as Markdown shows it: nothing in it is taken for markup.
  def plain(text: Text): Text =
    val builder: StringBuilder = StringBuilder()

    text.s.foreach: char =>
      if "\\`*_{}[]<>()#+-.!|~".indexOf(char) >= 0 then builder.append('\\')
      builder.append(char)

    builder.toString.tt

  // What is at an offset: its signature, or the type of what is there if that is all that is
  // known, and where it is from.
  def hover(hover: Hover, placing: Placing): Optional[Lsp.Hover] =
    told(hover).let: content =>
      val range: Optional[Lsp.Range] =
        hover.start.let: start => hover.end.let(placing.strict(start, _))

      Lsp.Hover(content, range)

  // What is said of one subject, wherever it is shown.
  private def told(hover: Hover): Optional[Lsp.MarkupContent] =
    val code: Text = if hover.signature == t"" then hover.typed else hover.signature

    if hover.subjects.nil || code == t"" then Unset else
      val origin: Text = hover.origin.lay(t""): origin => t"\n\n${plain(origin)}"
      Lsp.MarkupContent(value = t"${fenced(code)}$origin")

  // Where each subject is defined. A site in another file is placed by `elsewhere`, which
  // gives what an editor calls that file and where the site's offsets are in it now, or
  // nothing if that cannot be known. An editor which takes links is told the whole
  // definition and its name, and which name was asked about; one which does not, the name.
  def sites
    ( sites:     Sites,
      uri:       Text,
      placing:   Placing,
      links:     Boolean,
      elsewhere: Site => Optional[(Text, Placing)] )
  :   List[Lsp.Target] =

    val origin: Optional[Lsp.Range] =
      sites.start.let: start => sites.end.let(placing.strict(start, _))

    sites.sites.bind: site =>
      val found: Optional[(Text, Placing)] =
        if site.path.absent then (uri, placing) else elsewhere(site)

      found.lay(Nil): (target, there) =>
        val whole: Optional[Lsp.Range] =
          site.start.let: start => site.end.let(there.elastic(start, _))

        val name: Optional[Lsp.Range] =
          site.nameStart.let: start => site.nameEnd.let(there.strict(start, _))

        name.or(whole).lay(Nil): chosen =>
          if links then List(Lsp.LocationLink(target, whole.or(chosen), chosen, origin))
          else List(Lsp.Location(target, chosen))

  private def access(access: Access): Lsp.DocumentHighlightKind = access match
    case Access.Plain => Lsp.DocumentHighlightKind.Text
    case Access.Read  => Lsp.DocumentHighlightKind.Read
    case Access.Write => Lsp.DocumentHighlightKind.Write

  def marks(marks: Marks, placing: Placing): List[Lsp.DocumentHighlight] =
    marks.marks.bind: mark =>
      placing.strict(mark.start, mark.end).lay(Nil): range =>
        List(Lsp.DocumentHighlight(range, access(mark.access)))

  // What may be written at a prompt. What a candidate replaces is exactly the text it was
  // found for: if that has changed, there is nothing to offer, and more typing will ask
  // again. A candidate whose import has nowhere to go is left out. One which the tool can
  // say more of keeps the name the tool knows it by, and the document it was offered for,
  // for the editor to give back when it is about to be shown.
  def candidates(candidates: Candidates, placing: Placing, uri: Optional[Text] = Unset)
  :   Optional[Lsp.CompletionList] =

    placing.strict(candidates.start, candidates.end).let: replaced =>
      val items: List[Lsp.CompletionItem] = candidates.candidates.bind: candidate =>
        val imports: List[Optional[Lsp.TextEdit]] = candidate.imports.map: edit =>
          placing.strict(edit.start, edit.end).let(Lsp.TextEdit(_, edit.text))

        if imports.stdlib.exists(_.absent) then Nil else
          val placed: List[Lsp.TextEdit] = imports.bind(_.lay(Nil)(List(_)))
          val rank: String = candidate.rank.max(0).toString
          val detail: Optional[Text] = unless(candidate.signature == t"")(candidate.signature)

          val format: Optional[Lsp.InsertTextFormat] =
            unless(!candidate.snippet)(Lsp.InsertTextFormat.Snippet)

          val tags: Optional[List[Lsp.CompletionItemTag]] =
            unless(!candidate.deprecated)(List(Lsp.CompletionItemTag.Deprecated))

          val kept: Optional[Json] = uri.let: uri =>
            candidate.reference.let: reference => Editors.Kept(uri, reference).in[Json]

          List:
            Lsp.CompletionItem
              ( label               = candidate.label,
                kind                = completion(candidate.sort),
                detail              = detail,
                textEdit            = Lsp.TextEdit(replaced, candidate.insert),
                additionalTextEdits = unless(placed.nil)(placed),
                sortText            = ("0".repeat((8 - rank.length).max(0)).nn+rank).tt,
                filterText          = candidate.filter,
                insertTextFormat    = format,
                tags                = tags,
                data                = kept )

      Lsp.CompletionList(candidates.partial, items)

  // A candidate, with more said of it: its declaration, and where it is from. What it
  // writes, and where, is as it was offered.
  def chosen(item: Lsp.CompletionItem, hover: Hover): Lsp.CompletionItem =
    told(hover).lay(item): content => item.copy(documentation = content)

  private def unless[value](absent: Boolean)(value: => value): Optional[value] =
    if absent then Unset else value

  // The declarations a call may be of. A parameter is told as its place in its signature.
  def alternatives(alternatives: Alternatives): Optional[Lsp.SignatureHelp] =
    if alternatives.alternatives.nil then Unset else
      val signatures: List[Lsp.SignatureInformation] =
        alternatives.alternatives.map: alternative =>
          val parameters: List[Lsp.ParameterInformation] = alternative.slots.map: slot =>
            Lsp.ParameterInformation(slot.name, Unset, (slot.start, slot.end))

          Lsp.SignatureInformation(alternative.label, Unset, parameters)

      Lsp.SignatureHelp(signatures, alternatives.active, alternatives.argument)

  // What is shown which is not written. Its label is as the tool wrote it, with whatever
  // stands between it and the text; one whose place a change has touched is left out.
  def inlays(inlays: Inlays, placing: Placing, uri: Optional[Text] = Unset)
  :   List[Lsp.InlayHint] =

    inlays.inlays.bind: inlay =>
      placing.point(inlay.offset).lay(Nil): position =>
        val kind: Optional[Lsp.InlayHintKind] =
          if inlay.kind == t"type" then Lsp.InlayHintKind.Type
          else if inlay.kind == t"parameter" then Lsp.InlayHintKind.Parameter
          else Unset

        val kept: Optional[Json] = uri.let: uri =>
          inlay.reference.let: reference => Editors.Kept(uri, reference).in[Json]

        List(Lsp.InlayHint(position, inlay.label, kind, data = kept))

  // What is shown, with more said of it: in parts, each of which names something leading
  // to where that is defined, if it is known where that now is. (Not yet the edits which
  // write it into the source: an `InlayHint` of Exegesis's has nowhere for them.)
  def inlaid
    ( hint:      Lsp.InlayHint,
      inlaid:    Inlaid,
      uri:       Text,
      placing:   Placing,
      elsewhere: Site => Optional[(Text, Placing)] )
  :   Lsp.InlayHint =

    def defined(ordinal: Int): Optional[Lsp.Location] =
      val found: List[Site] = inlaid.sites.filter(_.ordinal == ordinal)
      val targets: List[Lsp.Target] = sites(Sites(Nil, found), uri, placing, false, elsewhere)
      if targets.nil then Unset else targets.stdlib.head.location

    val parts: List[Lsp.InlayHintLabelPart] = inlaid.parts.map: part =>
      Lsp.InlayHintLabelPart(part.text, location = part.ordinal.let(defined(_)))

    if parts.nil then hint else hint.copy(parts = parts)

  // ── what is said unasked ─────────────────────────────────────────────────────────────────

  private def severity(gravity: Gravity): Lsp.DiagnosticSeverity = gravity match
    case Gravity.Error       => Lsp.DiagnosticSeverity.Error
    case Gravity.Warning     => Lsp.DiagnosticSeverity.Warning
    case Gravity.Information => Lsp.DiagnosticSeverity.Information
    case Gravity.Hint        => Lsp.DiagnosticSeverity.Hint

  // A document's diagnostics, each where its mirror has it in the present text, and each
  // with the tool which said it as its source.
  def diagnostics(mirror: Mirror): List[Lsp.Diagnostic] =
    val placing: Placing = Placing(mirror, Shift.none)

    mirror.diagnostics.map: placed =>
      val finding: Finding = placed.finding

      val unused: List[Lsp.DiagnosticTag] =
        if finding.unused then List(Lsp.DiagnosticTag.Unnecessary) else Nil

      val deprecated: List[Lsp.DiagnosticTag] =
        if finding.deprecated then List(Lsp.DiagnosticTag.Deprecated) else Nil

      val tags: List[Lsp.DiagnosticTag] = unused + deprecated

      Lsp.Diagnostic
        ( range           = placing.range(placed.extent),
          severity        = severity(finding.gravity),
          code            = finding.code,
          source          = placed.tool,
          message         = finding.message,
          tags            = unless(tags.nil)(tags),
          codeDescription = finding.link.let(Lsp.CodeDescription(_)) )

object Editors:
  // How long, when an editor first asks, a tool which answers anything is waited for, in
  // milliseconds.
  val patience: Long = 2000L

  // The methods, as LSP names them.
  object Methods:
    val symbols: Text = t"textDocument/documentSymbol"
    val folds: Text = t"textDocument/foldingRange"
    val selections: Text = t"textDocument/selectionRange"
    val tokens: Text = t"textDocument/semanticTokens/full"
    val ranged: Text = t"textDocument/semanticTokens/range"
    val hover: Text = t"textDocument/hover"
    val definition: Text = t"textDocument/definition"
    val declaration: Text = t"textDocument/declaration"
    val typeDefinition: Text = t"textDocument/typeDefinition"
    val highlight: Text = t"textDocument/documentHighlight"
    val completion: Text = t"textDocument/completion"
    val signature: Text = t"textDocument/signatureHelp"
    val inlay: Text = t"textDocument/inlayHint"
    val resolve: Text = t"completionItem/resolve"
    val inlaid: Text = t"inlayHint/resolve"

  // What a candidate, or something shown which is not written, keeps for the editor to give
  // back: the document it was offered for, and the name the tool which offered it knows it
  // by.
  case class Kept(uri: Text, reference: Text)

  val stale: Text = t"stale"

  // What an editor's client is told unasked. A notification is written at once; a request
  // of the editor waits for its answer, so it is made on a task of its own, and not again
  // while one of the same is unanswered: whoever says it is reading a tool.
  private final class Told(client: Lsp.Client, able: Lsp.ClientCapabilities)
    ( using Monitor, Probate )
  extends Front.Outlet:

    private val pending: juc.ConcurrentHashMap[Text, Text] = juc.ConcurrentHashMap()

    private def refreshes(feature: Text): Boolean =
      val found: Optional[Json] = List(t"workspace", feature, t"refreshSupport").fuse(able.json):
        safely(state.as[Map[Text, Json]]).let(_.at(next)).or(Json.ast(Json.Ast(Json.JsonNull)))

      found.let { json => safely(json.as[Boolean]) }.or(false)

    def diagnostics(uri: Text, mirror: Mirror): Unit =
      client.`textDocument/publishDiagnostics`(uri, mirror.version, Rendering.diagnostics(mirror))

    def refresh(aspect: Text): Unit =
      val ask: Optional[() => Unit] = aspect.s match
        case "tokens" if refreshes(t"semanticTokens") =>
          () => unsafely(client.refreshSemanticTokens())

        case "hints" if refreshes(t"inlayHint") =>
          () => unsafely(client.refreshInlayHints())

        case "lenses" if refreshes(t"codeLens") =>
          () => unsafely(client.refreshCodeLenses())

        case "diagnostics" if refreshes(t"diagnostics") =>
          () => unsafely(client.refreshDiagnostics())

        case "values" if refreshes(t"inlineValue") =>
          () => unsafely(client.refreshInlineValues())

        case _ =>
          Unset

      ask.let: ask =>
        if pending.putIfAbsent(aspect, aspect) == null then
          async:
            try ask() catch case _: Exception => () finally pending.remove(aspect)

      . unit

    def notice(importance: Text, message: Text, show: Boolean): Unit =
      val kind: Lsp.MessageType = importance.s match
        case "error"   => Lsp.MessageType.Error
        case "warning" => Lsp.MessageType.Warning
        case "info"    => Lsp.MessageType.Info
        case _         => Lsp.MessageType.Log

      if show then client.`window/showMessage`(kind, message)
      else client.`window/logMessage`(kind, message)

    // Work which no request asked for is shown only by an editor which said it shows it.
    private val shows: Boolean =
      val found: Optional[Json] = List(t"window", t"workDoneProgress").fuse(able.json):
        safely(state.as[Map[Text, Json]]).let(_.at(next)).or(Json.ast(Json.Ast(Json.JsonNull)))

      found.let { json => safely(json.as[Boolean]) }.or(false)

    private object progress extends Front.Progress:
      protected def create(token: Text): Boolean =
        unsafely(client.createProgress(token.in[Json]))
        true

      protected def begin
        ( token: Text, title: Text, percentage: Optional[Int], message: Optional[Text] )
      :   Unit =

        val begun: Lsp.WorkDoneProgress =
          Lsp.WorkDoneProgressBegin(title, message = message, percentage = percentage)

        client.progress(token.in[Json], begun)

      protected def report(token: Text, percentage: Optional[Int], message: Optional[Text])
      :   Unit =

        val reported: Lsp.WorkDoneProgress =
          Lsp.WorkDoneProgressReport(message = message, percentage = percentage)

        client.progress(token.in[Json], reported)

      protected def finish(token: Text): Unit =
        val ended: Lsp.WorkDoneProgress = Lsp.WorkDoneProgressEnd()
        client.progress(token.in[Json], ended)

      protected def detached(work: () => Unit): Unit = async(work()).unit

    def activity(token: Text, title: Text, permille: Optional[Int], stage: Text, done: Boolean)
    :   Unit =

      if shows then progress.activity(token, title, permille, stage, done)

  // Where a site in another file is (§5.5): in the session's own text of it, if it is open
  // there, by the version or the saved text the tool read; and otherwise in the file, which
  // must be the text the tool read, if it said which that was. A site of a buffer nobody
  // has open now, or of a file which has changed since, is nowhere.
  private def elsewhere(session: Front.Session)(site: Site): Optional[(Text, Placing)] =
    site.path.let: path =>
      session.located(path).lay(stored(path, site)): document =>
        val mirror: Mirror = document.mirror

        val shift: Optional[Shift] =
          site.version.lay(site.digest.let(mirror.anchor(_)))(mirror.shift(_))

        shift.let: shift => (document.uri, Placing(mirror, shift))

  private def stored(path: Text, site: Site): Optional[(Text, Placing)] =
    if site.version.present then Unset else
      Front.stored(path).let: text =>
        if !site.digest.lay(true)(_ == Front.digest(text)) then Unset
        else (Front.uri(path), Placing(Mirror(text, 0), Shift.none))

  // Serves one editor, whose messages are read from `input` and which is written to on
  // `output`, until it says it is leaving or `input` ends. `release` is the hub's.
  def attend(front: Front, input: ji.InputStream, output: ji.OutputStream, release: Text)
    ( using Monitor, Probate )
  :   Unit =

    import Front.Outcome

    import Lsp.{changed, client, closed, complete, context, definition, declaration, document,
        documentHighlights, documentSymbols, edits, foldingRanges, hover, inlayHints, item,
        negotiate, opened, position, positions, range, ready, resolveCompletion,
        resolveInlayHint, saved, selectionRanges, semanticTokens, semanticTokensRange,
        signatureHelp, typeDefinition, workspace}

    given stdio: Stdio =
      Stdio(ji.PrintStream(output, true), null, input, termcapDefinitions.basicTermcap)

    given framing: Tactic[Framing.Error] = Tactic.Throw()
    given truncation: Tactic[Truncation.Error] = Tactic.Throw()

    val session: Front.Session = front.begin()

    // Asks the tool which answers `method` first for the document the handler is lent, of
    // the text the editor asked about, and makes of its answer what `render` does: nothing
    // if nobody answers. The answer may be of another text; if what took that one to this is
    // not known, or the tool says the text it was asked about is no longer the newest it
    // has, the editor is told that the document has changed since it asked.
    def reply[result](method: Text, query: Mirror => Optional[Data])
      ( render: (Data, Optional[Data], Placing) => Optional[result] )
      ( using lent: Lsp.Document, room: Lsp.Workspace, emit: Emit[Lsp.Error] )
    :   Optional[result] =

      session.document(lent.uri).let: held =>
        val version: Int = lent.version
        val current: Mirror = held.mirror

        val basis: Mirror =
          if current.version == version then current else Mirror(lent.text, version)

        val abandon: (() => Unit) => Unit = stop => room.onCancel(stop)

        front.ask(session, held, method, version, query(basis), abandon) match
          case Outcome.Answered(answered, digest, payload, bulk) =>
            val now: Mirror = held.mirror

            val saved: Optional[Shift] =
              digest.let: digest => if now.version == version then now.anchor(digest) else Unset

            val shift: Optional[Shift] = answered.lay(saved)(now.shift(_, version))
            if shift.absent then raise(Lsp.Error(Lsp.Error.Reason.ContentModified))
            shift.let: shift => payload.let(render(_, bulk, Placing(basis, shift)))

          case Outcome.Refused(reason, _) =>
            if reason == stale then raise(Lsp.Error(Lsp.Error.Reason.ContentModified))
            Unset

          case Outcome.Unanswered =>
            Unset

    // Asks the tool which gave something a reference to say more of it, by what the editor
    // gave back of it, and makes of the answer what `render` does, which is given the
    // document, the version the answer is of, and the answer. Nothing, if nothing was kept,
    // or its document has been closed, or the tool no longer knows it.
    def more[result](data: Optional[Json], method: Text)
      ( render: (Front.Document, Optional[Int], Data) => Optional[result] )
      ( using room: Lsp.Workspace )
    :   Optional[result] =

      val kept: Optional[Editors.Kept] = data.let: data => safely(data.as[Editors.Kept])

      kept.let: kept =>
        session.document(kept.uri).let: held =>
          val abandon: (() => Unit) => Unit = stop => room.onCancel(stop)
          val query: Data = Counsels.payload(Pick(kept.reference))

          front.ask(session, held, method, held.mirror.version, query, abandon) match
            case Outcome.Answered(answered, _, payload, _) =>
              payload.let(render(held, answered, _))

            case _ =>
              Unset

    // More of a candidate. Nothing of the answer is a place, so it is of no text; a
    // candidate of which no more is said is given back as it was.
    def chosen(offered: Lsp.CompletionItem)(using room: Lsp.Workspace): Lsp.CompletionItem =
      val found: Optional[Lsp.CompletionItem] =
        more(offered.data, Methods.resolve): (held, answered, payload) =>
          Counsels.hover(payload).let(Rendering.chosen(offered, _))

      found.or(offered)

    // More of what is shown which is not written. Its places are of the text the tool
    // answered for, and are moved to the present one: if what took that text to this is not
    // known, no more is said, and none of them is guessed.
    def detailed(shown: Lsp.InlayHint)(using room: Lsp.Workspace): Lsp.InlayHint =
      val found: Optional[Lsp.InlayHint] =
        more(shown.data, Methods.inlaid): (held, answered, payload) =>
          val now: Mirror = held.mirror

          answered.let(now.shift(_)).let: shift =>
            Counsels.inlaid(payload).let: inlaid =>
              val placing: Placing = Placing(now, shift)
              Rendering.inlaid(shown, inlaid, held.uri, placing, elsewhere(session))

      found.or(shown)

    def offset(mirror: Mirror, position: Lsp.Position): Int =
      mirror.offset(position.line, position.character)

    def targets(method: Text, which: Text, at: Lsp.Position, links: Boolean)
      ( using lent: Lsp.Document, room: Lsp.Workspace, emit: Emit[Lsp.Error] )
    :   List[Lsp.Target] =

      val uri: Text = lent.uri

      def query(mirror: Mirror): Data = Counsels.payload(Spot(offset(mirror, at), which))

      val found: Optional[List[Lsp.Target]] =
        reply(method, query(_)): (payload, bulk, placing) =>
          Counsels.sites(payload).let: sites =>
            Rendering.sites(sites, uri, placing, links, elsewhere(session))

      found.or(Nil)

    def coloured(portion: Mirror => Portion)
      ( using lent: Lsp.Document, room: Lsp.Workspace, emit: Emit[Lsp.Error] )
    :   Lsp.SemanticTokens =

      def query(mirror: Mirror): Data = Counsels.payload(portion(mirror))

      val found: Optional[Lsp.SemanticTokens] =
        reply(Methods.tokens, query(_)): (payload, bulk, placing) =>
          Counsels.tokens(payload).let: tokens =>
            bulk.let(Counsels.numbers(_)).let(Rendering.tokens(tokens, _, placing))

      // No tokens would be taken for a text with nothing to colour.
      if found.absent then raise(Lsp.Error(Lsp.Error.Reason.ContentModified))
      found.or(Lsp.SemanticTokens())

    try
      Lsp.listen(t"Pyrocosm", release):
        // What is said to be answered is what a tool answers first, now; or everything, if
        // no tool has registered, since one is on its way.
        negotiate: (able, derived) =>
          if !front.expect(patience) then derived else
            def gate[value](method: Text, value: Optional[value]): Optional[value] =
              if front.answered(method) then value else Unset

            val coloured: Optional[Lsp.SemanticTokensOptions] =
              gate(Methods.tokens, derived.semanticTokensProvider).let: options =>
                options.copy(range = gate(Methods.ranged, true))

            val prompted: Optional[Lsp.CompletionOptions] =
              gate(Methods.completion, derived.completionProvider).let: options =>
                options.copy(resolveProvider = gate(Methods.resolve, options.resolveProvider))

            // That more is said of what is shown is all an inlay's options say.
            val hinted: Optional[Lsp.InlayHintOptions] =
              gate(Methods.inlay, gate(Methods.inlaid, derived.inlayHintOptions))

            derived.copy
              ( documentSymbolProvider    = gate(Methods.symbols, derived.documentSymbolProvider),
                foldingRangeProvider      = gate(Methods.folds, derived.foldingRangeProvider),
                selectionRangeProvider    =
                  gate(Methods.selections, derived.selectionRangeProvider),
                semanticTokensProvider    = coloured,
                hoverProvider             = gate(Methods.hover, derived.hoverProvider),
                definitionProvider        = gate(Methods.definition, derived.definitionProvider),
                declarationProvider       = gate(Methods.declaration, derived.declarationProvider),
                typeDefinitionProvider    =
                  gate(Methods.typeDefinition, derived.typeDefinitionProvider),
                documentHighlightProvider =
                  gate(Methods.highlight, derived.documentHighlightProvider),
                completionProvider        = prompted,
                signatureHelpProvider     = gate(Methods.signature, derived.signatureHelpProvider),
                inlayHintProvider         = gate(Methods.inlay, derived.inlayHintProvider),
                inlayHintOptions          = hinted )

        ready:
          session.outlet = Told(client, workspace.capabilities)

        opened:
          front.opened(session, document.uri, document.language, document.version, document.text)

        // A change which is not of the text the front has means the two have parted: the
        // front's is thrown away, and the document opened again as the editor has it.
        changed:
          val made: List[Edit] = edits.map: edit => Edit(edit.start.n0, edit.end.n0, edit.text)

          if !front.changed(session, document.uri, document.version, made) then
            front.closed(session, document.uri)
            front.opened(session, document.uri, document.language, document.version, document.text)

        saved:
          front.saved(session, document.uri)

        closed:
          front.closed(session, document.uri)
          client.`textDocument/publishDiagnostics`(document.uri, Unset, Nil)

        documentSymbols:
          val found: Optional[List[Lsp.DocumentSymbol]] =
            reply(Methods.symbols, mirror => Unset): (payload, bulk, placing) =>
              Counsels.symbols(payload).let(Rendering.symbols(_, placing))

          found.or(Nil)

        foldingRanges:
          val found: Optional[List[Lsp.FoldingRange]] =
            reply(Methods.folds, mirror => Unset): (payload, bulk, placing) =>
              Counsels.folds(payload).let(Rendering.folds(_, placing))

          found.or(Nil)

        selectionRanges:
          val asked: List[Lsp.Position] = positions

          def query(mirror: Mirror): Data =
            Counsels.payload(Offsets(asked.map(offset(mirror, _))))

          val found: Optional[List[Lsp.SelectionRange]] =
            reply(Methods.selections, query(_)): (payload, bulk, placing) =>
              Counsels.chains(payload).let(Rendering.selections(_, asked, placing))

          found.or(asked.map { position => Lsp.SelectionRange(Lsp.Range(position, position)) })

        semanticTokens(Rendering.legend):
          coloured: mirror => Portion()

        semanticTokensRange:
          val wanted: Lsp.Range = range
          coloured: mirror => Portion(offset(mirror, wanted.start), offset(mirror, wanted.end))

        hover:
          val at: Lsp.Position = position

          def query(mirror: Mirror): Data = Counsels.payload(Spot(offset(mirror, at)))

          reply(Methods.hover, query(_)): (payload, bulk, placing) =>
            Counsels.hover(payload).let(Rendering.hover(_, placing))

        definition:
          val links: Boolean = workspace.capabilities.definitionLinks
          targets(Methods.definition, t"definition", position, links)

        declaration:
          val links: Boolean = workspace.capabilities.declarationLinks
          targets(Methods.declaration, t"declaration", position, links)

        typeDefinition:
          val links: Boolean = workspace.capabilities.typeDefinitionLinks
          targets(Methods.typeDefinition, t"typeDefinition", position, links)

        documentHighlights:
          val at: Lsp.Position = position

          def query(mirror: Mirror): Data = Counsels.payload(Spot(offset(mirror, at)))

          val found: Optional[List[Lsp.DocumentHighlight]] =
            reply(Methods.highlight, query(_)): (payload, bulk, placing) =>
              Counsels.marks(payload).let(Rendering.marks(_, placing))

          found.or(Nil)

        // More typing asks again, if nothing could be offered for the text as it was.
        complete(t"."):
          val at: Lsp.Position = position
          val why: Optional[Lsp.CompletionContext] = context
          val typed: Optional[Text] = why.let(_.triggerCharacter)
          val invoked: Boolean = why.lay(true)(_.triggerKind == 1)

          def query(mirror: Mirror): Data =
            Counsels.payload(Prompt(offset(mirror, at), typed, invoked))

          val uri: Text = document.uri

          val found: Optional[Lsp.CompletionList] =
            reply(Methods.completion, query(_)): (payload, bulk, placing) =>
              Counsels.candidates(payload).let(Rendering.candidates(_, placing, uri))

          found.or(Lsp.CompletionList(isIncomplete = true))

        resolveCompletion:
          chosen(item)

        signatureHelp(t"(", t","):
          val at: Lsp.Position = position

          def query(mirror: Mirror): Data = Counsels.payload(Prompt(offset(mirror, at)))

          reply(Methods.signature, query(_)): (payload, bulk, placing) =>
            Counsels.alternatives(payload).let(Rendering.alternatives(_))

        inlayHints:
          val wanted: Lsp.Range = range

          def query(mirror: Mirror): Data =
            Counsels.payload(Portion(offset(mirror, wanted.start), offset(mirror, wanted.end)))

          val uri: Text = document.uri

          val found: Optional[List[Lsp.InlayHint]] =
            reply(Methods.inlay, query(_)): (payload, bulk, placing) =>
              Counsels.inlays(payload).let(Rendering.inlays(_, placing, uri))

          found.or(Nil)

        resolveInlayHint:
          detailed(item)

    catch case _: Exception => ()
    finally front.end(session)
