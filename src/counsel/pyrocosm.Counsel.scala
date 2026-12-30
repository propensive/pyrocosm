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

import soundness.*

// The vocabulary of the language server (doc/lsp.md §4): what the front, in the hub, and the
// tools which answer it say to each other over the channel of §3.4. Everything here is BinTEL
// under a schema derived from these types, and nothing here knows of LSP's JSON. The front
// and every tool depend on this module, and on no more of each other.
//
// The types are as the wire has them be (§4.1): the channel's messages are one flat enum; a
// method's payload is a document of its own, which follows the message which announces it as
// a raw frame; a payload is a record of scalars and of lists of flat records; and an
// enumeration with no fields is a scalar.

// A part of a text: offsets from the start of the basis's text, in UTF-16 code units, the end
// exclusive. That is what the compiler's positions and the JVM's strings are; the front
// converts to lines and characters, in whatever encoding the editor agreed.
case class Extent(start: Int, end: Int)

// A replacement of the text between two offsets, which are those of the version before it.
case class Edit(start: Int, end: Int, text: Text)

// Where something is, from a tool which may not know offsets: offsets if it has them, and
// otherwise a line, from 1, and a column, from 1, if it has one. The front makes an extent of
// it from the basis's text: a point becomes the token it begins, a line the line without its
// indentation.
case class Place
  ( start:     Optional[Int] = Unset,
    end:       Optional[Int] = Unset,
    line:      Optional[Int] = Unset,
    column:    Optional[Int] = Unset,
    endLine:   Optional[Int] = Unset,
    endColumn: Optional[Int] = Unset )

// The level a tool's knowledge of a document has reached, or the source of a slice of
// diagnostics: Fever's and Fury's three, and one for each other source.
enum Grade:
  case Parse, Typer, Full, Lint, Test, Docs

// How grave a finding is.
enum Gravity:
  case Error, Warning, Information, Hint

// What a tool wants to be asked or told (§3.5): a method of LSP's or one of the front's own;
// its role (`primary`, `embellisher`, `publisher`, `observer`); the kinds of document it is
// for (`scala`, …); what it wants to be given; whether, as an observer, it wants each
// change's text; and the longest it expects to take, in milliseconds.
case class Interest
  ( method: Text,
    role:   Text,
    kinds:  List[Text],
    keys:   List[Text],
    text:   Boolean,
    budget: Int )

// Another place a finding concerns.
case class Bearing
  ( path:      Text,
    message:   Text,
    start:     Optional[Int] = Unset,
    end:       Optional[Int] = Unset,
    line:      Optional[Int] = Unset,
    column:    Optional[Int] = Unset,
    endLine:   Optional[Int] = Unset,
    endColumn: Optional[Int] = Unset )

// One diagnostic of a slice (§4.6): where it is in the slice's basis, as a `Place` has it;
// how grave; its bolt code or a rule's; its message in plain text; where its code is
// explained; LSP's two tags; the other places it concerns; a reference by which its fix is
// asked for; and the address of the definition it is within, by which it is shown if its
// text is unknown.
case class Finding
  ( gravity:    Gravity,
    message:    Text,
    start:      Optional[Int]  = Unset,
    end:        Optional[Int]  = Unset,
    line:       Optional[Int]  = Unset,
    column:     Optional[Int]  = Unset,
    endLine:    Optional[Int]  = Unset,
    endColumn:  Optional[Int]  = Unset,
    code:       Optional[Text] = Unset,
    link:       Optional[Text] = Unset,
    unused:     Boolean        = false,
    deprecated: Boolean        = false,
    detail:     List[Block]    = Nil,
    bearings:   List[Bearing]  = Nil,
    fix:        Optional[Text] = Unset,
    within:     Optional[Text] = Unset )

// The payload of `Publish`, a slice of diagnostics: every finding one source has for one
// document at one grade. (Not `Slice`, which Soundness exports, and which every tool would
// then have to exclude.)
case class Findings(findings: List[Finding])

// What a symbol is (§4.3), which the front makes LSP's kinds of symbol and of completion from.
enum Sort:
  case Package, Class, Trait, Object, Enum, EnumCase, Type, OpaqueType, TypeParameter, Val, Var,
    Def, Given, Extension, Constructor, Parameter, Field, Test, Suite

// What a fold is of.
enum Folding:
  case Comment, Imports, Region

// A symbol of a document's outline, and the payload of the answer to `documentSymbol` (§4.7):
// its number among the others and its parent's; its name; what follows its name in the source
// up to its body; what it is; the extent of the whole of it, and of its name; its address, if
// it has one; and whether it is deprecated. Every offset is of the basis its `Answer` names.
case class Landmark
  ( ordinal:    Int,
    name:       Text,
    sort:       Sort,
    start:      Int,
    end:        Int,
    nameStart:  Int,
    nameEnd:    Int,
    parent:     Optional[Int]  = Unset,
    detail:     Text           = t"",
    key:        Optional[Text] = Unset,
    deprecated: Boolean        = false )

case class Symbols(symbols: List[Landmark])

// What may be folded away, and the payload of the answer to `foldingRange`.
case class Fold(start: Int, end: Int, sort: Folding)
case class Folds(folds: List[Fold])

// The payload of the query of `selectionRange`: the offsets asked about. And of its answer:
// for each, in their order, the extents which enclose it, the innermost first.
case class Offsets(offsets: List[Int])
case class Nest(extents: List[Extent])
case class Chains(chains: List[Nest])

// The payload of the query of the tokens: the part of the text wanted, if not all of it, and
// the stamp of the tokens the asker already has. And of the answer: a stamp, which changes
// when the tokens do, and how many there are. The tokens themselves follow as a second raw
// frame (§4.8), which is no document: see `Legend`.
case class Portion
  ( start: Optional[Int] = Unset, end: Optional[Int] = Unset, previous: Optional[Text] = Unset )

case class Tokens(stamp: Text, count: Int)

// The kinds and the modifiers of a token (§4.8): one legend everywhere, so that the same
// numbers colour code in an editor, in a terminal and on the web. A token is four integers:
// its start, as the distance from the start of the token before it; its length; its kind,
// which is its place among `kinds`; and its modifiers, a bit for each of `modifiers`.
object Legend:
  // A word is one of the first six. A name is a `term` or a `typal` where no more is known
  // of it, and otherwise its sort, of which a test and a suite are not kinds of token.
  val words: List[Text] =
    List(t"keyword", t"modifier", t"operator", t"string", t"number", t"comment", t"term", t"typal")

  val sorts: List[Sort] =
    List(Sort.values.filter { sort => sort != Sort.Test && sort != Sort.Suite }*)

  val kinds: List[Text] = words + sorts.map(Counsels.word(_))

  // Where a name stands; what is written on a declaration; where a declaration stands; and
  // what only typing tells.
  val modifiers: List[Text] =
    List
      ( t"definition", t"capture", t"lazy", t"inline", t"transparent", t"open", t"infix", t"into",
        t"given", t"abstract", t"erased", t"tracked", t"consume", t"update", t"local",
        t"capability", t"deprecated", t"library" )

  def kind(name: Text): Optional[Int] = at(kinds, name)
  def kind(sort: Sort): Optional[Int] = kind(Counsels.word(sort))
  def bit(name: Text): Optional[Int] = at(modifiers, name).let(1 << _)

  private def at(names: List[Text], name: Text): Optional[Int] =
    val index: Int = names.stdlib.indexOf(name)
    if index < 0 then Unset else index

// What is said on the channel. `size` is the length of the payload which follows as a raw
// frame, and is absent where there is none; `bulk` that of a second raw frame, which is no
// document, after it. A document is a `session` and a `path`: an
// editor's session, and the file's canonical absolute path. A basis is a `version` of the
// session's buffer, or the `digest` of the saved text; one of the two is given.
enum Counsel:
  // From the front: a document's events, for the primary and for each observer.
  case Opened(session: Text, path: Text, kind: Text, version: Int, size: Optional[Int])
  case Changed(session: Text, path: Text, version: Int, edits: List[Edit])
  case Saved(session: Text, path: Text, version: Int, digest: Text)
  case Closed(session: Text, path: Text)

  // From the front: a document's configuration, which is Fury's to say (§3.6).
  case Configured
    ( session:   Text,
      path:      Text,
      build:     Text,
      module:    Text,
      universe:  Text,
      compiler:  Text,
      release:   Text,
      options:   List[Text],
      classpath: List[Text],
      sources:   List[Text],
      output:    Optional[Text],
      ready:     Boolean,
      stamp:     Text )

  // From the front: a request of the primary, with the method's own payload; and that the
  // request of an id is no longer wanted.
  case Ask
    ( id:      Text,
      method:  Text,
      session: Text,
      path:    Text,
      version: Optional[Int],
      digest:  Optional[Text],
      budget:  Int,
      size:    Optional[Int] )

  case Cancel(id: Text)

  // From a tool: its interests and the command which starts it, at the start and whenever
  // they change.
  case Register(tool: Text, release: Text, launcher: List[Text], interests: List[Interest])

  // From Fever: a level of a document has reached a version.
  case Level(session: Text, path: Text, grade: Grade, version: Int)

  // From a tool: what was asked for, with its basis; or that it could not be answered, and
  // why (`unknown`, `stale`, `unavailable`, `cancelled`, `crashed`); or how far it has got.
  case Answer
    ( id:      Text,
      version: Optional[Int],
      digest:  Optional[Text],
      size:    Optional[Int],
      bulk:    Optional[Int] = Unset )

  case Failed(id: Text, reason: Text, detail: Text)
  case Progress(id: Text, permille: Int, stage: Text)

  // From a tool: a slice of diagnostics, which is the payload. A slice of the saved text
  // names no session, since it is true for all.
  case Publish
    ( session: Optional[Text],
      path:    Text,
      grade:   Grade,
      version: Optional[Int],
      digest:  Optional[Text],
      size:    Optional[Int] )

  // From a tool: a build or a run which no request asked for; and something to log, or to
  // show the user.
  case Activity
    ( token:    Text,
      title:    Text,
      permille: Optional[Int],
      stage:    Text,
      done:     Boolean )

  case Notice(importance: Text, message: Text, show: Boolean)

  // From a tool: its copy of a document's text is no longer the editor's, as it finds when a
  // change's edits are not of the text it has. The front opens the document to it again,
  // with the whole text as it then is (§3.9); until it does, the tool knows nothing of it.
  case Reopen(session: Text, path: Text)

  // From a tool: something an editor was given has changed, and should be asked for again
  // (`tokens`, and later `lenses`, `hints`, `values`, `diagnostics`), for one document of a
  // session, or for all.
  case Refresh(aspect: Text, session: Optional[Text], path: Optional[Text])

  // From either: the link is alive.
  case Beat(sent: Long)

object Counsels:
  // The derivations below need a tactic for a malformed document; a failure is an exception
  // here, and an absent result to a caller. It is vouched pure, as `Channel.derivation`'s is,
  // which this module does not have: a derived instance must be pure where it is used under
  // capture checking, and there the throwing strategy is a tracked capability.
  private given throwing: [error <: Hazard] => Tactic[error] =
    scala.caps.unsafe.unsafeAssumePure[Tactic[error]](Tactic.Throw[error]())

  // An enumeration with no fields is a scalar: its case's name, in kebab case, which is a
  // bare word of TEL and not the nested select a derived codec would write (§4.1, rule 5).
  def word(value: Any): Text =
    value.toString.replaceAll("([a-z])([A-Z])", "$1-$2").nn.toLowerCase.nn.tt

  private def named[value](values: scala.Array[value])(text: Text): Optional[value] =
    values.find(word(_) == text).map(Optional(_)).getOrElse(Unset)

  private def scalar[value]: value is Tel.Encodable =
    Tel.Encodable(() => Morphology.Str, Tel.Nature.Scalar): value => Tel.scalar(word(value))

  private def parsed[value](expected: Text)(decode: Text => Optional[value])
  :   value is Tel.Decodable =

    Tel.Decodable(() => Morphology.Str, Tel.Nature.Scalar): tel =>
      val text = tel.primaryAtom
      decode(text).or(abort(Tel.Error(Tel.Error.Reason.NotScalar(text, expected))))

  given gradeSchematic: Grade is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given gradeEncodable: Grade is Tel.Encodable = scalar
  given gradeDecodable: Grade is Tel.Decodable = parsed(t"grade")(named(Grade.values))
  given gravitySchematic: Gravity is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given gravityEncodable: Gravity is Tel.Encodable = scalar
  given gravityDecodable: Gravity is Tel.Decodable = parsed(t"gravity")(named(Gravity.values))
  given sortSchematic: Sort is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given sortEncodable: Sort is Tel.Encodable = scalar
  given sortDecodable: Sort is Tel.Decodable = parsed(t"sort")(named(Sort.values))
  given foldingSchematic: Folding is Tels.Schematic over Tels.Type = () => Tels.Scalar(Array.empty)
  given foldingEncodable: Folding is Tel.Encodable = scalar
  given foldingDecodable: Folding is Tel.Decodable = parsed(t"folding")(named(Folding.values))

  // The channel's schema, derived from the enum.
  lazy val schema: Tels = Tels.tels[Counsel](t"pyrocosm-counsel")

  // What this build can read: an acceptance (BinTEL §8.4) of the channel's one form. A later
  // build which adds a message is a second form, named ahead of this one.
  private lazy val accepting: Tel.Acceptance.Typed[Tuple1[Counsel]] =
    Tel.Acceptance[Tuple1[Counsel]]()

  def acceptance: Tel.Acceptance = accepting.acceptance

  // The acceptance as it is sent, a framed BinTEL document, at the start of every link; and
  // the acceptance the other end sent, if that is what `data` is.
  lazy val offer: Data = acceptance.framed

  def offered(data: Data): Optional[Tel.Acceptance] =
    try Tel.Acceptance(data) catch case _: Exception => Unset

  // A message as the other end has said it can read it: a framed BinTEL document under the
  // first form of the channel its acceptance names that this build can serve. Absent if it
  // names none.
  def write(message: Counsel, theirs: Tel.Acceptance): Optional[Data] =
    try message.fulfil(theirs).let(_.document) catch case _: Exception => Unset

  // A message read from a document written to this build's acceptance. Absent if the
  // document is of no form this build accepts.
  def read(data: Data): Optional[Counsel] =
    try accepting.read(data) catch case _: Exception => Unset

  // The service a hub which fronts a language server advertises, with the port the tools'
  // links are made to (§3.4); a hub without it fronts none.
  val service: Text = t"counsel"

  // The length of the payload a message announces, if it announces one; and the message as
  // it announces a payload of that length, or none.
  def size(message: Counsel): Optional[Int] = message match
    case message: Counsel.Opened  => message.size
    case message: Counsel.Ask     => message.size
    case message: Counsel.Answer  => message.size
    case message: Counsel.Publish => message.size
    case _                        => Unset

  def sized(message: Counsel, size: Optional[Int]): Counsel = message match
    case message: Counsel.Opened  => message.copy(size = size)
    case message: Counsel.Ask     => message.copy(size = size)
    case message: Counsel.Answer  => message.copy(size = size)
    case message: Counsel.Publish => message.copy(size = size)
    case message                  => message

  // The length of the second raw frame a message announces, and the message as it announces
  // one of that length, or none: an answer alone may.
  def bulk(message: Counsel): Optional[Int] = message match
    case message: Counsel.Answer => message.bulk
    case _                       => Unset

  def bulked(message: Counsel, bulk: Optional[Int]): Counsel = message match
    case message: Counsel.Answer => message.copy(bulk = bulk)
    case message                 => message

  // A document's text as the payload of the `Opened` which announces it, and back: UTF-8. A
  // surrogate with no partner is written as one character and read as one, so every offset
  // after it stands.
  def payload(text: Text): Data =
    import codepages.utf8Codepage
    text.in[Data]

  def text(payload: Data): Text = payload.utf8

  // A slice as the payload of the `Publish` which announces it, and back.
  def payload(findings: Findings): Data = unsafely(findings.bintel)

  def findings(payload: Data): Optional[Findings] =
    try Bintel.read[Findings](payload) catch case _: Exception => Unset

  // Each other payload, as that of the `Ask` or the `Answer` which announces it, and back.
  def payload(symbols: Symbols): Data = unsafely(symbols.bintel)
  def payload(folds: Folds): Data = unsafely(folds.bintel)
  def payload(offsets: Offsets): Data = unsafely(offsets.bintel)
  def payload(chains: Chains): Data = unsafely(chains.bintel)
  def payload(portion: Portion): Data = unsafely(portion.bintel)
  def payload(tokens: Tokens): Data = unsafely(tokens.bintel)

  def symbols(payload: Data): Optional[Symbols] =
    try Bintel.read[Symbols](payload) catch case _: Exception => Unset

  def folds(payload: Data): Optional[Folds] =
    try Bintel.read[Folds](payload) catch case _: Exception => Unset

  def offsets(payload: Data): Optional[Offsets] =
    try Bintel.read[Offsets](payload) catch case _: Exception => Unset

  def chains(payload: Data): Optional[Chains] =
    try Bintel.read[Chains](payload) catch case _: Exception => Unset

  def portion(payload: Data): Optional[Portion] =
    try Bintel.read[Portion](payload) catch case _: Exception => Unset

  def tokens(payload: Data): Optional[Tokens] =
    try Bintel.read[Tokens](payload) catch case _: Exception => Unset

  // Integers as a raw frame, four bytes each, the most significant first; and back, if the
  // frame is of whole integers. A file's tokens travel so (`Legend`), four integers each.
  def bulk(numbers: Array[Int]): Data =
    Array.gather[Byte]: bytes =>
      var index: Int = 0

      while index < numbers.length do
        // `index` is less than the array's length
        val number: Int = numbers.readUnchecked(index)
        bytes.add((number >>> 24).toByte)
        bytes.add((number >>> 16).toByte)
        bytes.add((number >>> 8).toByte)
        bytes.add(number.toByte)
        index += 1

  def numbers(bulk: Data): Optional[Array[Int]] =
    if bulk.length%4 != 0 then Unset else
      Array.gather[Int]: numbers =>
        var index: Int = 0

        while index < bulk.length do
          // `index` is a multiple of four below the length, which is one: so are the three
          // after it
          def byte(offset: Int): Int = bulk.readUnchecked(index + offset) & 0xff
          numbers.add(byte(0) << 24 | byte(1) << 16 | byte(2) << 8 | byte(3))
          index += 4
