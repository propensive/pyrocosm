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

// Excluded from the umbrella: `Channel` (anticipation's, of a colour), which would outrank this
// package's own, since a wildcard import beats a package member declared in another file.
import soundness.{Channel as _, *}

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

// What is said on the channel. `size` is the length of the payload which follows as a raw
// frame, and is absent where there is none. A document is a `session` and a `path`: an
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
  case Answer(id: Text, version: Optional[Int], digest: Optional[Text], size: Optional[Int])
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

  // From either: the link is alive.
  case Beat(sent: Long)

object Counsels:
  // The derivations below need a tactic for a malformed document; a failure is an exception
  // here, and an absent result to a caller.
  import Channel.derivation.throwing

  // An enumeration with no fields is a scalar: its case's name, in lower case, which is a
  // bare word of TEL and not the nested select a derived codec would write (§4.1, rule 5).
  private def named[value](values: scala.Array[value])(text: Text): Optional[value] =
    values.find(_.toString.tt.lower == text).map(Optional(_)).getOrElse(Unset)

  private def scalar[value]: value is Tel.Encodable =
    Tel.Encodable(() => Morphology.Str, Tel.Nature.Scalar): value =>
      Tel.scalar(value.toString.tt.lower)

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

  // The codec of the links, which carry documents already written, as the bus's does: the
  // channel is given the acceptance schema, which never differs, so that it is the
  // acceptances exchanged over a link, and not that comparison, which decide what its two
  // ends can say.
  lazy val codec: Channel.Codec[Data] =
    Channel.Codec(t"pyrocosm-counsel", Tels.Axiom.acceptance, data => data, data => data)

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
