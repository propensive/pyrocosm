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

// Excluded from the umbrella: `Language` (cosmopolite), which would outrank this package's own
// definitions, since a wildcard import beats a package member declared in another file.
import soundness.{Codecs as _, Language as _, *}

// Phrasing content: the things which occur *within* a line of text. Comparable to Markdown's
// inline nodes, with its two kinds of emphasis (stress and importance), and richer in the ways
// an application needs —
// keystrokes, highlighted code, mathematics, quantities, references and semantic symbols — so
// that a renderer can give each the treatment its medium affords.
object Inline:
  // Where a link leads: out to a URL, inward to an action the application handles, or to a
  // page of this application by its root-absolute path, and a place on it. A local destination
  // is stable across processes, as an action's handle is not, so it can be bookmarked and
  // opened directly; the frontend tells the application which page was opened as an
  // `Event.Located`.
  enum Destination derives Discernible:
    case External(url: Text)
    case Internal(action: Action)
    case Local(path: Text, fragment: Optional[Text] = Unset)

  // Plain text as a one-element phrase, the commonest case.
  def text(text: Text): List[Inline] = List(Textual(text))

  // A text, and a glyph, in a tone: the mark beside a result, the word of a verdict.
  def toned(tone: Tone, text: Text): Inline = Toned(tone, List(Textual(text)))
  def glyph(tone: Tone, glyph: Glyph): Inline = Toned(tone, List(Symbol(glyph)))

  // A swatch of anything which is a colour: iridescence's, or a packed `Chroma`.
  def swatch[colour: Chromatic](colour: colour): Inline = Swatch(Block.Rgb.of(colour))

  // A colour in a line of text: its swatch, and beside it what it is in hexadecimal, as code.
  def colour(colour: Block.Rgb): Inline =
    val code: Inline = Snippet(Language.Plain, List(Token.plain(colour.hex)))
    Phrase(List(Swatch(colour), Textual(t" "), code))

  object Amount:
    // A quantity's units exist only at the type level, so they are captured as text when the
    // phrase is made; that is what lets an amount travel over the wire and still render with
    // the right units and scaling.
    inline def of[units <: Measure](quantity: Quantity[units]): Amount =
      Amount(quantity.value, Quantity.units[units])

  // The unstyled text of a phrase, for a plain renderer, a title attribute, or a width estimate.
  def plain(content: List[Inline]): Text = content.map { (inline: Inline) => inline.plain }.join

  // A fulminate message as a phrase: its nested emphasis levels collapse to the model's one.
  def message(message: Message): List[Inline] =
    message.fold[List[Inline]](Nil): (acc, next, level) =>
      (if level == 0 then Textual(next) else Emphasis(text(next))) :: acc

    . reverse

  // The TEL codecs, anchored here so that they resolve from any package. They are derived in
  // `Codecs`, a sibling object, because a derived decoder fails to typecheck under capture
  // checking for an enum with a singleton case when an `Encodable` given for the same type is in
  // lexical scope; the companion holds only aliases.
  given telEncodable: Inline is Tel.Encodable = Codecs.inlineEncodable
  given telDecodable: Inline is Tel.Decodable = Codecs.inlineDecodable

  // The schema BinTEL is written under, anchored here as the codecs are, so that a consumer's
  // derivation finds it rather than deriving the model itself, which it cannot.
  given telSchematic: Inline is stratiform.Tels.Schematic over Tels.Type = inlineTelSchematic

enum Inline:
  case Textual(text: Text)
  case Phrase(content: List[Inline])                // a run of phrasing which belongs together
  case Emphasis(content: List[Inline])              // stress: italic where the medium has it
  case Strong(content: List[Inline])                // importance: bold
  case Toned(tone: Tone, content: List[Inline])
  case Snippet(language: Language, tokens: List[Token])
  case Keystroke(keypress: Keypress)
  case Link(destination: Inline.Destination, content: List[Inline])
  case Math(math: archimedes.Math)
  case Symbol(glyph: Glyph)
  case Reference(id: Text)                  // an identifier or hash, e.g. a test id
  case Amount(value: Double, units: Text)   // a quantity in base units; the renderer scales it
  case Numeral(value: Double, precision: Optional[Int] = Unset)
  // A small image set in the line with the text: by URL, or as SVG markup (`<svg …>`), which is
  // drawn in the text's own colour and at its size, so a glyph beside a name follows the theme;
  // `alt` is what a medium without images shows, and what a plain rendering says.
  case Icon(source: Text, alt: Text)
  // A phrase with a note shown beside it on demand — a gloss, an abbreviation's expansion, a
  // term's definition — as a tooltip where the medium has one; a plain rendering is the
  // content alone.
  case Annotated(content: List[Inline], note: List[Inline])
  // A small square of a colour, set in the line with the text, to show the colour which the
  // text beside it names: wherever a particular colour is meant, this is how it is shown. A
  // plain rendering says it in hexadecimal.
  case Swatch(colour: Block.Rgb)
  // A toggle of the wildcard import of the page at `path` — a package's — into the reader's
  // `Purview`, and a button bookmarking the page there; each labelled. Both are the frontend's
  // to act on, not the application's, and a medium without a purview shows nothing.
  case Import(path: Text, label: Text)
  case Bookmark(path: Text, label: Text)

  // A fieldless product, not a singleton: deriving the TEL decoder for this enum with a singleton
  // case fails under capture checking (see the `Min` reproduction in the Soundness issue). Revert
  // to `case Break` when that is fixed.
  case Break()

  // This inline with `inlines` applied to every inline of it and `tokens` to every token of
  // its code, its own parts first and itself last, as `Block#transform` does for a block.
  def transform
    ( inlines: Inline => Inline = (inline: Inline) => inline,
      tokens:  Token => Token   = (token: Token) => token )
  :   Inline =

    def phrasing(content: List[Inline]): List[Inline] =
      content.map(_.transform(inlines, tokens))

    val inner: Inline = this match
      case Phrase(content)            => Phrase(phrasing(content))
      case Emphasis(content)          => Emphasis(phrasing(content))
      case Strong(content)            => Strong(phrasing(content))
      case Toned(tone, content)       => Toned(tone, phrasing(content))
      case Snippet(language, code)    => Snippet(language, code.map(tokens))
      case Link(destination, content) => Link(destination, phrasing(content))
      case Annotated(content, note)   => Annotated(phrasing(content), phrasing(note))
      case other                      => other

    inlines(inner)

  def plain: Text = this match
    case Textual(text)         => text
    case Phrase(content)       => Inline.plain(content)
    case Emphasis(content)     => Inline.plain(content)
    case Strong(content)       => Inline.plain(content)
    case Toned(_, content)     => Inline.plain(content)
    case Snippet(_, tokens)    => tokens.map { (token: Token) => token.text }.join
    case Keystroke(keypress)   => keypress.show
    case Link(_, content)      => Inline.plain(content)
    case Math(_)               => "…"
    case Symbol(glyph)         => glyph.toString.tt
    case Reference(id)         => id
    case Amount(value, units)  => t"${value.toString} $units"
    case Numeral(value, _)     => value.toString.tt
    case Icon(_, alt)          => alt
    case Annotated(content, _) => Inline.plain(content)
    case Swatch(colour)        => colour.hex
    case Import(_, _)          => t""
    case Bookmark(_, _)        => t""
    case Break()               => "\n"
