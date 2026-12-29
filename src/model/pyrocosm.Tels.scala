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

import codepages.utf8Codepage
import dysasymptotics.linearSize
import errorDiagnostics.emptyDiagnostics

// What every tool does to a TEL document read from a file. Before parsing it, `headed` prepends
// the `tel 1.0` header the file may omit, and says how many lines it added, so that a position
// in the parsed document can be given in the file's own lines. After parsing it, a document
// which has a schema is checked against it in three steps, each a method here, so that no tool
// writes them out again: `schema` reads a schema the tool ships among its resources, `faults`
// finds everything the schema has against a document, and `diagnostics` says each fault at its
// place in the file.
object Tels:
  def headed(text: Text): (Text, Int) =
    if text.trim.starts(t"tel ") then (text, 0) else (t"tel 1.0\n\n$text", 2)

  // One thing a schema has against a document: the TEL error, the path of what it concerns,
  // and where that is in the text the document was read from. The span is empty where the
  // fault has no place of its own, as a missing member has none, or where the document was
  // read without its positions (`parsing.trackPositions`).
  case class Fault(error: Tel.Error, path: Telp, span: Span):
    // The path as it is written, `/` for the document itself.
    def pointer: Text = path.encode

    // The path's components, the outermost first: each a keyword, or the index (from zero) of
    // one of a repeated field's compounds.
    def components: List[Text] = path.components

  // The faults as they are accrued. An `Error`, because what a `validate` boundary accrues
  // must be one; it is never raised.
  private case class Faults(latest: List[Fault] = Nil)
  extends Error(m"the document has ${latest.size} faults"):
    // Kept latest first, as each is added to the front; `items` has them as they were found.
    def items: List[Fault] = latest.reverse
    def add(fault: Fault): Faults = Faults(fault :: latest)

  // A schema from its text: the document's shape, then the battery of checks which make it a
  // valid schema.
  def reconstruct(source: Text): stratiform.Tels raises Tel.Error =
    stratiform.Tels.Validation.validate(source.read[Tel].as[stratiform.Tels])

  // A schema a tool ships as a resource of its jar. It is read through the thread-context
  // classloader, since under Burdock the system one sees only the launcher's own jar. A schema
  // which is absent or malformed is a defect of the tool's build, never of a user's file, so
  // it is a panic; a tool which wants to say so in its own words reads the resource itself,
  // and calls `reconstruct`.
  def schema(resource: Text): stratiform.Tels =
    val source: Text = Classloader.threadContext.resource(resource).let(_.utf8).or:
      panic(m"the schema $resource is not among the resources")

    recover:
      case error: Tel.Error => panic(m"the schema $resource is malformed: ${error.message}")

    . protect(reconstruct(source))

  // Every fault `schema` finds in a document, in the order they are found, where failing fast
  // would stop at the first. Without `validators`, the document's shape alone is checked: no
  // named validator is run, and no scalar is held to its pattern. A tool with validators of
  // its own passes its registry, and one with none passes `Tel.Validator.Registry.builtins`.
  def faults
    ( tel:        Tel,
      schema:     stratiform.Tels,
      validators: Optional[Tel.Validator.Registry] = Unset )
  :   List[Fault] =

    validators.lay(faults(tel)(Tel.Type.assign(tel, schema))):
      (validators: Tel.Validator.Registry) =>
        faults(tel)(Tel.Type.assign(tel, schema, validators))

  // Every `Tel.Error` an action raises about a document, for a check which is not a plain
  // assignment of a schema. A fault takes the span of its focus; one whose focus has none is
  // looked for in the document by its path, and one with no focus at all has the error's own.
  def faults(tel: Tel)(action: (Tactic[Tel.Error], Foci[Tel.Focus]) ?=> Any): List[Fault] =
    val found: Faults =
      validate[Tel.Focus](Faults()):
        case error: Tel.Error =>
          val fault: Fault =
            prior.lay(Fault(error, Telp.Root, error.span)): (focus: Tel.Focus) =>
              val span: Span = if focus.span.exists then focus.span else focus.withSpan(tel).span
              Fault(error, focus.pointer, span)

          accrual.add(fault)

      . protect:
          action
          ()

    found.items

  // The line (from one) a fault is reported at: its own, where it has a span, or else that of
  // the nearest compound above it which the document has a position for. So a missing member
  // is reported at the compound which lacks it, not at the top of the file.
  def line(tel: Tel, fault: Fault): Optional[Int] =
    def at(components: List[Text]): Optional[Int] =
      if components.nil then Unset
      else tel.locateKey(Telp(components)).lay(at(components.reverse.skip(1).reverse))(_.line)

    if fault.span.exists then fault.span.startLine.let(_.n1)
    else at(fault.components.reverse.skip(1).reverse)

  // Each fault as a diagnostic at its line of the file `path` names (`line`), or at the file
  // alone where the document has no position for it or for anything above it. `explain` puts
  // a fault in the tool's words, and `code` gives it the tool's code; without them a fault
  // says what the TEL error says, under the TEL error's code. Given the text the document was
  // read from, a fault with a span has an excerpt of the lines around it, with the span marked.
  def diagnostics
    ( path:   Text,
      tel:    Tel,
      faults: List[Fault],
      tone:   Tone           = Tone.Failure,
      source: Optional[Text] = Unset )
    ( explain: Fault => Text                     = (fault: Fault) => fault.error.message.text,
      code:    Fault => Optional[fulminate.Bolt] = coded )
  :   List[Block.Diagnostic] =

    val lines: Optional[List[Block.Line]] = source.let(TelSyntax.lines(_))

    faults.map: (fault: Fault) =>
      val column: Optional[Int] =
        if fault.span.exists then fault.span.startColumn.let(_.n1) else Unset

      val location: Block.Location = Block.Location(path, line(tel, fault), column)

      val style: Block.Note.Style =
        if tone == Tone.Failure then Block.Note.Style.Erroneous else Block.Note.Style.Caution

      val excerpt: List[Block] = lines.lay(Nil): (lines: List[Block.Line]) =>
        Block.Note.of(fault.span, style).lay(Nil): (note: Block.Note) =>
          List(Block.Code.excerpt(Language.Tel, lines, List(note)))

      Block.Diagnostic
        ( tone, location, List(Block.paragraph(explain(fault))), excerpt, code = code(fault) )

  // The code of a fault with none of the tool's: the TEL error's own, where it has one.
  def coded(fault: Fault): Optional[fulminate.Bolt] =
    if fault.error.bolt.coded then fault.error.bolt else Unset
