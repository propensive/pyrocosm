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
import parsing.trackPositions
import strategies.throwUnsafely

// Pyrocosm has a `Tels` of its own, the service tested here, which the umbrella's wildcard
// would hide behind stratiform's, the type of a schema.
import _root_.pyrocosm.Tels
import proscenium.List

// A TEL document checked against a schema the tool ships: the schema read from a resource,
// every fault found rather than the first, and each said at its place in the file.
object TelsTests extends Suite(m"Pyrocosm TEL schema tests"):
  private def schema: stratiform.Tels = Tels.schema(t"pyrocosm/tels-test.schema.tel")
  private def document(text: Text): Tel = text.read[Tel]

  private val sound: Text = t"tel 1.0\n\nname demo\nmodule\n  name core\n  port 8080\n"
  private val misnamed: Text = t"tel 1.0\n\nname demo\nmodule\n  name core\n  colour red\n"

  // Three faults: a keyword the document does not have, a module without its name, and a port
  // which is not a number.
  private val broken: Text =
    t"tel 1.0\n\nname demo\ncolour red\nmodule\n  port 8080\nmodule\n  name web\n  port eighty\n"

  private def found(text: Text): List[Tels.Fault] =
    Tels.faults(document(text), schema, Tel.Validator.Registry.builtins)

  private def reported(text: Text): List[Block.Diagnostic] =
    val tel: Tel = document(text)
    Tels.diagnostics(t"demo.tel", tel, found(text))()

  def run(): Unit =
    suite(m"Schemas"):
      test(m"a schema among the resources is read, and is valid"):
        schema.name

      . assert(_ == t"tels-test")

      test(m"a schema which is not among the resources is a panic"):
        try
          Tels.schema(t"pyrocosm/absent.schema.tel")
          false
        catch case _: Throwable => true

      . assert(_ == true)

      test(m"a schema's text which is not a schema raises the TEL error"):
        safely(Tels.reconstruct(t"tel 1.0\n\ndocument\n  field name Nothing\n")).absent

      . assert(_ == true)

    suite(m"Faults"):
      test(m"a document the schema accepts has no faults"):
        found(sound)

      . assert(_ == Nil)

      test(m"one fault is found, with the path of what it concerns"):
        found(misnamed).map(_.pointer).join(t" ")

      . assert(_ == t"/module/0/colour")

      test(m"every fault is found, not the first alone"):
        found(broken).size

      . assert(_ == 3)

      test(m"without validators, the shape alone is checked, and a pattern is not"):
        Tels.faults(document(broken), schema).size

      . assert(_ == 2)

      test(m"an action's errors are accrued as a schema's are"):
        val tel: Tel = document(broken)
        Tels.faults(tel)(Tel.Type.assign(tel, schema)).size

      . assert(_ == 2)

    suite(m"Diagnostics"):
      test(m"a document without faults has no diagnostics"):
        reported(sound)

      . assert(_ == Nil)

      test(m"a fault is a failure at its own line of the file"):
        reported(misnamed).map: (diagnostic: Block.Diagnostic) =>
          (diagnostic.tone, diagnostic.location.let(_.path), diagnostic.location.let(_.line))

      . assert(_ == List((Tone.Failure, t"demo.tel", 6)))

      test(m"several faults are each at their line, a missing member at its parent's"):
        reported(broken).map(_.location.let(_.line).lay(t"none")(_.show)).join(t" ")

      . assert(_ == t"4 5 9")

      test(m"without a code of the tool's, a fault has the TEL error's"):
        val tel: Tel = document(misnamed)
        val faults: List[Tels.Fault] = Tels.faults(tel, schema)
        Tels.diagnostics(t"demo.tel", tel, faults)().map(_.code) == faults.map(_.error.bolt)

      . assert(_ == true)

      test(m"a tool puts a fault in its own words, under its own code, in its own tone"):
        val tel: Tel = document(misnamed)
        val code: fulminate.Bolt = CliBolts(CliBolts.usage)

        val faults: List[Tels.Fault] = Tels.faults(tel, schema)

        val diagnostics: List[Block.Diagnostic] =
          Tels.diagnostics(t"demo.tel", tel, faults, Tone.Warning)
            ( (fault: Tels.Fault) => t"no `${fault.components.last.or(t"")}` here",
              (fault: Tels.Fault) => code.carrying(fault.error.bolt) )

        val codes: List[Optional[fulminate.Bolt]] = faults.map: (fault: Tels.Fault) =>
          code.carrying(fault.error.bolt)

        (diagnostics.map(_.tone), diagnostics.map(_.message), diagnostics.map(_.code) == codes)

      . assert(_ == (List(Tone.Warning), List(List(Block.paragraph(t"no `colour` here"))), true))

      test(m"given the text, a fault with a span has an excerpt of it"):
        val tel: Tel = document(misnamed)

        Tels.diagnostics(t"demo.tel", tel, Tels.faults(tel, schema), source = misnamed)()
        . map(_.excerpt.size)

      . assert(_ == List(1))
