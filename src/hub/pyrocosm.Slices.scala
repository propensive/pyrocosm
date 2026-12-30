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

// The diagnostics of one open document, as the front keeps them (doc/lsp.md §3.8): every
// tool's slices, each finding already where it is in the present text. A tool's slice
// replaces its earlier one of the same grade and the same kind of basis, so that its slice
// of a buffer and its slice of the saved text stand together; an edit moves every finding,
// elastically, and drops one whose place has been edited away; and what is published to an
// editor is all of them joined.
object Slices:
  // The most findings kept of one slice, the gravest first: an editor shows no more, and a
  // file with ten thousand warnings is not to be moved at every keystroke.
  val most: Int = 1000

  val none: Slices = new Slices(scala.collection.immutable.Map())

  // A finding where it is in the present text, and whose it is.
  case class Placed(extent: Extent, tool: Text, grade: Grade, finding: Finding)

  // Whose a slice is: a tool's, at a grade, of a buffer or of the saved text.
  private[pyrocosm] case class Source(tool: Text, grade: Grade, saved: Boolean)

  // The grades which say the same things of the same text, each knowing more than the one
  // before it: where two say one thing of one place, the later's is kept.
  private def rank(grade: Grade): Optional[Int] = grade match
    case Grade.Parse => 0
    case Grade.Typer => 1
    case Grade.Full  => 2
    case _           => Unset

final class Slices private
  ( slices: scala.collection.immutable.Map[Slices.Source, scala.List[Slices.Placed]] ):

  import Slices.{Placed, Source}

  // How many slices are kept, and how many findings in all.
  def sources: Int = slices.size
  def size: Int = slices.valuesIterator.map(_.length).sum

  // A tool's slice in place of its earlier one of that grade and kind of basis. A slice
  // with nothing in it withdraws what the tool had said.
  def put(tool: Text, grade: Grade, saved: Boolean, placed: scala.List[Placed]): Slices =
    val source: Source = Source(tool, grade, saved)
    val gravest: scala.List[Placed] = placed.sortBy(_.finding.gravity.ordinal).take(Slices.most)
    new Slices(if gravest.isEmpty then slices - source else slices.updated(source, gravest))

  // Every finding moved through an edit, elastically: one whose place was edited away is
  // dropped, and a slice left with none is gone.
  def moved(shift: Shift): Slices =
    if shift.unchanged || slices.isEmpty then this else
      def carried(placed: Placed): scala.List[Placed] =
        shift.elastic(placed.extent).lay(scala.Nil): extent =>
          scala.List(placed.copy(extent = extent))

      val carrying = slices.map: (source, slice) => (source, slice.flatMap(carried(_)))
      new Slices(carrying.filter(_(1).nonEmpty))

  // Without anything `tool` said: its link has gone, and its slices with it.
  def without(tool: Text): Slices = new Slices(slices.filter(_(0).tool != tool))

  // Everything every source says, in the order of the text. Where the grades of one
  // compilation say the same of the same place, the highest's is kept: a full compilation's
  // over the typer's over the parser's. What a linter or a test says is never another's.
  def joined: List[Placed] =
    val every: scala.List[Placed] = slices.valuesIterator.flatten.toList

    def key(placed: Placed): (Int, Int, Text) =
      (placed.extent.start, placed.extent.end, placed.finding.message)

    val best: scala.collection.immutable.Map[(Int, Int, Text), Int] =
      every.foldLeft(scala.collection.immutable.Map[(Int, Int, Text), Int]()): (best, placed) =>
        Slices.rank(placed.grade).lay(best): rank =>
          if best.get(key(placed)).exists(_ >= rank) then best else best.updated(key(placed), rank)

    def highest(placed: Placed): Boolean =
      Slices.rank(placed.grade).lay(true)(best.get(key(placed)).contains(_))

    val kept: scala.List[Placed] = every.filter(highest(_))

    def order(placed: Placed): (Int, Int, Int, String, Int, String) =
      ( placed.extent.start, placed.extent.end, placed.finding.gravity.ordinal, placed.tool.s,
        placed.grade.ordinal, placed.finding.message.s )

    kept.distinctBy(order(_)).sortBy(order(_)).to(List)
