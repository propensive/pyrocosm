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

import textMetrics.uniformMetric

// The Pyrocosm wordmark that heads `<tool> about`, with the tool's own name beside it, sitting
// on the same baseline, and every character tinted along the diagonal from yellow at the top
// left to red at the bottom right. Spaces are left untinted, so that no escape is spent on them,
// and a terminal without colour shows the wordmark plain.
object Banner:
  private val pyrocosm: List[Text] =
    List
      ( t"▄▄──▄▄",
        t"██  ██ ▄▄ ▄▄ ▄▄─▄▄ ▄▄─▄▄ ▄▄─▄▄ ▄▄─▄▄ ▄▄─▄▄ ▄▄─▄▄─▄▄",
        t"██──▀▀ ██ ██ ██    ██ ██ ██    ██ ██ ▀▀─▄▄ ██ ██ ██",
        t"▀▀     ▀▀─██ ▀▀    ▀▀─▀▀ ▀▀─▀▀ ▀▀─▀▀ ▀▀─▀▀ ▀▀ ▀▀ ▀▀",
        t"       ▀▀─▀▀" )

  // The letters of the tools' names, three rows each, in the wordmark's style.
  private val letters: Map[Char, List[Text]] =
    Map
      ( 'a' -> List(t"▄─▄", t"█─█", t"▀ ▀"),
        'e' -> List(t"▄─▄", t"█─ ", t"▀─▀"),
        'f' -> List(t"▄─▄", t"█─ ", t"▀  "),
        'i' -> List(t"▄", t"█", t"▀"),
        'l' -> List(t"▄  ", t"█  ", t"▀─▀"),
        'm' -> List(t"▄─▄─▄", t"█ █ █", t"▀ ▀ ▀"),
        'r' -> List(t"▄─▄", t"█▄▀", t"▀ ▀"),
        'u' -> List(t"▄ ▄", t"█ █", t"▀─▀"),
        'v' -> List(t"▄ ▄", t"█ █", t" ▀ "),
        'y' -> List(t"▄ ▄", t"▀─█", t"▀─▀") )

  // The characters of a text, in order.
  private def characters(text: Text): List[Char] = text.chars.to[List]

  // `name` in the letters above, a space between each; `Unset` if it has a letter there is no
  // art for.
  private def word(name: Text): Optional[List[Text]] =
    val glyphs: List[Optional[List[Text]]] =
      characters(name.lower).map { (char: Char) => letters.at(char) }

    // The letters' rows side by side: the first row of each, then the rest of each.
    def rows(glyphs: List[List[Text]]): List[Text] =
      val heads: List[Text] = glyphs.bind:
        case head :: _ => List(head)
        case _         => Nil

      val tails: List[List[Text]] = glyphs.map:
        case _ :: tail => tail
        case _         => Nil

      if heads.nil then Nil else heads.join(t" ") :: rows(tails)

    if glyphs.nil || glyphs.exists(_.absent) then Unset
    else rows(glyphs.map(_.or(Nil)))

  // The wordmark, and below it the tool's name, its top row on the wordmark's last, eight
  // columns to the right of the `y`'s tail; just the wordmark if the name cannot be spelled.
  private def art(name: Text): List[Text] =
    word(name).lay(pyrocosm): word =>
      (pyrocosm.reverse, word) match
        case (tail :: above, top :: rest) =>
          val indent: Text = t"".pad(tail.length + 8)
          val first: Text = t"${tail.pad(tail.length + 8)}$top"
          above.reverse + (first :: rest.map { (row: Text) => t"$indent$row" })

        case _ =>
          pyrocosm

  private val yellow: Int = 0xffd700
  private val red: Int = 0xe01b24

  // The colour `fraction` of the way from yellow to red, each channel blended linearly: both
  // ends are rich in red, so the blend passes through orange, never through a muddy brown.
  private def blend(fraction: Double): Chroma =
    def channel(shift: Int): Int =
      val from: Int = (yellow >> shift) & 0xff
      val to: Int = (red >> shift) & 0xff
      (from + (to - from)*fraction).round.toInt << shift

    Chroma(channel(16) | channel(8) | channel(0))

  // The art's characters tinted along the diagonal: how far each is from the top left, as rows
  // and columns travelled, each scaled to the art's height and width, over how far the furthest
  // character (not space) is, since the art's bottom-right corner may be blank.
  def lines(name: Text): List[Teletype] =
    val art: List[Text] = Banner.art(name)
    val width: Int = art.fold(0) { (widest: Int, line: Text) => widest.max(line.length) }
    val height: Int = art.fold(0) { (count: Int, line: Text) => count + 1 }

    def distance(row: Int, column: Int): Double =
      column.toDouble/(width - 1) + row.toDouble/(height - 1)

    // Every character of the art, with the row and the column it is at.
    val placed: List[(Char, Int, Int)] = art.indexed.bind: (line: Text, row: Ordinal) =>
      characters(line).indexed.map { (char: Char, column: Ordinal) => (char, row.n0, column.n0) }

    val furthest: Double =
      placed.fold(0.0): (furthest: Double, place: (Char, Int, Int)) =>
        if place(0) == ' ' then furthest else furthest.max(distance(place(1), place(2)))

    art.indexed.map: (line: Text, row: Ordinal) =>
      characters(line).indexed.fold(e""): (teletype: Teletype, place: (Char, Ordinal)) =>
        val char: Char = place(0)
        val glyph: Teletype = e"${char.show}"

        if char == ' ' then teletype.append(glyph)
        else teletype.append(e"${Fg(blend(distance(row.n0, place(1).n0)/furthest))}($glyph)")
