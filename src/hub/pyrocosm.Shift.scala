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

// A stretch of an old text which was replaced, from `start` to `end`, and the length of what
// replaced it: an insertion is a stretch of no length, a deletion one replaced by nothing.
case class Stretch(start: Int, end: Int, length: Int):
  def delta: Int = length - (end - start)

// What a sequence of edits comes to (doc/lsp.md §5.2): the stretches of the old text which
// were replaced, each with the length of what replaced it, in order, and with unchanged text
// between each and the next. It is how the front, and only the front, moves a place from one
// text to another: a tool answers for the text it has, and the editor has moved on.
//
// A shift is made from one edit, and two are composed into one, so that a file's thousands
// of tokens are moved through an afternoon's edits as cheaply as through one: moving an
// offset is a search for the stretch before it.
//
// A place which a change so much as touches is not somewhere else afterwards, but gone, and
// each method here says so by giving nothing: a place is never guessed (§5.10).
object Shift:
  val none: Shift = new Shift(Array.gather[Stretch] { stretches => () })

  def apply(edit: Edit): Shift =
    if edit.start == edit.end && edit.text.length == 0 then none
    else new Shift(Array.gather[Stretch](_.add(Stretch(edit.start, edit.end, edit.text.length))))

  // The shift of edits made one after another, each to the text the one before it left, as
  // an editor sends them.
  def of(edits: List[Edit]): Shift = edits.fuse(none)(state.andThen(Shift(next)))

final class Shift private (stretches: Array[Stretch]):
  val size: Int = stretches.length
  def unchanged: Boolean = size == 0

  // Where each stretch's replacement starts in the new text.
  private lazy val places: Array[Int] =
    Array.gather[Int]: places =>
      var delta: Int = 0
      var index: Int = 0

      while index < size do
        // `index` is less than `size`, the length of `stretches`
        val stretch: Stretch = stretches.readUnchecked(index)
        places.add(stretch.start + delta)
        delta += stretch.delta
        index += 1

  def stretch(index: Int): Optional[Stretch] =
    // `index` is checked to be within `stretches`
    if index >= 0 && index < size then stretches.readUnchecked(index) else Unset

  // The last stretch which starts at or before an offset of the old text, or of the new,
  // or -1 if none does.
  private def last(offset: Int, old: Boolean): Int =
    var low: Int = -1
    var high: Int = size - 1

    while low < high do
      val middle: Int = (low + high + 1) >>> 1

      // `middle` is above `low`, which is -1 at least, and no more than `high`, which is
      // within both arrays, which have one length
      val start: Int =
        if old then stretches.readUnchecked(middle).start else places.readUnchecked(middle)

      if start <= offset then low = middle else high = middle - 1

    low

  // How far the new text is ahead of the old once the stretch at `index` has passed.
  private def ahead(index: Int): Int =
    if index < 0 then 0 else
      // `index` is one `last` gave, and is not negative: it is within both arrays
      val stretch: Stretch = stretches.readUnchecked(index)
      places.readUnchecked(index) + stretch.length - stretch.end

  // An offset of the old text in the new: absent if a change touches it.
  def forward(offset: Int): Optional[Int] =
    val index: Int = last(offset, true)
    if stretch(index).lay(false)(offset <= _.end) then Unset else offset + ahead(index)

  // An offset of the new text in the old: absent if it touches what a change put there.
  def back(offset: Int): Optional[Int] =
    val index: Int = last(offset, false)

    stretch(index).lay(offset): stretch =>
      // `index` is one a stretch was found at
      val end: Int = places.readUnchecked(index) + stretch.length
      if offset <= end then Unset else offset - end + stretch.end

  // An extent of the old text in the new, if no change touches it, at its edges or within:
  // for what is true of an exact piece of text.
  def strict(extent: Extent): Optional[Extent] =
    val index: Int = last(extent.end, true)

    if stretch(index).lay(false)(_.end >= extent.start) then Unset
    else Extent(extent.start + ahead(index), extent.end + ahead(index))

  // An extent of the old text in the new, its start and its end moving apart or together as
  // text is added or removed within it: absent only when all of it has been removed. What
  // is typed at its edge is outside it. For what is probably still true until someone looks
  // again. An extent of no length is one only for as long as nothing touches it.
  def elastic(extent: Extent): Optional[Extent] =
    if extent.start >= extent.end then strict(extent) else
      val first: Int = last(extent.start, true)
      val final0: Int = last(extent.end, true)

      val start: Int = stretch(first).lay(extent.start): stretch =>
        // `first` is one a stretch was found at
        if extent.start > stretch.end then extent.start + ahead(first)
        else places.readUnchecked(first) + stretch.length

      val end: Int = stretch(final0).lay(extent.end): stretch =>
        // `final0` is one a stretch was found at
        if extent.end > stretch.end then extent.end + ahead(final0)
        else places.readUnchecked(final0)

      if start < end then Extent(start, end) else Unset

  // This shift and then `next`, which is of the text this one leaves, as one. Where a change
  // of the one touches a change of the other, the two are one stretch.
  def andThen(next: Shift): Shift =
    if next.unchanged then this else if unchanged then next else
      new Shift
        ( Array.gather[Stretch]: composed =>
          var mine: Int = 0
          var theirs: Int = 0
          var lead: Int = 0

          while mine < size || theirs < next.size do
            // The next change of either, by where it is in the text between the two; and
            // then every change of either which touches it, or touches one which does.
            val low: Int =
              val here: Int = if mine < size then places.readUnchecked(mine) else Int.MaxValue
              val there: Int = next.stretch(theirs).lay(Int.MaxValue)(_.start)
              here.min(there)

            var high: Int = low
            var gained: Int = 0
            var removed: Int = 0
            var added: Int = 0
            var joining: Boolean = true

            while joining do
              joining = false

              // Both indices are checked against the length of the two arrays
              if mine < size && places.readUnchecked(mine) <= high then
                val stretch: Stretch = stretches.readUnchecked(mine)
                high = high.max(places.readUnchecked(mine) + stretch.length)
                gained += stretch.delta
                mine += 1
                joining = true

              next.stretch(theirs).let: stretch =>
                if stretch.start <= high then
                  high = high.max(stretch.end)
                  removed += stretch.end - stretch.start
                  added += stretch.length
                  theirs += 1
                  joining = true

            val start: Int = low - lead
            lead += gained
            val end: Int = high - lead
            val length: Int = high - low - removed + added
            if start != end || length != 0 then composed.add(Stretch(start, end, length)) )
