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

// The front's copy of one open document of one session (doc/lsp.md §5.1): its text as the
// editor has it now, with its version; where each line starts; the recent edits, by which a
// place is moved between two recent versions; an anchor for each text saved in the session,
// by which what a tool says of the file on disk is moved to the present text; and every
// tool's diagnostics, each already where it is in the present text (`Slices`).
//
// A mirror is a value, and each edit makes another: a request reads the one it began with
// while the editor types. Offsets are UTF-16 code units, which is what the front tells an
// editor its positions are in, so a line and a character are had by subtraction.
object Mirror:
  // How many recent edits are kept at most, however far a tool has fallen behind: an answer
  // for a version older than the oldest kept is stale. And how many saved texts are anchored:
  // an anchor costs one shift, and a session may save without end.
  val limit: Int = 1000
  val saves: Int = 64

  // The edits which took one version to the next, as one shift.
  case class Move(from: Int, to: Int, shift: Shift)

  // A text which was saved, by its digest, and the version of the buffer which was that
  // text. The newest's shift is from its text to the present one; each older one's is to
  // the text of the next newer, so that an edit moves one anchor and not all of them. Its
  // lines are kept, and its text is not: a tool which knows only a line of the saved text
  // is answered by where that line was.
  case class Mooring(digest: Text, version: Int, shift: Shift, lines: Lines)

  // Where the lines of a text are, without the text. A line ends after its `\n`, its
  // `\r\n`, or a `\r` with no `\n` after it, as an editor counts them; so the last line may
  // be empty.
  object Lines:
    def apply(string: String): Lines =
      def paired(index: Int): Boolean =
        index + 1 < string.length && string.charAt(index + 1) == '\n'

      // A line's text ends before its break, which is one character or two.
      val ends: Array[Int] =
        Array.gather[Int]: ends =>
          var index: Int = 0

          while index < string.length do
            val char: Char = string.charAt(index)
            if char == '\r' then ends.add(index)
            if char == '\n' && (index == 0 || string.charAt(index - 1) != '\r') then ends.add(index)
            if char == '\r' && paired(index) then index += 1
            index += 1

          ends.add(string.length)

      val starts: Array[Int] =
        Array.gather[Int]: starts =>
          starts.add(0)
          var index: Int = 0

          while index < string.length do
            val char: Char = string.charAt(index)
            if char == '\n' || char == '\r' && !paired(index) then starts.add(index + 1)
            index += 1

      new Lines(starts, ends, string.length)

  final class Lines private[Mirror] (starts: Array[Int], ends: Array[Int], val length: Int):
    def count: Int = starts.length

    // The line an offset is on, from zero: the last which starts at or before it.
    def line(offset: Int): Int =
      var low: Int = 0
      var high: Int = starts.length - 1

      while low < high do
        val middle: Int = (low + high + 1) >>> 1
        // `middle` is within `low` and `high`, which are within the array
        if starts.readUnchecked(middle) <= offset then low = middle else high = middle - 1

      low

    // The extent of a line, without the line break which ends it: absent if there is no
    // such line.
    def span(line: Int): Optional[Extent] =
      // `line` is checked to be one of the text's, and there is an end for every start
      if line < 0 || line >= count then Unset
      else Extent(starts.readUnchecked(line), ends.readUnchecked(line))

    // An offset as a line and a character, both from zero; and back. A line past the last
    // is the end of the text, and a character past the end of its line is the line's end,
    // which is how an editor's position past a line's end is to be taken.
    def position(offset: Int): (Int, Int) =
      val within: Int = offset.max(0).min(length)
      val line0: Int = line(within)
      // `line0` is a line of the text
      (line0, within - starts.readUnchecked(line0))

    def offset(line: Int, character: Int): Int =
      if line < 0 then 0
      else span(line).lay(length): span => (span.start + character.max(0)).min(span.end)

  // A document as it was opened: `digest` is the file's on disk, where the editor's text is
  // the same as the file's, which is anchored to the opening version.
  def apply(text: Text, version: Int, digest: Optional[Text] = Unset): Mirror =
    val moorings: scala.List[Mooring] =
      digest.lay(scala.Nil: scala.List[Mooring]): digest =>
        scala.List(Mooring(digest, version, Shift.none, Lines(text.s)))

    new Mirror(text, version, scala.Nil, 0, moorings, Slices.none)

  private val brackets: String = "()[]{}.,;'\"`"

  private def word(char: Char): Boolean =
    java.lang.Character.isLetterOrDigit(char) || char == '_' || char == '$'

  private def operator(char: Char): Boolean =
    !word(char) && !java.lang.Character.isWhitespace(char) && brackets.indexOf(char.toInt) < 0

final class Mirror private
  ( val text:     Text,
    val version:  Int,
    moves:        scala.List[Mirror.Move],
    count:        Int,
    moorings:     scala.List[Mirror.Mooring],
    slices:       Slices ):

  import Mirror.{Lines, Mooring, Move}

  private val string: String = text.s
  private def version0: Int = version
  def length: Int = string.length

  // ── lines ────────────────────────────────────────────────────────────────────────────────

  private lazy val layout: Lines = Lines(string)

  def lines: Int = layout.count
  def line(offset: Int): Int = layout.line(offset)
  def span(line: Int): Optional[Extent] = layout.span(line)
  def position(offset: Int): (Int, Int) = layout.position(offset)
  def offset(line: Int, character: Int): Int = layout.offset(line, character)

  // A place a tool gave, as an extent of this text (§5.6): its offsets, if it has them; a
  // line, from 1, as the line without its indentation; a line and a column, from 1, as the
  // word or the run of operator characters which begins there, or one character if neither
  // does; two lines and columns as they are. Absent if the text has no such line.
  def read(place: Place): Optional[Extent] = located(place, layout, Shift.none)

  // A place of another text, whose lines are `basis` if they are known, as an extent of
  // this one, which `shift` takes that text to. What is given exactly is moved elastically.
  // A line is found where it was and moved, and its indentation, or the word which begins
  // at a column of it, is then read from this text: if nothing has touched it, it is what
  // it was, and if something has, it is what is there now.
  private def located(place: Place, basis: Optional[Lines], shift: Shift): Optional[Extent] =
    val limit: Int = basis.lay(Int.MaxValue)(_.length)

    def exact(start: Int): Optional[Extent] =
      val from: Int = start.max(0).min(limit)
      shift.elastic(Extent(from, place.end.or(start).min(limit).max(from)))

    def lined(lines: Lines, line: Int, span: Extent): Optional[Extent] =
      place.column.lay(shift.elastic(span).let(indented(_))): column =>
        val start: Int = (span.start + (column - 1).max(0)).min(span.end)

        def begun: Optional[Extent] =
          if start >= span.end then shift.strict(Extent(start, start))
          else shift.elastic(Extent(start, start + 1)).let: one =>
            val limit: Int = layout.span(layout.line(one.start)).lay(length)(_.end)
            Extent(one.start, run(one.start, limit))

        place.endColumn.lay(begun): column =>
          val last: Int = place.endLine.or(line) - 1
          shift.elastic(Extent(start, lines.offset(last, column - 1).max(start)))

    def byLine: Optional[Extent] = basis.let: lines =>
      place.line.let: line => lines.span(line - 1).let(lined(lines, line, _))

    place.start.lay(byLine)(exact(_))

  private def indented(span: Extent): Extent =
    var start: Int = span.start

    def blank: Boolean = java.lang.Character.isWhitespace(string.charAt(start))
    while start < span.end && blank do start += 1

    Extent(start, span.end)

  // Where the word, or the run of operator characters, or the one character at `start` ends.
  private def run(start: Int, limit: Int): Int =
    if start >= limit then start else
      val wordy: Boolean = Mirror.word(string.charAt(start))
      val symbolic: Boolean = Mirror.operator(string.charAt(start))
      var end: Int = start + 1

      def alike: Boolean =
        if wordy then Mirror.word(string.charAt(end))
        else symbolic && Mirror.operator(string.charAt(end))

      def more: Boolean = end < limit && alike

      while more do end += 1
      end

  // ── edits ────────────────────────────────────────────────────────────────────────────────

  // The mirror once the editor has made `edits`, one after another, each to the text the one
  // before it left, and called the result `version`. Absent if an edit is not of the text
  // it would be made to: the front and the editor have then parted, which neither should.
  def changed(version: Int, edits: List[Edit]): Optional[Mirror] =
    var changing: Optional[String] = string

    edits.each: edit =>
      changing = changing.let: text =>
        if edit.start < 0 || edit.end < edit.start || edit.end > text.length then Unset
        else text.substring(0, edit.start).nn + edit.text.s + text.substring(edit.end).nn

    changing.let: changed =>
      val shift: Shift = Shift.of(edits)
      val moved: scala.List[Move] = Move(this.version, version, shift) :: moves

      // The oldest edits go, a batch at a time, so that an edit does not count a thousand.
      val brimming: Boolean = count + 1 >= Mirror.limit + Mirror.limit/8
      val kept: scala.List[Move] = if brimming then moved.take(Mirror.limit) else moved
      val counted: Int = if brimming then Mirror.limit else count + 1

      val carried: scala.List[Mooring] =
        if moorings.isEmpty then moorings else
          val newest: Mooring = moorings.head
          newest.copy(shift = newest.shift.andThen(shift)) :: moorings.tail

      new Mirror(changed.tt, version, kept, counted, carried, slices.moved(shift))

  // The mirror once its text has been saved: the text's digest is anchored to this version.
  // The anchor before it, whose shift came to this text, is left as it is.
  def saved(digest: Text): Mirror =
    val same: Boolean =
      moorings.headOption.exists: newest => newest.digest == digest && newest.shift.unchanged

    if same then this else
      val anchored: scala.List[Mooring] = Mooring(digest, version, Shift.none, layout) :: moorings
      new Mirror(text, version, moves, count, anchored.take(Mirror.saves), slices)

  // The mirror without the edits nothing can want: those up to `oldest`, the oldest version
  // any tool's level or any request still being answered is of.
  def forget(oldest: Int): Mirror =
    val wanted: scala.List[Move] = moves.takeWhile(_.to > oldest)
    new Mirror(text, version, wanted, wanted.length, moorings, slices)

  // How many recent edits are kept, and the digests of the saved texts which are anchored,
  // the newest first.
  def remembered: Int = count
  def anchored: List[Text] = moorings.map(_.digest).to(List)

  // ── alignment ────────────────────────────────────────────────────────────────────────────

  // What took the text of version `from` to that of version `to`, which is the present one
  // unless another is named: by it an answer for the version a tool has is moved to the
  // version a request was made at, and a request's place taken back. Absent if either is
  // not a version whose edits are kept, in which case the answer is stale.
  def shift(from: Int, to: Int = version): Optional[Shift] =
    if from == to then (if known(from) then Shift.none else Unset) else
      var shift: Optional[Shift] = Unset
      var found: Boolean = false
      var remaining: scala.List[Move] = moves.dropWhile(_.to != to)

      while !found && remaining.nonEmpty do
        val move: Move = remaining.head
        shift = shift.lay(move.shift)(move.shift.andThen(_))
        found = move.from == from
        remaining = remaining.tail

      if found then shift else Unset

  private def known(version: Int): Boolean =
    def moved(move: Move): Boolean = move.from == version || move.to == version
    version == this.version || moves.exists(moved(_))

  // What takes the saved text of `digest` to the present text: absent if no text of that
  // digest was saved in this session, or was the file's when the document was opened. Then
  // nothing is known of where its places are now, and none is guessed.
  def anchor(digest: Text): Optional[Shift] = moored(digest).let(_(0))

  private def moored(digest: Text): Optional[(Shift, Lines)] =
    var shift: Optional[Shift] = Unset
    var lines: Optional[Lines] = Unset
    var remaining: scala.List[Mooring] = moorings

    while lines.absent && remaining.nonEmpty do
      val mooring: Mooring = remaining.head
      shift = shift.lay(mooring.shift)(mooring.shift.andThen(_))
      if mooring.digest == digest then lines = mooring.lines
      remaining = remaining.tail

    lines.let: lines => shift.let((_, lines))

  // ── diagnostics ──────────────────────────────────────────────────────────────────────────

  // The mirror once `tool` has published a slice: every finding it has for this document at
  // `grade`, of a version of the buffer or of the saved text of a digest. Each finding is put
  // where it is in the present text, and one which is nowhere in it is left out. The slice
  // takes the place of the tool's earlier one of that grade and that kind of basis.
  //
  // Absent, and nothing changed, if the slice is of a text nobody has: a version whose edits
  // are no longer kept, or a digest which is no anchor's. A place given as a line can be
  // read only where that text's lines are known, which they are of a saved text and of the
  // present version, and not of an earlier one.
  def published
    ( tool:     Text,
      grade:    Grade,
      version:  Optional[Int],
      digest:   Optional[Text],
      findings: Findings )
  :   Optional[Mirror] =

    def saved: Optional[(Shift, Optional[Lines])] =
      digest.let(moored(_)).let: (shift, lines) => (shift, Optional(lines))

    val basis: Optional[(Shift, Optional[Lines])] = version.lay(saved): version =>
      shift(version).let((_, if version == this.version then layout else Unset))

    basis.let: (shift, lines) =>
      val placed: scala.List[Slices.Placed] = findings.findings.stdlib.flatMap: finding =>
        val place: Place =
          Place
            ( finding.start, finding.end, finding.line, finding.column, finding.endLine,
              finding.endColumn )

        located(place, lines, shift).lay(scala.Nil: scala.List[Slices.Placed]): extent =>
          scala.List(Slices.Placed(extent, tool, grade, finding))

      val kept: Slices = slices.put(tool, grade, version.absent, placed)
      new Mirror(text, version0, moves, count, moorings, kept)

  // The mirror without anything `tool` has published: its link has gone.
  def withdrawn(tool: Text): Mirror =
    new Mirror(text, version, moves, count, moorings, slices.without(tool))

  // What an editor is shown of this document: every source's findings, joined, each where it
  // is in the present text.
  def diagnostics: List[Slices.Placed] = slices.joined
  def findings: Int = slices.size
