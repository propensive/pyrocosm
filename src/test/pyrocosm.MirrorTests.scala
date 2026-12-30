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

import proscenium.List

// Alignment (doc/lsp.md §5): the shift, which moves a place from one text to another, checked
// against texts which are edited character by character; and the mirror, the front's copy of
// a document, with its lines, its recent edits and its anchors.
object MirrorTests extends Suite(m"Pyrocosm mirror tests"):
  // A text as the numbers its characters had in the old text, in order: a character which
  // was added has none, and is -1. An edit is made to it as it is to the text.
  private def edited(ids: scala.Vector[Int], edit: Edit): scala.Vector[Int] =
    ids.take(edit.start) ++ scala.Vector.fill(edit.text.s.length)(-1) ++ ids.drop(edit.end)

  // Whether an offset of the old text and one of the new are the same place: the character
  // before each is the same one, and so is the character after.
  private def same(ids: scala.Vector[Int], size: Int, old: Int, now: Int): Boolean =
    val before: Boolean = old == 0 && now == 0 || old > 0 && now > 0 && ids(now - 1) == old - 1

    val after: Boolean =
      old == size && now == ids.length || old < size && now < ids.length && ids(now) == old

    before && after

  private def forward(ids: scala.Vector[Int], size: Int, old: Int): Optional[Int] =
    scala.Range.inclusive(0, ids.length).find(same(ids, size, old, _)).getOrElse(Unset)

  private def back(ids: scala.Vector[Int], size: Int, now: Int): Optional[Int] =
    scala.Range.inclusive(0, size).find(same(ids, size, _, now)).getOrElse(Unset)

  private def strict(ids: scala.Vector[Int], size: Int, start: Int, end: Int): Optional[Extent] =
    val whole: Boolean =
      scala.Range.inclusive(start, end).forall: offset => forward(ids, size, offset).present

    if !whole then Unset
    else forward(ids, size, start).let: start => Extent(start, forward(ids, size, end).or(start))

  private def elastic(ids: scala.Vector[Int], size: Int, start: Int, end: Int): Optional[Extent] =
    if start == end then strict(ids, size, start, end) else
      def within(index: Int): Boolean = ids(index) >= start && ids(index) < end
      val left: scala.Vector[Int] = scala.Range(0, ids.length).filter(within(_)).toVector

      if left.isEmpty then Unset else Extent(left.head, left.last + 1)

  // Numbers which are the same each time, so that a failure can be found again.
  private class Chance(seed: Long):
    private var state: Long = seed

    def below(bound: Int): Int =
      state = state*6364136223846793005L + 1442695040888963407L
      (((state >>> 33) % bound.toLong).toInt + bound) % bound

  // Texts of up to two dozen characters, each edited up to five times, and every offset and
  // every extent of each moved through the shift of those edits, and through the same edits
  // as two shifts composed: how many were not as the characters themselves say, and the
  // first which was not.
  private def wrong(rounds: Int): (Int, Optional[Text]) =
    val chance: Chance = Chance(20261230L)
    var wrong: Int = 0
    var first: Optional[Text] = Unset
    var round: Int = 0

    while round < rounds do
      val size: Int = chance.below(25)
      var ids: scala.Vector[Int] = scala.Vector.range(0, size)
      var edits: scala.List[Edit] = scala.Nil
      var count: Int = 1 + chance.below(5)

      while count > 0 do
        val start: Int = chance.below(ids.length + 1)
        // The number is drawn before it is compared: `min` reads what it is called on twice.
        val reach: Int = start + chance.below(5)
        val end: Int = reach.min(ids.length)
        val edit: Edit = Edit(start, end, Text("x".repeat(chance.below(4)).nn))
        ids = edited(ids, edit)
        edits = edits :+ edit
        count -= 1

      val shift: Shift = Shift.of(edits.to(List))
      val cut: Int = chance.below(edits.length + 1)

      val twice: Shift =
        Shift.of(edits.take(cut).to(List)).andThen(Shift.of(edits.drop(cut).to(List)))

      def check(what: String, found: Optional[Any], expected: Optional[Any]): Unit =
        if found != expected then
          wrong += 1

          if first.absent then
            val was: String = String.valueOf(found).nn
            val wanted: String = String.valueOf(expected).nn
            first = s"$what of $size after $edits (cut $cut): $was, not $wanted".tt

      scala.Range.inclusive(0, size).foreach: old =>
        check(s"forward $old", shift.forward(old), forward(ids, size, old))
        check(s"forward $old, composed", twice.forward(old), forward(ids, size, old))

        scala.Range.inclusive(old, size).foreach: end =>
          val extent: Extent = Extent(old, end)
          check(s"strict $extent", shift.strict(extent), strict(ids, size, old, end))
          check(s"elastic $extent", shift.elastic(extent), elastic(ids, size, old, end))
          check(s"elastic $extent, composed", twice.elastic(extent), elastic(ids, size, old, end))

      scala.Range.inclusive(0, ids.length).foreach: now =>
        check(s"back $now", shift.back(now), back(ids, size, now))
        check(s"back $now, composed", twice.back(now), back(ids, size, now))

      round += 1

    (wrong, first)

  private val insertion: Shift = Shift(Edit(10, 10, t"abc"))
  private val deletion: Shift = Shift(Edit(10, 14, t""))
  private val replacement: Shift = Shift(Edit(10, 14, t"ab"))

  private val source: Text = t"one\r\ntwo words\n  three += 4\rfour(x)"
  private val mirror: Mirror = Mirror(source, 1)

  // A document of a hundred lines, each `line NN here`, which is twelve characters and its
  // line break.
  private val long: Text =
    Text(scala.Range(0, 100).map { line => s"line ${line + 10} here\n" }.mkString)

  private def typed(mirror: Mirror, offset: Int, count: Int): Mirror =
    var typing: Mirror = mirror
    var index: Int = 0

    while index < count do
      typing = typing.changed(typing.version + 1, List(Edit(offset + index, offset + index, t"x")))
      . or(typing)

      index += 1

    typing

  def run(): Unit =
    suite(m"A shift"):
      test(m"an offset before an insertion stays, and one after it moves by what was added"):
        (insertion.forward(4), insertion.forward(11), insertion.back(4), insertion.back(14))

      . assert(_ == (4, 14, 4, 11))

      test(m"an offset at an insertion is touched by it, and is nowhere afterwards"):
        (insertion.forward(10), insertion.back(10), insertion.back(12), insertion.back(13))

      . assert(_ == (Unset, Unset, Unset, Unset))

      test(m"an offset within what was deleted is lost, and so are the two at its edges"):
        (deletion.forward(9), deletion.forward(10), deletion.forward(12), deletion.forward(14))

      . assert(_ == (9, Unset, Unset, Unset))

      test(m"an offset after a deletion moves back by what was removed"):
        (deletion.forward(15), deletion.back(11), deletion.back(10))

      . assert(_ == (11, 15, Unset))

      test(m"an extent is moved strictly only if no change touches it, at its edges or within"):
        ( replacement.strict(Extent(2, 9)), replacement.strict(Extent(2, 10)),
          replacement.strict(Extent(11, 12)), replacement.strict(Extent(14, 20)),
          replacement.strict(Extent(15, 20)) )

      . assert(_ == (Extent(2, 9), Unset, Unset, Unset, Extent(13, 18)))

      test(m"an extent grows, elastically, by what is typed within it"):
        insertion.elastic(Extent(5, 20))

      . assert(_ == Extent(5, 23))

      test(m"what is typed at an extent's edge is outside it"):
        (insertion.elastic(Extent(10, 20)), insertion.elastic(Extent(5, 10)))

      . assert(_ == (Extent(13, 23), Extent(5, 10)))

      test(m"an extent shrinks, elastically, by what is removed of it, at either end"):
        (deletion.elastic(Extent(5, 12)), deletion.elastic(Extent(12, 20)))

      . assert(_ == (Extent(5, 10), Extent(10, 16)))

      test(m"an extent is lost, elastically, only when all of it is removed"):
        ( deletion.elastic(Extent(10, 14)), deletion.elastic(Extent(11, 13)),
          deletion.elastic(Extent(9, 14)) )

      . assert(_ == (Unset, Unset, Extent(9, 10)))

      test(m"an edit which is undone leaves a shift which changes nothing"):
        Shift.of(List(Edit(5, 5, t"abc"), Edit(5, 8, t""))).unchanged

      . assert(_ == true)

      test(m"edits which touch are one stretch, and edits apart are two"):
        val touching: Shift = Shift.of(List(Edit(5, 5, t"abc"), Edit(8, 10, t"")))
        val apart: Shift = Shift.of(List(Edit(5, 5, t"abc"), Edit(20, 22, t"")))
        (touching.size, touching.stretch(0), apart.size, apart.stretch(1))

      . assert(_ == (1, Stretch(5, 7, 3), 2, Stretch(17, 19, 0)))

      test(m"a hover two edits behind is asked where it was, and its answer put where it is"):
        val behind: Shift = Shift.of(List(Edit(500, 500, t"a"), Edit(500, 500, t"b")))
        (behind.back(310), behind.strict(Extent(306, 314)))

      . assert(_ == (310, Extent(306, 314)))

      test(m"a hover at what has just been typed has no place in the earlier text"):
        Shift.of(List(Edit(308, 308, t"a"), Edit(308, 308, t"b"))).back(310)

      . assert(_ == Unset)

      test(m"every offset and extent of five thousand edited texts is moved as its text was"):
        wrong(5000)

      . assert(_ == (0, Unset))

    suite(m"A mirror"):
      test(m"lines end as an editor counts them: at a line feed, a return, or the two together"):
        ( mirror.lines, mirror.span(0), mirror.span(1), mirror.span(2), mirror.span(3),
          mirror.span(4) )

      . assert(_ == (4, Extent(0, 3), Extent(5, 14), Extent(15, 27), Extent(28, 35), Unset))

      test(m"an offset is a line and a character, and back"):
        (mirror.position(0), mirror.position(9), mirror.position(35), mirror.offset(1, 4))

      . assert(_ == ((0, 0), (1, 4), (3, 7), 9))

      test(m"a character past its line's end is the line's end; a line past the last, the text's"):
        (mirror.offset(0, 99), mirror.offset(2, 99), mirror.offset(9, 0), mirror.offset(-1, 3))

      . assert(_ == (3, 27, 35, 0))

      test(m"edits are made one after another, each to the text the one before it left"):
        mirror.changed(2, List(Edit(0, 3, t"1"), Edit(1, 3, t"\n"))).let: changed =>
          (changed.text, changed.version, changed.lines)

      . assert(_ == (t"1\ntwo words\n  three += 4\rfour(x)", 2, 4))

      test(m"an edit which is not of the text is not made, and the front knows they have parted"):
        (mirror.changed(2, List(Edit(30, 40, t""))), mirror.changed(2, List(Edit(4, 2, t""))))

      . assert(_ == (Unset, Unset))

      test(m"a place is moved between two recent versions by the edits between them"):
        val third: Mirror = typed(mirror, 5, 2)
        val fifth: Mirror = third.changed(5, List(Edit(0, 0, t"// "))).or(third)

        ( fifth.shift(1).let(_.forward(20)), fifth.shift(3).let(_.forward(20)),
          fifth.shift(1, 3).let(_.forward(20)), fifth.shift(2, 3).let(_.back(6)),
          fifth.shift(5).let(_.unchanged) )

      . assert(_ == (25, 23, 22, Unset, true))

      test(m"a version the editor never had, or one after the version asked of, is not known"):
        val third: Mirror = typed(mirror, 5, 2)
        (third.shift(0), third.shift(4), third.shift(3, 2), third.shift(7, 7))

      . assert(_ == (Unset, Unset, Unset, Unset))

      test(m"edits nothing can want are forgotten, and an answer for a version before is stale"):
        val forgetful: Mirror = typed(mirror, 5, 4).forget(3)
        (forgetful.remembered, forgetful.shift(2), forgetful.shift(3).let(_.forward(20)))

      . assert(_ == (2, Unset, 22))

      test(m"no more than the limit's edits are kept, however far behind a tool has fallen"):
        val busy: Mirror = typed(mirror, 5, 2500)

        ( busy.remembered <= Mirror.limit + Mirror.limit/8, busy.remembered >= Mirror.limit,
          busy.shift(1), busy.shift(busy.version - 900).let(_.forward(2000)) )

      . assert(_ == (true, true, Unset, 2900))

      test(m"a warning of the saved text is put on its line forty edits after the save"):
        val saved: Mirror = Mirror(long, 20, t"5f2a")
        val now: Mirror = typed(saved, 3*13 + 4, 40)
        val warning: Extent = Extent(90*13, 90*13 + 4)

        ( now.version, now.anchor(t"5f2a").let(_.elastic(warning)),
          now.anchor(t"5f2a").let(_.elastic(warning)).let { extent => now.position(extent.start) } )

      . assert(_ == (60, Extent(90*13 + 40, 90*13 + 44), (90, 0)))

      test(m"an anchor is kept for every text saved, and each is moved to the present text"):
        val first: Mirror = typed(Mirror(long, 1, t"one"), 0, 3)
        val second: Mirror = typed(first.saved(t"two"), 200, 5)
        val third: Mirror = typed(second.saved(t"three"), 400, 7)

        ( third.anchored, third.anchor(t"one").let(_.forward(1000)),
          third.anchor(t"two").let(_.forward(1000)), third.anchor(t"three").let(_.forward(1000)),
          third.anchor(t"one").let(_.forward(100)), third.anchor(t"four") )

      . assert(_ == (List(t"three", t"two", t"one"), 1015, 1012, 1007, 103, Unset))

      test(m"a save which changes nothing anchors nothing more, and only so many saves are kept"):
        val saved: Mirror = Mirror(long, 1, t"one").saved(t"one")
        var saving: Mirror = saved
        var index: Int = 0

        while index < 100 do
          saving = typed(saving, 0, 1).saved(index.toString.tt)
          index += 1

        val kept: Int = saving.anchored.stdlib.length
        (saved.anchored, kept, saving.anchor(t"99").present, saving.anchor(t"one"))

      . assert(_ == (List(t"one"), Mirror.saves, true, Unset))

      test(m"a text replaced whole keeps no place of the one before it"):
        val whole: List[Edit] = List(Edit(0, long.length, long))
        val reloaded: Mirror = Mirror(long, 1, t"one").changed(2, whole).or(mirror)
        (reloaded.text == long, reloaded.anchor(t"one").let(_.elastic(Extent(90*13, 90*13 + 4))))

      . assert(_ == (true, Unset))

      test(m"a place which is a line is the line without its indentation"):
        (mirror.read(Place(line = 3)), mirror.read(Place(line = 1)), mirror.read(Place(line = 9)))

      . assert(_ == (Extent(17, 27), Extent(0, 3), Unset))

      test(m"a place which is a line and a column is the word which begins there"):
        (mirror.read(Place(line = 2, column = 5)), mirror.read(Place(line = 3, column = 3)))

      . assert(_ == (Extent(9, 14), Extent(17, 22)))

      test(m"or the run of operator characters, or the one character if it begins neither"):
        ( mirror.read(Place(line = 3, column = 9)), mirror.read(Place(line = 4, column = 5)),
          mirror.read(Place(line = 4, column = 99)) )

      . assert(_ == (Extent(23, 25), Extent(32, 33), Extent(35, 35)))

      test(m"a place with two columns, or with offsets, is as it was given"):
        ( mirror.read(Place(line = 2, column = 1, endColumn = 4)),
          mirror.read(Place(line = 2, column = 5, endLine = 3, endColumn = 8)),
          mirror.read(Place(start = 5, end = 8)), mirror.read(Place(start = 5)) )

      . assert(_ == (Extent(5, 8), Extent(9, 22), Extent(5, 8), Extent(5, 5)))
