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

// Lengths of time as every tool reads and shows them: `--invite-expiry 30m`, `--budget 1.5h`,
// a script's run time, a daemon's uptime, the age of a record. One grammar — a number, whole or
// decimal, and a unit, `ms`, `s`, `m`, `h` or `d`, with a bare number meaning seconds — and
// one rendering: the coarsest non-zero unit first, down to seconds (`5s`, `2m 5s`, `1h 0m 5s`,
// `2d 1h 0m 5s`), or milliseconds below a second (`420ms`). Relative times within the hour are
// words ("just now", "8 minutes ago"), in the reader's language where one is given; beyond it,
// the clock time today, the day and month this year, and the full date otherwise.
object Timing:
  private val units: List[(Text, Double)] =
    List(t"ms" -> 0.001, t"s" -> 1.0, t"m" -> 60.0, t"h" -> 3600.0, t"d" -> 86400.0)

  // The duration `text` names, or `Unset` if it is zero, negative or not of the grammar.
  def parse(text: Text): Optional[Duration] =
    val trimmed: Text = text.trim

    def suffixed(entry: (Text, Double)): Boolean = trimmed.ends(entry(0))

    val unit: Optional[(Text, Double)] = units.filter(suffixed(_)).head

    val number: Text = unit.lay(trimmed): (suffix, _) =>
      trimmed.keep(trimmed.length - suffix.length)

    val factor: Double = unit.lay(1.0)(_(1))

    safely(number.trim.as[Double]).let: count =>
      if count > 0.0 then (count*factor)*Second else Unset

  // The duration as the number of milliseconds it covers.
  def millis(duration: Duration): Long = (duration.value*1000.0).toLong

  def show(duration: Duration): Text = show(millis(duration))

  // `millis`, rendered: the coarsest unit present first, and every unit down to seconds after
  // it; `420ms` below a second.
  def show(millis: Long): Text =
    if millis < 1000L then t"${millis.max(0L).show}ms" else
      val seconds: Long = millis/1000L
      val days: Long = seconds/86400L
      val hours: Long = seconds%86400L/3600L
      val minutes: Long = seconds%3600L/60L
      val rest: Long = seconds%60L

      if days > 0 then t"${days.show}d ${hours.show}h ${minutes.show}m ${rest.show}s"
      else if hours > 0 then t"${hours.show}h ${minutes.show}m ${rest.show}s"
      else if minutes > 0 then t"${minutes.show}m ${rest.show}s"
      else t"${rest.show}s"

  // The languages `ago` has words for: those Pyrocosm's interface is written in (`Tongue`).
  val spoken: List[Text] =
    List(t"en", t"fr", t"de", t"es", t"it", t"pt", t"pl", t"ru", t"zh", t"ja", t"tr", t"id", t"ko")

  // The language of a code, without its region, where `ago` has words for it; English if not.
  private def tongue(language: Text): Text =
    val primary: Text = language.s.takeWhile(_ != '-').toLowerCase.nn.tt
    if spoken.has(primary) then primary else t"en"

  // "Just now", for less than a second ago.
  private def justNow(tongue: Text): Text = tongue match
    case t"fr" => t"à l'instant"
    case t"de" => t"gerade eben"
    case t"es" => t"ahora mismo"
    case t"it" => t"proprio ora"
    case t"pt" => t"agora mesmo"
    case t"pl" => t"przed chwilą"
    case t"ru" => t"только что"
    case t"zh" => t"刚刚"
    case t"ja" => t"たった今"
    case t"tr" => t"az önce"
    case t"id" => t"baru saja"
    case t"ko" => t"방금"
    case _     => t"just now"

  // A count of minutes or of seconds ago, as each language says it: with its plural, which is
  // one of three forms in Polish and Russian, and no form at all in those which do not inflect.
  private def elapsed(count: Long, minutes: Boolean, tongue: Text): Text =
    val n: Text = count.toString.tt
    def unit(minute: Text, second: Text): Text = if minutes then minute else second

    def plural(one: Text, many: Text): Text = if count == 1L then one else many

    // The Slavic forms: one for a count ending in 1 (Russian) or for 1 itself (Polish), one for
    // a count ending in 2, 3 or 4, and one for the rest; the teens take the last.
    val teen: Boolean = count%100L >= 11L && count%100L <= 14L
    val few: Boolean = !teen && count%10L >= 2L && count%10L <= 4L

    def slavic(one: Boolean, single: Text, some: Text, many: Text): Text =
      if one then single else if few then some else many

    tongue match
      case t"fr" =>
        t"il y a $n ${plural(unit(t"minute", t"seconde"), unit(t"minutes", t"secondes"))}"

      case t"de" =>
        t"vor $n ${plural(unit(t"Minute", t"Sekunde"), unit(t"Minuten", t"Sekunden"))}"

      case t"es" =>
        t"hace $n ${plural(unit(t"minuto", t"segundo"), unit(t"minutos", t"segundos"))}"

      case t"it" =>
        t"$n ${plural(unit(t"minuto", t"secondo"), unit(t"minuti", t"secondi"))} fa"

      case t"pt" =>
        t"há $n ${plural(unit(t"minuto", t"segundo"), unit(t"minutos", t"segundos"))}"

      case t"pl" =>
        val word: Text =
          slavic
            ( count == 1L,
              unit(t"minutę", t"sekundę"),
              unit(t"minuty", t"sekundy"),
              unit(t"minut", t"sekund") )

        t"$n $word temu"

      case t"ru" =>
        val word: Text =
          slavic
            ( !teen && count%10L == 1L,
              unit(t"минуту", t"секунду"),
              unit(t"минуты", t"секунды"),
              unit(t"минут", t"секунд") )

        t"$n $word назад"

      case t"zh" => t"$n ${unit(t"分钟", t"秒")}前"
      case t"ja" => t"$n ${unit(t"分", t"秒")}前"
      case t"tr" => t"$n ${unit(t"dakika", t"saniye")} önce"
      case t"id" => t"$n ${unit(t"menit", t"detik")} yang lalu"
      case t"ko" => t"$n${unit(t"분", t"초")} 전"
      case _     => t"$n ${plural(unit(t"minute", t"second"), unit(t"minutes", t"seconds"))} ago"

  // How long ago `instant` was, in a reader's language: the one their locale reads in, which
  // an interface opened for an `Audience` has (`audience.locale()`).
  def ago[languages](instant: Instant over Unix, locale: Locale[languages]): Text =
    ago(instant, aviation.now(), locale.language.code)

  def ago[languages]
    ( instant: Instant over Unix, now: Instant over Unix, locale: Locale[languages] )
  :   Text =

    ago(instant, now, locale.language.code)

  // An instant as a clock time, if it is today's; as a day and a month, if this year's; and
  // otherwise as a date: in the zone of this machine, and in the words and the order the
  // language of `tongue0` has for a date. The JDK's `java.time`, here and nowhere else:
  // Soundness has no short date or time format which follows a locale
  // (propensive/soundness#2954).
  private def dated(instant: Instant over Unix, now: Instant over Unix, tongue0: Text): Text =
    val then0: java.time.ZonedDateTime =
      java.time.Instant.ofEpochMilli(instant.long).nn.atZone(java.time.ZoneId.systemDefault).nn

    val today: java.time.ZonedDateTime =
      java.time.Instant.ofEpochMilli(now.long).nn.atZone(java.time.ZoneId.systemDefault).nn

    val sameDay: Boolean = then0.toLocalDate == today.toLocalDate
    val sameYear: Boolean = then0.getYear == today.getYear

    // English keeps the day before the month, as it always has here; any other language
    // has the order and the month's name its own conventions give.
    val formatter: java.time.format.DateTimeFormatter =
      if sameDay then java.time.format.DateTimeFormatter.ofPattern("HH:mm").nn
      else if tongue0 == t"en" then
        java.time.format.DateTimeFormatter.ofPattern
          ( if sameYear then "d MMM" else "d MMM yyyy", java.util.Locale.ENGLISH )
        . nn
      else
        java.time.format.DateTimeFormatter.ofLocalizedPattern
          ( if sameYear then "MMMd" else "yMMMd" )
        . nn
        . withLocale(java.util.Locale.forLanguageTag(tongue0.s))
        . nn

    then0.format(formatter).nn.tt

  // How long ago `instant` was, relative to `now`: within the hour in words; today by its
  // clock time; this year by day and month; and otherwise the date. In the language of the
  // code `language` (as `Tongue.code` gives a reader's; a region reads as its language), where
  // it is one of `spoken`, and in English otherwise: the words, and the month and the order
  // of a date, as the language writes them.
  def ago
    ( instant:  Instant over Unix,
      now:      Instant over Unix = aviation.now(),
      language: Text              = t"en" )
  :   Text =

    val elapsed0: Long = (now.long - instant.long).max(0L)
    val tongue0: Text = tongue(language)

    if elapsed0 < 3600000L then
      val seconds: Long = elapsed0/1000L
      val minutes: Long = seconds/60L

      if minutes > 0L then elapsed(minutes, true, tongue0)
      else if seconds > 0L then elapsed(seconds, false, tongue0)
      else justNow(tongue0)
    else
      dated(instant, now, tongue0)
