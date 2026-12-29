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

import dysasymptotics.linearAccess

// A human language, as it is written: `fr`, or with a region, `fr-CA`. (`Language` is a
// programming language here, which a code block is written in.) An application says which
// languages its matter exists in, and is told which a reader would have; Pyrocosm's own
// interface exists in thirteen (`Tongue.Chrome`), and follows the reader's as nearly as it can:
// a regional variant reads as its language, and a language it has no words for as English.
object Tongue:
  // The languages Pyrocosm's own interface is written in.
  type Chrome = en & fr & de & es & it & pt & pl & ru & zh & ja & tr & id & ko

  // The thirteen, each a value to write a phrase with and a type of the same name to stand
  // for it, which are cosmopolite's, and are had from here by whoever writes phrases in them.
  // Portuguese is Brazil's, and Chinese is simplified, as Soundness's documentation has them.
  export cosmopolite.languages.{en, fr, de, es, it, pt, pl, ru, zh, ja, tr, id, ko}

  private val tongues: List[cosmopolite.Language { type Code >: Chrome }] =
    List(en, fr, de, es, it, pt, pl, ru, zh, ja, tr, id, ko)

  val chrome: List[Text] = tongues.map(_.code)

  // A phrase of a tool's own, in every one of those languages: what a tool types each of its
  // words as, written `en(t"Runs") | fr(t"Exécutions") | …` and read under the reader's locale
  // (`audience.locale()`, a `Locale[Chrome]`) as `Phrases.runs()`. A tool whose words are in
  // these languages needs no types, list of languages or choosing of a locale of its own.
  type Phrase = Polyglot[Text, Chrome]

  // The locale of English, for what is said with no reader to ask: a terminal, or a test.
  val english: Locale[Chrome] = Locale(en)

  // The name of the cookie which keeps a reader's choice, for every tool of an origin.
  val cookieName: Text = t"pyro-language"

  private val pattern: java.util.regex.Pattern =
    java.util.regex.Pattern.compile("[A-Za-z]{2,3}(-[A-Za-z0-9]{2,8})*").nn

  def valid(code: Text): Boolean = pattern.matcher(code.s).nn.matches

  // The language of a code, without its region: `fr`, of `fr-CA`.
  def primary(code: Text): Text = code.cut(t"-").at(Prim).or(code).lower

  // The first of the languages `wanted`, in order, which is among those `available`: itself,
  // or failing that one of the same language, a regional variant standing for its language
  // and the language for a variant of it.
  def choose(wanted: List[Text], available: List[Text]): Optional[Text] =
    wanted.bind: (code: Text) =>
      val exact: List[Text] = available.filter(_.lower == code.lower)
      if !exact.nil then exact else available.filter(primary(_) == primary(code))

    . at(Prim)

  // The locale Pyrocosm's own words are read in, for a reader who would have these languages,
  // in order: English, when it has none of them.
  def locale(wanted: List[Text]): Locale[Chrome] =
    val code: Text = choose(wanted, chrome).or(t"en")
    Locale(tongues.seek(_.code == code).or(en))

  // The code of the language a locale reads in.
  def code(locale: Locale[Chrome]): Text = locale.language.code

  // The languages an `Accept-Language` header asks for, the most wanted first: each range's
  // language, ordered by its `q` (one, unless it says), without `*` or a range refused with a
  // `q` of zero. Garbage reads as nothing.
  def accepted(header: Text): List[Text] =
    val ranges: List[(Text, Double)] = header.cut(t",").bind: (range: Text) =>
      val parts: List[Text] = range.cut(t";").map(_.trim)

      val quality: Double =
        parts.seek(_.lower.starts(t"q=")).let: (part: Text) => safely(part.skip(2).as[Double])
        . or(1.0)

      parts.at(Prim).lay(List[(Text, Double)]()): (code: Text) =>
        if valid(code) && quality > 0.0 then List((code, quality)) else List[(Text, Double)]()

    List.from(ranges.stdlib.sortBy { (_, quality) => -quality }.map(_(0)))

  // The language a `Cookie` header keeps as the reader's choice, if it keeps a valid one.
  def kept(cookies: Text): Optional[Text] =
    cookies.cut(t";").map(_.trim).seek(_.starts(t"$cookieName=")).let: (pair: Text) =>
      val code: Text = pair.skip(cookieName.length + 1)
      if valid(code) then code else Unset

  // The languages a reader may choose among, where an application has its matter in those of
  // `matter`: each of them, then every language Pyrocosm has words for which is not one of
  // them, in a region's form or its own, so that the choice is never an empty one.
  def offered(matter: List[Text]): List[Text] =
    matter + chrome.filter { (code: Text) => !matter.exists(primary(_) == code) }

  // Which of those is the reader's, for matter shown in `shown` and Pyrocosm's words said in
  // `spoken`: the matter's language, unless Pyrocosm's words are in another which the matter
  // has no form of — one the reader chose, and the matter is shown as it was written.
  def current(matter: List[Text], shown: Optional[Text], spoken: Text): Text =
    shown.lay(spoken): (shown: Text) =>
      if primary(shown) == spoken || matter.exists(primary(_) == spoken) then shown else spoken

  // How each of some languages is named where a reader chooses among them: by its two letters,
  // or in full where another of them has the same two.
  def labels(languages: List[Text]): List[(Text, Text)] = languages.map: (code: Text) =>
    val alone: Boolean = languages.filter(primary(_) == primary(code)).stdlib.size == 1
    (code, if alone then primary(code) else code)

// Who is reading: the languages they would have, the most wanted first — what they chose, then
// what their configuration says, then what their browser asks for. An application which has
// its matter in several languages opens a session in the one `language` picks.
case class Audience(languages: List[Text] = Nil):
  // The language to show, of those an application has: the reader's first choice it has, or
  // its own first, which is the one its matter is written in.
  def language(available: List[Text]): Optional[Text] =
    Tongue.choose(languages, available).or(available.at(Prim))

  // The locale of Pyrocosm's own words for this reader, shown matter in `shown`, if it says:
  // the matter's language, where it is one the reader would have, so that a page is in one
  // language; otherwise the reader's, the matter being shown in a language they did not ask
  // for only because it exists in none they did.
  def locale(shown: Optional[Text] = Unset): Locale[Tongue.Chrome] =
    Tongue.locale:
      shown.lay(languages): (shown: Text) =>
        if Tongue.choose(languages, List(shown)).present then shown :: languages
        else languages + List(shown)
