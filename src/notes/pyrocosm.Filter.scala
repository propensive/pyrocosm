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

// Excluded from the umbrella: `Filter` (panopticon), which would outrank this package's own
// definition, since a wildcard import beats a package member declared in another file.
import soundness.{Filter as _, *}

object Filter:
  val none: Filter = Filter()

  // One glob of a filter, as kaleidoscope's `Glob`s. The rules of a filter's glob are not quite
  // a `Glob`'s, so each is built from its tokens here, and not parsed: every character but
  // `*` and `?` stands for itself (a `[` opens no class); and `**/` stands for no directory as
  // well as for any number, which a `Glob` has no token for, so a glob with one is two
  // `forms`, with it and without. A `floating` glob (one with no `/` in it) may match from any
  // segment of a path on; any other, from the first.
  private[pyrocosm] case class Pattern(floating: Boolean, forms: List[Glob]):
    // A glob which matches a directory matches everything beneath it: so it is asked of each
    // run of whole segments of the path, from the first (or, floating, from any), and matches
    // the path if it matches one.
    def matches(path: Text): Boolean =
      val segments: List[Text] = path.cut(t"/")

      def runs(segments: List[Text]): List[Text] = segments match
        case head :: tail => head :: runs(tail).map { (rest: Text) => t"$head/$rest" }
        case _            => Nil

      def tails(segments: List[Text]): List[List[Text]] = segments match
        case head :: tail => segments :: (if floating then tails(tail) else Nil)
        case _            => Nil

      tails(segments).exists: (from: List[Text]) =>
        runs(from).exists { (candidate: Text) => forms.exists(_.matches(candidate)) }

  private[pyrocosm] def pattern(glob: Text): Pattern =
    val anchored: Boolean = glob.starts(t"/")
    val headless: Text = if anchored then glob.skip(1) else glob
    val trimmed: Text = if headless.ends(t"/") then headless.skip(1, Rtl) else headless
    val chars: List[Char] = trimmed.chars.to[List]

    // The forms so far, each a list of tokens, newest first.
    def recur(chars: List[Char], forms: List[List[Glob.Token]]): List[List[Glob.Token]] =
      def all(token: Glob.Token): List[List[Glob.Token]] =
        forms.map { (form: List[Glob.Token]) => token :: form }

      chars match
        case '*' :: '*' :: '/' :: rest =>
          val within: List[List[Glob.Token]] = forms.map: (form: List[Glob.Token]) =>
            Glob.Token.Exact('/') :: Glob.Token.Globstar :: form

          recur(rest, forms + within)

        case '*' :: '*' :: rest => recur(rest, all(Glob.Token.Globstar))
        case '*' :: rest        => recur(rest, all(Glob.Token.Star))
        case '?' :: rest        => recur(rest, all(Glob.Token.OneChar))
        case char :: rest       => recur(rest, all(Glob.Token.Exact(char)))
        case _                  => forms

    val forms: List[Glob] =
      recur(chars, List(Nil)).map { (form: List[Glob.Token]) => Glob(form.reverse*) }

    Pattern(!anchored && !trimmed.contains(t"/"), forms)

// Which paths of a commit's tree take no part in its fingerprint. Repository-relative globs,
// read from a tool's own `.pyrocosm/<tool>/config.tel` (never from `.gitignore` or
// `.dockerignore`), as a `notes` block of `exclude` and `include` lines. A path is excluded when
// an `exclude` glob matches it and no `include` glob does.
//
// The glob rules are deliberately few: `*` matches within one path segment, `**` matches across
// segments, `?` matches one character, a glob with no `/` in it matches a file or directory of
// that name at any depth, a glob ending in `/` matches a directory and everything beneath it, and
// any glob that matches a directory matches its contents. A leading `/` anchors at the root and
// is otherwise ignored.
case class Filter(exclude: List[Text] = Nil, include: List[Text] = Nil):
  private lazy val exclusions: List[Filter.Pattern] = exclude.map(Filter.pattern(_))
  private lazy val inclusions: List[Filter.Pattern] = include.map(Filter.pattern(_))

  def excludes(path: Text): Boolean =
    exclusions.exists(_.matches(path)) && !inclusions.exists(_.matches(path))

  def empty: Boolean = exclude.nil
