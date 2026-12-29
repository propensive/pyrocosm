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

// The options every tool's compile passes the fork — a script runner's, a REPL's, a
// documentation tool's — which are the ones Pyrocosm and the tools are themselves built with,
// minus a build's own choices of warnings and checks, which code written at a prompt should
// not have to satisfy.
object ScalacOptions:
  // The fork's repairs, which reading Soundness's TASTy needs: user code is compiled against
  // TASTy which assumes them, so a REPL's line needs them as much as a script's body does;
  // and `-Zdiagnostic-givens`, which gives Soundness's own advice as the message of a failed
  // search for a given.
  val repairs: List[Text] = List(
    t"-Zalias-captures",
    t"-Zdiagnostic-givens",
    t"-Zgiven-prefixes",
    t"-Zopaque-mutability",
    t"-Zpure-iarrays",
    t"-Zretains-bounds",
    t"-Zretains-skolems",
    t"-Zspreadable-varargs",
    t"-Zunboxed-pure-types",
    t"-Zunion-captures")

  // What a tool asks of the compiler for its own sake, neither of which changes anything that
  // is compiled: the bolt code of every notice, and the markup which says what each part of a
  // message is (so that a type shows as a type, and the tree of a missing given as a tree).
  val reporting: List[Text] = List(t"-Zbolt-codes", t"-Zsemantic-diagnostics")

  // The language features Soundness idioms use. A feature which has become standard, or which
  // `-preview` now turns on, is not listed: the compiler warns of an option it no longer needs
  // (`↯/p.3.9`), on every compile, so `experimental.strictEqualityPatternMatching` and
  // `experimental.into` (both standard) and `experimental.relaxedLambdaSyntax` (in preview)
  // are gone.
  val language: List[Text] = List(
    t"-language:experimental.modularity",
    t"-language:experimental.dependent",
    t"-language:experimental.genericNumberLiterals",
    t"-language:experimental.erasedDefinitions",
    t"-language:implicitConversions",
    t"-language:experimental.saferExceptions",
    t"-language:experimental.subCases",
    t"-language:experimental.multiSpreads")

  // Everything: the repairs, the reporting, the source maps of inlined code, the syntax and the
  // checks the tools are themselves built with, and the language features.
  val houseOptions: List[Text] =
    repairs + reporting + List(
      t"-Zinline-source-maps",
      t"-experimental",
      t"-new-syntax",
      t"-feature",
      t"-preview",
      t"-deprecation",
      t"-Xmax-inlines", t"32",
      t"-Yno-flexible-types",
      t"-Yexplicit-nulls") + language

  // A list of options as anthology's, for a `Scalac` of any version: `Scalac.Option` is
  // contravariant in its version.
  def scalac(options: List[Text]): List[Scalac.Option[Scalac.Versions]] =
    options.map(Scalac.Option[Scalac.Versions](_))

  // The predef options: proscenium's, with `packages` imported after it.
  def imports(packages: Text*): List[Text] =
    val all: List[Text] = List(t"java.lang", t"proscenium") + List(packages*)
    List(t"-Yno-predef", t"-Yimports:${all.join(t",")}")
