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

import dysasymptotics.{linearAccess, linearSize}

import hyperbole.Tasty

// A class the bytecode tests read back from the test's own classpath.
class Sample:
  def add(a: Int, b: Int): Int = a + b

// The exhibitions of the JVM's artefacts: a TASTy tree as a tree, a method's bytecode as a
// table, each with its names demangled.
object CompilerTests extends Suite(m"Pyrocosm compiler tests"):
  def run(): Unit =
    suite(m"Tasties"):
      val leaf: Tasty.Tree =
        Tasty.Tree('I', t"scala.Int", t"x", t"x", t"x", Nil, Unset, true, false)

      val root: Tasty.Tree =
        Tasty.Tree('A', t"scala.Int", t"$$plus", t"x + 1", t"  x + 1", List(leaf), t"p", true, true)

      test(m"a definition's label shows its tag, decoded name, parameter, type and source"):
        Inline.plain(Tasties.label(root))

      . assert(_ == t"⟨A⟩ + p: scala.Int x + 1")

      test(m"a reference's label shows its tag, name, type and source"):
        Inline.plain(Tasties.label(leaf))

      . assert(_ == t"⟨I⟩ x: scala.Int x")

      test(m"a tree has a node per node of the AST, the root open"):
        Tasties.tree(root).roots.map { (node: Block.TreeNode) => (node.children.size, node.open) }

      . assert(_ == List((1, true)))

      test(m"a leaf is not collapsible"):
        Tasties.tree(root).roots.bind(_.children).map(_.open)

      . assert(_ == List(Unset))

    suite(m"Bytecodes"):
      given Classloader = Classloader[Sample]

      val table: Optional[Block.Table] =
        safely:
          Classfile[Sample].let: classfile =>
            classfile.methods.seek(_.name == t"add").let(_.bytecode).let(Bytecodes.table(_))

      test(m"a method's bytecode has a row per instruction, each of four cells"):
        table.let { table => !table.rows.nil && table.rows.all(_.cells.size == 4) }.or(false)

      . assert(_ == true)

      // The last instruction's opcode cell: its one inline, the opcode's snippet.
      val opcode: Optional[Inline] =
        table.let(_.rows.last).let(_.cells.at(Ter)).let(_.content.at(Prim))

      test(m"the last instruction returns an int"):
        opcode.let { (inline: Inline) => Inline.plain(List(inline)) }

      . assert(_ == t"i·return")

      test(m"an opcode's mnemonic is a keyword"):
        opcode.let:
          case Inline.Snippet(_, token :: _) => token.accent
          case _                             => Unset

      . assert(_ == Token.Accent.Keyword)

      test(m"a class in the stack is demangled"):
        Bytecodes.frame(Bytecode.Frame.L(t"scala.Predef$$"))

      . assert(_ == t"scala.ΞPredef")

      test(m"an array frame is bracketed"):
        Bytecodes.frame(Bytecode.Frame.Array(Bytecode.Frame.I))

      . assert(_ == t"[I]")

    suite(m"ScalacOptions"):
      test(m"the house options hold every repair, the reporting and the language features"):
        val all: List[Text] =
          ScalacOptions.repairs + ScalacOptions.reporting + ScalacOptions.language

        all.filter { (option: Text) => !ScalacOptions.houseOptions.has(option) }

      . assert(_ == Nil)

      test(m"no option is written twice"):
        val flags: List[Text] = ScalacOptions.houseOptions.filter(_.starts(t"-"))
        flags.filter { (option: Text) => flags.count(_ == option) > 1 }

      . assert(_ == Nil)

    suite(m"CompilerSession"):
      import systems.javaBaseSystem

      given Scalac.Loading = Scalac.Loading.Shared

      val classpath: LocalClasspath = LocalClasspath.of(Classloader[Sample])

      def session(options: List[Text], limit: Int = CompilerSession.runs): CompilerSession =
        CompilerSession(Scalac[3.9](ScalacOptions.scalac(options)), classpath, runLimit = limit)

      def unit(name: Text, body: Text): Map[Text, Text] =
        Map(t"$name.scala" -> t"object $name:\n  $body\n")

      // The house options, as a script runner passes them: a compile of a source with nothing
      // wrong in it must say nothing, so an option the compiler has outgrown (which it warns
      // of on every compile) fails this.
      val house: CompilerSession = session(ScalacOptions.houseOptions + ScalacOptions.imports())
      val trivial: CompilerSession.Compiled = house.compile(unit(t"Trivial", t"def one: Int = 1"))

      test(m"a trivial source compiles with the house options"):
        trivial.result

      . assert(_ == Compiler.Result.Success)

      test(m"the house options draw no warning from the compiler"):
        trivial.notices.map(_.message)

      . assert(_ == Nil)

      test(m"a compile gives what it emitted, by path"):
        List(t"Trivial$$.class", t"Trivial.class", t"Trivial.tasty").map: (path: Text) =>
          trivial.classes.at(path).present

      . assert(_ == List(true, true, true))

      test(m"a later compile sees what an earlier one defined"):
        house.compile(unit(t"Second", t"def two: Int = Trivial.one + 1")).succeeded

      . assert(_ == true)

      val failed: CompilerSession.Compiled =
        house.compile(unit(t"Third", t"def three: Int = Trivial.missing"))

      test(m"a compile which fails gives its notices, and nothing emitted"):
        (failed.result, failed.notices.count(_.importance == Compiler.Importance.Error),
            failed.classes.nil)

      . assert(_ == (Compiler.Result.Failure, 1, true))

      test(m"an error's notice carries its bolt code"):
        failed.notices.all(_.code.present)

      . assert(_ == true)

      test(m"a session which has only failed a compile is still alive"):
        house.alive

      . assert(_ == true)

      test(m"a probe runs on the session's thread, with what the session has compiled"):
        house.probe: (frontend: Scalac.Session.Frontend) =>
          given dotty.tools.dotc.core.Contexts.Context = frontend.context
          val found: Boolean = dotty.tools.dotc.core.Symbols.requiredModule("Trivial").exists
          (Thread.currentThread.nn.getName.nn.tt, found)

      . assert(_ == (t"pyrocosm-compiler", true))

      test(m"a probe which throws gives nothing, and the session lives"):
        val found: Optional[Int] =
          house.probe: (frontend: Scalac.Session.Frontend) =>
            throw new java.lang.IllegalStateException("thrown in a probe")

        (found, house.alive)

      . assert(_ == (Unset, true))

      test(m"a probe which dies of an error ends the session"):
        val spent: CompilerSession = session(Nil)

        val found: Optional[Int] = spent.probe: (frontend: Scalac.Session.Frontend) =>
          throw new java.lang.LinkageError("thrown in a probe")

        (found, spent.alive).also(spent.retire())

      . assert(_ == (Unset, false))

      test(m"a retired session is not alive, and a compile asked of it is a crash"):
        val first: Boolean = house.retire()
        val second: Boolean = house.retire()
        (first, second, house.alive, house.compile(unit(t"Fourth", t"def four: Int = 4")).crashed)

      . assert(_ == (true, false, false, true))

      test(m"a session ends when its compiler has had its runs"):
        val brief: CompilerSession = session(Nil, limit = 4)
        val before: Boolean = brief.alive
        brief.compile(unit(t"Fifth", t"def five: Int = 5"))
        brief.compile(unit(t"Sixth", t"def six: Int = 6"))
        brief.compile(unit(t"Seventh", t"def seven: Int = 7"))
        (before, brief.alive, brief.runs >= 4).also(brief.retire())

      . assert(_ == (true, false, true))

      test(m"options the compiler refuses end the session, and its compile is a crash"):
        val refused: CompilerSession = session(List(t"-language:noSuchFeature"))
        val compiled: CompilerSession.Compiled = refused.compile(unit(t"Eighth", t"def x: Int = 8"))
        (compiled.crashed, refused.alive).also(refused.retire())

      . assert(_ == (true, false))

      test(m"sessions sharing a thread compile on it, and retiring one leaves it open"):
        val lane: Lane = CompilerSession.lane(t"shared-compiler")
        val scalac: Scalac[3.9, anthology.Toolchain.Universe.Classfile] = Scalac[3.9](Nil)
        val one: CompilerSession = CompilerSession.sharing(lane, scalac, classpath)
        val two: CompilerSession = CompilerSession.sharing(lane, scalac, classpath)
        val first: Boolean = one.compile(unit(t"Ninth", t"def nine: Int = 9")).succeeded
        one.retire()
        val second: Boolean = two.compile(unit(t"Tenth", t"def ten: Int = 10")).succeeded

        val thread: Text =
          CompilerSession.exclusive(lane)(Thread.currentThread.nn.getName.nn.tt)

        (first, second, thread).also(lane.close())

      . assert(_ == (true, true, t"shared-compiler"))
