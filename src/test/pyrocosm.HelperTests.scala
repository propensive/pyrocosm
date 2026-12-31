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

import java.io as ji

import soundness.{Filter as _, Platform as _, *}

import dysasymptotics.{linearAccess, linearSize}
import termcapDefinitions.xtermTrueColorTermcap

// The helpers the tools each wrote for themselves, now written once: each pinned by a test,
// so that a change to one changes every tool at once, knowingly. What is asked of the machine
// (its name, its processors) is checked for its shape and never for its value, which is
// another's on every machine the suite runs on.
object HelperTests extends Suite(m"Pyrocosm helper tests"):
  def run(): Unit =
    suite(m"Platform"):
      test(m"an operating system and a processor are each read as their family"):
        List
          ( Platform.of(t"Mac OS X", t"aarch64").label,
            Platform.of(t"Linux", t"amd64").label,
            Platform.of(t"Linux", t"aarch64").label,
            Platform.of(t"Windows 11", t"x86_64").label,
            Platform.of(t"Darwin", t"arm64").label )

      . assert:
          _ == List(t"macos-arm64", t"linux-x64", t"linux-arm64", t"windows-x64", t"macos-arm64")

      test(m"a platform which is not one of the families has no label, and says which part"):
        val solaris: Platform = Platform.of(t"SunOS", t"sparcv9")
        val riscv: Platform = Platform.of(t"Linux", t"riscv64")
        (solaris.label, solaris.os, riscv.os, riscv.arch, riscv.label)

      . assert(_ == (Unset, Unset, Platform.Os.Linux, Unset, Unset))

      test(m"the host is the platform the JVM names"):
        val os: Text = Platform.property(t"os.name").or(t"")
        val arch: Text = Platform.property(t"os.arch").or(t"")
        Platform.host == Platform.of(os, arch)

      . assert(_ == true)

      test(m"a property the JVM has none of is nothing"):
        ( Platform.property(t"pyrocosm.no.such.property"),
          Platform.property(t"java.version").present )

      . assert(_ == (Unset, true))

      test(m"the machine has processors, a heap within its limit, and a positive process id"):
        val heap: Platform.Heap = Platform.heap

        ( Platform.cores >= 1,
          Platform.heapLimit.long > 0L,
          heap.used.long <= heap.allocated.long,
          heap.allocated.long <= heap.limit.long,
          Platform.threads >= 1,
          Platform.pid > 0L )

      . assert(_ == (true, true, true, true, true, true))

      test(m"a load average, where the platform keeps one, is not negative"):
        Platform.loadAverage.lay(true)(_ >= 0.0)

      . assert(_ == true)

      test(m"the machine's name is not empty, and has no space in it"):
        val name: Text = Platform.hostname
        (name != t"", name.contains(t" "), name.contains(t"\n"), name.contains(t"\t"))

      . assert(_ == (true, false, false, false))

      test(m"a machine's facts are the platform's"):
        (Machine.cores == Platform.cores, Machine.pid == Platform.pid,
            Machine.heapLimit.long == Platform.heapLimit.long,
            Machine.hostname == Platform.hostname,
            Machine.Identity.local.cores == Platform.cores)

      . assert(_ == (true, true, true, true, true))

    suite(m"Processes"):
      test(m"a command's output and its errors come interleaved, with its status"):
        val ran: Processes.Ran =
          Processes.run(List(t"sh", t"-c", t"echo one; echo two >&2; echo three; exit 3"))

        (ran.status, ran.ok, ran.output)

      . assert(_ == (3, false, t"one\ntwo\nthree\n"))

      test(m"a command is given the variables it is told, over this process's or alone"):
        val added: Processes.Ran =
          Processes.run(List(t"sh", t"-c", t"echo $$PYROCOSM_ONE"), List(t"PYROCOSM_ONE" -> t"1"))

        val alone: Processes.Ran =
          Processes.run
            ( List(t"/bin/sh", t"-c", t"echo $$PYROCOSM_ONE; env | wc -l"),
              List(t"PYROCOSM_ONE" -> t"1"),
              inherit = false )

        (added.output, added.ok, alone.output.cut(t"\n").head, alone.ok)

      . assert(_ == (t"1\n", true, t"1", true))

      test(m"a path somebody wrote is resolved from the directory it is written against"):
        ( Filing.resolve(t"/a/b", t"c.css").encode, Filing.resolve(t"/a/b", t"../c.css").encode,
          Filing.resolve(t"/a/b", t"./c/../d/").encode, Filing.resolve(t"/a/b", t"/etc/c").encode,
          Filing.resolve(t"/a", t"../../c").encode )

      . assert(_ == (t"/a/b/c.css", t"/a/c.css", t"/a/b/d", t"/etc/c", t"/c"))

      test(m"a path written in a file is from that file's directory, above it too"):
        ( Filing.beside(t"/site/talk/slides.tel", t"local.css").encode,
          Filing.beside(t"/site/talk/slides.tel", t"../site.css").encode,
          Filing.beside(t"/slides.tel", t"site.css").encode,
          Filing.beside(t"/site/talk/slides.tel", t"/etc/site.css").encode )

      . assert(_ == (t"/site/talk/local.css", t"/site/site.css", t"/site.css", t"/etc/site.css"))

      test(m"a command is run in the directory it is given"):
        Filing.temporary: (directory: Path on Linux) =>
          Filing.replace(unsafely(directory / "here.txt"), t"")
          Processes.run(List(t"ls"), directory = directory.encode).output

      . assert(_ == t"here.txt\n")

      test(m"a command which cannot be started has a status of -1, and says so"):
        val ran: Processes.Ran = Processes.run(List(t"/pyrocosm/no/such/command"))
        (ran.status, ran.ok, ran.output)

      . assert(_ == (-1, false, t"/pyrocosm/no/such/command could not be started"))

      test(m"a detached process writes to its log, in the environment it is given"):
        Filing.temporary: (directory: Path on Linux) =>
          val log: Path on Linux = unsafely(directory / "logs" / "out.log")

          val started: Boolean =
            Processes.detach
              ( List(t"sh", t"-c", t"echo $$PYROCOSM_TWO; echo err >&2"),
                List(t"PYROCOSM_TWO" -> t"2"),
                log.encode )

          // The process is nobody's to wait for: its log is looked for until it is written.
          def written(tries: Int): Optional[Text] =
            val text: Optional[Text] = Filing.text(log)

            if text.lay(false)(_.contains(t"err")) || tries == 0 then text else
              Thread.sleep(50L)
              written(tries - 1)

          (started, written(100).let(_.cut(t"\n").filter(_ != t"").to[Set]))

      . assert(_ == (true, Set(t"2", t"err")))

      test(m"a detached command which cannot be started is reported as not started"):
        Processes.detach(List(t"/pyrocosm/no/such/command"))

      . assert(_ == false)

    suite(m"Digests"):
      test(m"a file's stamp is its size and when it was modified, and changes when it does"):
        Filing.temporary: (directory: Path on Linux) =>
          val file: Path on Linux = unsafely(directory / "a.jar")
          Filing.replace(file, t"one")
          val first: Optional[Digests.Stamp] = Digests.stamp(file)
          Filing.replace(file, t"three")
          val second: Optional[Digests.Stamp] = Digests.stamp(file)

          ( first.let(_.size), second.let(_.size), first == second,
            first == Digests.stamp(file.encode), second == Digests.stamp(file.encode),
            first.let(_.modified > 0L) )

      . assert(_ == (3L, 5L, false, false, true, true))

      test(m"what is absent has no stamp, and a directory has one"):
        Filing.temporary: (directory: Path on Linux) =>
          (Digests.stamp(unsafely(directory / "absent")), Digests.stamp(directory).present,
              Digests.stamp(t"not a path"))

      . assert(_ == (Unset, true, Unset))

      test(m"a classpath's stamp names each entry, and changes when an entry appears"):
        Filing.temporary: (directory: Path on Linux) =>
          val jar: Text = unsafely(directory / "a.jar").encode
          val before: Text = Digests.stamp(List(jar, t"/pyrocosm/absent.jar"))
          Filing.replace(unsafely(jar.as[Path on Linux]), t"jar")
          val after: Text = Digests.stamp(List(jar, t"/pyrocosm/absent.jar"))

          ( before == t"$jar@?\n/pyrocosm/absent.jar@?", before == after,
            after.ends(t":3\n/pyrocosm/absent.jar@?"), after == Digests.stamp(List(jar,
            t"/pyrocosm/absent.jar")) )

      . assert(_ == (true, false, true, true))

    suite(m"Filing"):
      test(m"the nearest marker is found at a directory, above it, and not beside it"):
        Filing.temporary: (root: Path on Linux) =>
          val project: Path on Linux = unsafely(root / "project")
          val deep: Path on Linux = unsafely(project / "src" / "core")
          val config: Path on Linux = unsafely(project / ".pyrocosm" / "fume" / "config.tel")
          Filing.replace(config, t"")
          Filing.replace(unsafely(deep / "a.scala"), t"")
          // Another tool's directory, nearer, which holds no file of this tool's.
          Filing.replace(unsafely(deep / ".pyrocosm" / "flare" / "config.tel"), t"")

          def found(directory: Path on Linux): Optional[Text] =
            Filing.nearest(directory, t".pyrocosm", t"fume", t"config.tel").let(_.encode)

          ( found(deep) == config.encode,
            found(project) == config.encode,
            Filing.nearest(deep.encode, t".pyrocosm", t"fume", t"config.tel").let(_.encode)
              == config.encode,
            Filing.holding(deep, t".pyrocosm", t"fume", t"config.tel").let(_.encode)
              == project.encode,
            Filing.nearest(deep, t".pyrocosm", t"fury", t"config.tel"),
            Filing.holding(deep, t".pyrocosm", t"fury", t"config.tel"),
            Filing.nearest(t"not a path", t"x") )

      . assert(_ == (true, true, true, true, Unset, Unset, Unset))

      test(m"a share's root is the directory holding the tool's nearest configuration"):
        Filing.temporary: (root: Path on Linux) =>
          val deep: Path on Linux = unsafely(root / "a" / "b")
          Filing.replace(unsafely(root / ".pyrocosm" / "fuel" / "config.tel"), t"")
          Filing.replace(unsafely(deep / "x"), t"")

          ( Shares.root(t"fuel", deep.encode) == root.encode,
            Shares.root(t"flame", deep.encode) == deep.encode )

      . assert(_ == (true, true))

      test(m"a file's size and modification time are read without opening it"):
        Filing.temporary: (directory: Path on Linux) =>
          val file: Path on Linux = unsafely(directory / "f")
          Filing.replace(file, t"12345")

          ( Filing.stat(file).let(_(0)), Filing.stat(directory).let(_(0)),
            Filing.stat(unsafely(directory / "absent")) )

      . assert(_ == (5L, 0L, Unset))

      test(m"a path's canonical form has its links resolved, and what is absent is itself"):
        Filing.temporary: (directory: Path on Linux) =>
          val real: Path on Linux = unsafely(directory / "real")
          val file: Path on Linux = unsafely(real / "f")
          val link: Path on Linux = unsafely(directory / "link")
          Filing.replace(file, t"")
          Processes.run(List(t"ln", t"-s", real.encode, link.encode))
          val through: Text = Filing.canonical(t"${link.encode}/f")
          val absent: Text = t"${directory.encode}/absent/f"

          ( through == Filing.canonical(file.encode), through.ends(t"/real/f"),
            through.contains(t"/link/"), Filing.canonical(absent) == absent )

      . assert(_ == (true, true, false, true))

      test(m"a relative path's canonical form is taken from the working directory"):
        val here: Text = Filing.canonical(Platform.property(t"user.dir").or(t"/"))
        Filing.canonical(t".") == here

      . assert(_ == true)

    suite(m"Lazy frames"):
      val one: Data = t"hello".sysData
      val two: Data = t"world!".sysData
      val whole: Data = Frames.join(List(Frames.frame(one), Frames.frame(two)))

      test(m"frames split lazily are those split strictly, however the chunks fall"):
        val chunks: List[Data] =
          List
            ( Frames.slice(whole, 0, 3),
              Frames.slice(whole, 3, 12),
              Frames.slice(whole, 12, whole.length) )

        (Frames.split(chunks.to[Chain]).to[List].map(_.utf8), Frames.split(chunks).map(_.utf8))

      . assert(_ == (List(t"hello", t"world!"), List(t"hello", t"world!")))

      test(m"a frame is had before the chunks after it are asked for"):
        var pulled: Int = 0

        def chunks(from: Int): Chain[Data] = Chain.defer:
          pulled += 1

          // The first frame is whole in the first two chunks; a third is never needed for it.
          if from >= whole.length then Chain.empty else
            val until: Int = (from + 6).min(whole.length)
            Chain.cons(Frames.slice(whole, from, until), chunks(until))

        val frames: Chain[Data] = Frames.split(chunks(0))
        val first: Optional[Text] = frames.head.let(_.utf8)
        (first, pulled)

      . assert(_ == (t"hello", 2))

      test(m"a trailing partial frame is dropped, and an empty frame survives"):
        val cut: Data = Frames.slice(whole, 0, whole.length - 2)
        val empty: Data = Frames.frame(Frames.join(Nil))

        ( Frames.split(List(cut).to[Chain]).to[List].map(_.utf8),
          Frames.split(List(empty, empty).to[Chain]).to[List].map(_.length) )

      . assert(_ == (List(t"hello"), List(0, 0)))

    suite(m"Block.transform"):
      def upper(inline: Inline): Inline = inline match
        case Inline.Textual(text) => Inline.Textual(text.upper)
        case other                => other

      def loud(token: Token): Token = token.copy(text = token.text.upper)

      val code: Block =
        Block.Code
          ( Language.Plain,
            List(Block.Line(List(Token.plain(t"val x")))),
            List(Block.Note(0, 0, 1, Block.Note.Style.Highlight, Inline.text(t"note"))) )

      val table: Block =
        Block.Table
          ( List(Block.Column(Inline.text(t"name"))),
            List
              ( Block.Row(List(Block.Cell(Inline.text(t"cell"))), note = Inline.text(t"beneath")) ),
            Inline.text(t"caption") )

      val tree: Block =
        val leaf: Block.TreeNode = Block.TreeNode(Inline.text(t"leaf"))
        Block.Tree(List(Block.TreeNode(Inline.text(t"root"), List(leaf))))

      val item: Block.Item = Block.Item(List(Block.paragraph(t"item")), note = Inline.text(t"n"))
      val web: Inline.Destination = Inline.Destination.External(t"https://example.com/")
      val message: List[Block] = List(Block.paragraph(t"message"))
      val entry: Block.Entry = Block.Entry(Inline.text(t"key"), List(Block.paragraph(t"value")))

      val nested: Block =
        Block.Group
          ( List
              ( Block.Quotation(List(Block.Paragraph(List(Inline.Strong(Inline.text(t"strong")))))),
                Block.Listing(false, List(item)),
                Block.Notice(Tone.Failure, Inline.text(t"title"), List(Block.paragraph(t"body"))),
                Block.Diagnostic(Tone.Failure, Unset, message, List(code)),
                Block.Record(List(entry)),
                Block.Disclosure(Inline.text(t"summary"), List(table, tree)),
                Block.Paragraph
                  ( List
                      ( Inline.Link(web, Inline.text(t"link")),
                        Inline.Snippet(Language.Plain, List(Token.plain(t"snippet"))),
                        Inline.Annotated(Inline.text(t"said"), Inline.text(t"aside")) ) ) ) )

      // Every text of a block, in order: its inlines' and its tokens'.
      def texts(block: Block): List[Text] =
        var found: List[Text] = Nil

        block.transform
          ( inlines = (inline: Inline) =>
              inline match
                case Inline.Textual(text) => found = text :: found
                case _                    => ()

              inline,
            tokens = (token: Token) => { found = token.text :: found; token } )

        found.reverse

      test(m"with nothing to apply, a block is the block it was"):
        nested.transform() == nested

      . assert(_ == true)

      test(m"every inline and every token is reached, wherever in the block it is"):
        texts(nested)

      . assert(_ == List(t"strong", t"item", t"n", t"title", t"body", t"message", t"val x", t"note",
          t"key", t"value", t"summary", t"name", t"cell", t"beneath", t"caption", t"root", t"leaf",
          t"link", t"snippet", t"said", t"aside"))

      test(m"a change to inlines and tokens is made throughout"):
        texts(nested.transform(inlines = upper(_), tokens = loud(_))).all: (text: Text) =>
          text == text.upper

      . assert(_ == true)

      test(m"a block is given with its own parts already changed, the outermost last"):
        var seen: List[Text] = Nil

        def kind(block: Block): Block =
          val name: Text = block match
            case Block.Group(_)           => t"group"
            case Block.Quotation(content) => t"quotation of ${content.size.show}"
            case Block.Paragraph(_)       => t"paragraph"
            case _                        => t"other"

          seen = name :: seen

          block match
            case Block.Paragraph(_) => Block.Group(Nil)
            case other              => other

        val small: Block = Block.Group(List(Block.Quotation(List(Block.paragraph(t"a")))))
        val changed: Block = small.transform(blocks = kind(_))
        (seen.reverse, changed == Block.Group(List(Block.Quotation(List(Block.Group(Nil))))))

      . assert(_ == (List(t"paragraph", t"quotation of 1", t"group"), true))

    suite(m"Filter globs"):
      val paths: List[Text] =
        List
          ( t"out", t"out/x", t"a/out/y", t"output/z", t"doc/r.md", t"docs/x", t"README.md",
            t"a/b/c.md", t"a.mdx", t"src/a.scala", t"src/x/b.scala", t"build", t"x/build",
            t"build/a", t"a/b", t"a/x/y/b", t"a/b/c", t"gen/x", t"p/gen/q/r", t"gen", t"e.log",
            t"d/e.lxg", t"e.lg", t"src", t"src/a", t"srcs/a", t"aXb", t"a/q/b", t"x/y/z",
            t"x/y/w/z", t"x/z", t"[ab].txt", t"a.txt", t"q/[ab].txt", t"p/a/b", t"a/q/r/b/s",
            t"q/a/b" )

      // Which of the paths a glob excludes, a `1` for each which it does, in their order.
      def verdicts(glob: Text): Text =
        val filter: Filter = Filter(List(glob))
        paths.map { (path: Text) => if filter.excludes(path) then t"1" else t"0" }.join

      // What the globs matched when they were regular expressions of the JDK's, which they
      // must still: a fingerprint is of the tree a filter leaves.
      val expected: List[(Text, Text)] =
        List
          ( t"out"         -> t"1110000000000000000000000000000000000",
            t"doc/"        -> t"0000100000000000000000000000000000000",
            t"**/*.md"     -> t"0000101100000000000000000000000000000",
            t"src/*.scala" -> t"0000000001000000000000000000000000000",
            t"/build"      -> t"0000000000010100000000000000000000000",
            t"a/**/b"      -> t"0000000100000011100000000001000000010",
            t"**/gen/**"   -> t"0000000000000000011000000000000000000",
            t"*.l?g"       -> t"0000000000000000000011000000000000000",
            t"src/**"      -> t"0000000001100000000000001000000000000",
            t"a**b"        -> t"0000000100000011100000000011000000111",
            t"x/*/z"       -> t"0000000000000000000000000000100000000",
            t"[ab].txt"    -> t"0000000000000000000000000000000101000",
            t"**"          -> t"1111111111111111111111111111111111111",
            t"/*.md"       -> t"0000001000000000000000000000000000000",
            t"**/a/**/b"   -> t"0000000100000011100000000001000000111" )

      test(m"each glob excludes the paths it always has"):
        expected.filter { (glob: Text, verdict: Text) => verdicts(glob) != verdict }.map(_(0))

      . assert(_ == Nil)

    suite(m"Diverted output"):
      def captured(stream: ji.ByteArrayOutputStream): Text = stream.toString("UTF-8").nn.tt

      test(m"a thread started under a diversion of Soundness's is diverted as its parent is"):
        val out: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
        val err: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()

        val stdio: Stdio =
          Stdio
            ( ji.PrintStream(out, true, "UTF-8"), ji.PrintStream(err, true, "UTF-8"),
              java.lang.System.in, termcapDefinitions.basicTermcap )

        Stdio.divert(stdio):
          val child: Thread = Thread(new Runnable:
            def run(): Unit =
              java.lang.System.out.nn.print("child out")
              java.lang.System.err.nn.print("child err"))

          java.lang.System.out.nn.print("parent out, ")
          child.start()
          child.join()

        (captured(out), captured(err))

      . assert(_ == (t"parent out, child out", t"child err"))

      test(m"a thread started under `Diversions.threaded` writes where its parent does"):
        val out: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
        val err: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()

        Diversions.threaded(out, err):
          val child: Thread = Thread(new Runnable:
            def run(): Unit = java.lang.System.out.nn.print("child"))

          child.start()
          child.join()
          java.lang.System.err.nn.print("parent")

        (captured(out), captured(err))

      . assert(_ == (t"child", t"parent"))

      test(m"diversions nest, and the outer one is restored when the inner ends"):
        val outer: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
        val inner: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()
        val sink: ji.ByteArrayOutputStream = ji.ByteArrayOutputStream()

        Diversions.threaded(outer, sink):
          java.lang.System.out.nn.print("a")
          Diversions.threaded(inner, sink)(java.lang.System.out.nn.print("b"))
          java.lang.System.out.nn.print("c")

        (captured(outer), captured(inner))

      . assert(_ == (t"ac", t"b"))

    // The digests are of the lines as they were drawn when the art was written with Scala's
    // own collections: the same characters, in the same colours.
    suite(m"Banner"):
      def shown(name: Text): List[Text] = Banner.lines(name).map(_.render(xtermTrueColorTermcap))

      test(m"a tool's name is set beside the wordmark, on its last line, and tinted"):
        (shown(t"fume").size, Digests.of(shown(t"fume").join(t"\n")))

      . assert(_ == (7, t"e3ff53244687fb1fc690f9b720af39196d6115b9695fba4247748ed5dbb25f64"))

      test(m"a name with a letter there is no art for leaves the wordmark alone"):
        (shown(t"gallery").size, Digests.of(shown(t"gallery").join(t"\n")))

      . assert(_ == (5, t"13cc4050f230d58746d291e9241a932f6052a824a00ab38bd8918ae370f36552"))
