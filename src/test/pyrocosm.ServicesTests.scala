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
import java.nio.file as jnf
import java.nio.file.attribute as jnfa
import java.util.concurrent.atomic as juca

import soundness.*

// The shared services: what every tool now calls instead of its own copy, each pinned by a
// test so that a change to its behaviour changes every tool at once, knowingly.
object ServicesTests extends Suite(m"Pyrocosm services tests"):
  // A value shared between tools: its lines, each found by its name.
  case class Line(@key name: Text, info: Text)
  case class Lines(line: List[Line])

  def run(): Unit =
    suite(m"Timing"):
      test(m"a bare number is seconds"):
        Timing.parse(t"90").let(Timing.millis(_))

      . assert(_ == 90000L)

      test(m"a unit scales the number"):
        List(t"10m", t"2h", t"1d", t"250ms", t"1.5m").map(Timing.parse(_).let(Timing.millis(_)))

      . assert(_ == List(600000L, 7200000L, 86400000L, 250L, 90000L))

      test(m"zero, negative and nonsense are Unset"):
        List(t"0", t"-5s", t"soon", t"").map(Timing.parse(_))

      . assert(_ == List(Unset, Unset, Unset, Unset))

      test(m"a duration shows its coarsest unit first, down to seconds"):
        List(5000L, 125000L, 3605000L, 90005000L, 420L).map(Timing.show(_))

      . assert(_ == List(t"5s", t"2m 5s", t"1h 0m 5s", t"1d 1h 0m 5s", t"420ms"))

      test(m"a moment ago is just now"):
        val now = aviation.now()
        Timing.ago(now, now)

      . assert(_ == t"just now")

      test(m"minutes ago are said in words"):
        val now = aviation.now()
        Timing.ago(Instant.of[Unix](now.long - 8*60*1000L), now)

      . assert(_.contains(t"8 minutes"))

      test(m"how long ago is said in each language, a region as its language, else in English"):
        val now = aviation.now()

        def at(millis: Long, code: Text): Text =
          Timing.ago(Instant.of[Unix](now.long - millis), now, code)


        ( List(t"fr", t"de", t"ja", t"ko", t"pt-BR", t"nl").map(at(8*60*1000L, _)),
          List(1L, 3L, 5L, 12L, 21L, 22L).map { count => at(count*60*1000L, t"ru") },
          List(1L, 2L, 5L, 22L).map { count => at(count*1000L, t"pl") },
          Timing.spoken.map(at(0L, _)).stdlib.distinct.size )

      . assert:
          _ ==
            ( List
                ( t"il y a 8 minutes", t"vor 8 Minuten", t"8 分前", t"8분 전", t"há 8 minutos",
                  t"8 minutes ago" ),
              List
                ( t"1 минуту назад", t"3 минуты назад", t"5 минут назад", t"12 минут назад",
                  t"21 минуту назад", t"22 минуты назад" ),
              List(t"1 sekundę temu", t"2 sekundy temu", t"5 sekund temu", t"22 sekundy temu"),
              13 )

      test(m"a date of another year is written as its language writes one"):
        val now: Instant over Unix = Instant.of[Unix](1797638400000L)
        val then0: Instant over Unix = Instant.of[Unix](1741003200000L)

        val sameYear: Instant over Unix = Instant.of[Unix](1766102400000L)

        ( Timing.ago(then0, now), Timing.ago(then0, now, t"ja"), Timing.ago(then0, now, t"de"),
          Timing.ago(then0, sameYear), Timing.ago(then0, sameYear, t"ko") )

      . assert(_ == (t"3 Mar 2025", t"2025年3月3日", t"3. März 2025", t"3 Mar", t"3월 3일"))

    suite(m"Markdowns"):
      val text: Text =
        t"# Title\n\nHello `code` [x](y).\n\n<!-- hidden -->\n\n" +
          t"```scala\nval x = 1\n```\n\n# Title\n"

      val document: Markdown of Layout = Parser.parse(text)

      test(m"a document converts to blocks, without its comment"):
        Markdowns.convert(document).stdlib.length

      . assert(_ == 4)

      test(m"a fence loses its closing newline"):
        Markdowns.convert(document).stdlib.collectFirst:
          case Block.Code(_, lines, _, _, _, _, _, _) => lines.stdlib.length

      . assert(_ == Some(1))

      test(m"the hooks see every code span, link, fence and heading, with its line"):
        var seen: List[Text] = Nil

        val hooks: Markdowns.Hooks = new Markdowns.Hooks:
          override def code(code: Text, line: Int): Inline =
            seen = t"code:$code:${line.show}" :: seen
            super.code(code, line)

          override def link(destination: Text, content: List[Inline], line: Int): Inline =
            seen = t"link:$destination:${line.show}" :: seen
            super.link(destination, content, line)

          override def fence(info: List[Text], content: Text, line: Int): List[Block] =
            seen = t"fence:${info.join(t",")}:${line.show}" :: seen
            Nil

          override def heading(level: Int, content: List[Inline], line: Int): Block =
            seen = t"heading:${Markdowns.plain(content)}:${line.show}" :: seen
            Block.Heading(level, content)

        Markdowns.convert(document, hooks)
        seen.reverse

      . assert: seen =>
          val expected: List[Text] =
            List
              ( t"heading:Title:1",
                t"code:code:3",
                t"link:y:3",
                t"fence:scala:7",
                t"heading:Title:11" )

          seen == expected

      test(m"repeated headings are numbered as anchors"):
        val anchors = Markdowns.Anchors()
        val first: Text = anchors.anchor(t"title")
        val second: Text = anchors.anchor(t"title")
        val third: Text = anchors.anchor(t"title")
        List(first, second, third, anchors.anchor(t""))

      . assert(_ == List(t"title", t"title-1", t"title-2", t"section"))

      test(m"a slug is lower-case, with spaces hyphenated and punctuation dropped"):
        Markdowns.slug(t"Hello, World! (v2)")

      . assert(_ == t"hello-world-v2")

      test(m"the title is the first heading"):
        Markdowns.title(Markdowns.convert(document))

      . assert(_ == t"Title")

      test(m"rewrite replaces inside a quotation"):
        val blocks: List[Block] = List(Block.Quotation(List(Block.Rule())))

        Markdowns.rewrite(blocks):
          case Block.Rule(_) => List(Block.Paragraph(Inline.text(t"filled")))
          case _             => Unset

      . assert(_ == List(Block.Quotation(List(Block.Paragraph(Inline.text(t"filled"))))))

    suite(m"Progress"):
      test(m"the fraction is the weight done over the weight planned"):
        val progress = Progress[Int](weight = identity(_), caption = _.show)
        progress.plan(1, 10)
        progress.plan(3, 10)
        progress.step(1, 10)
        progress.fraction

      . assert(_ == 0.25)

      test(m"a finished phase counts whole whatever was planned"):
        val progress = Progress[Int](weight = _ => 1, caption = _.show)
        progress.plan(1, 10)
        progress.finish(1)
        progress.fraction

      . assert(_ == 1.0)

    suite(m"Statuses"):
      val standard: List[Int] =
        List
          ( Tool.UsageError, Tool.InstallFailed, Tool.NoUpgrade, Tool.UpgradeFailed, Tool.NoMachine,
            Tool.RemoteFailed, Tool.NoWeb, Tool.NotServing, Tool.Unimplemented, Tool.NoCredential )

        . map(_.code)

      test(m"the standard statuses are distinct"):
        standard.stdlib.toSet.size == standard.stdlib.length

      . assert(_ == true)

      test(m"the standard statuses are 2 or 8 to 31"):
        standard.stdlib.forall: code => code == 2 || (code >= 8 && code <= 31)

      . assert(_ == true)

    suite(m"Themes"):
      test(m"a colour subdued to nothing is the ground"):
        TerminalTheme.Solarized.subdue(Chroma(0xffffff), 0.0)

      . assert(_ == TerminalTheme.Solarized.background)

      test(m"a colour subdued wholly is itself"):
        TerminalTheme.Solarized.subdue(Chroma(0x123456), 1.0)

      . assert(_ == Chroma(0x123456))

      test(m"Solarized's ground is iridescence's base03"):
        TerminalTheme.Solarized.background

      . assert(_ == Chroma(0x002b36))

    suite(m"Frames"):
      test(m"frames split across chunk boundaries"):
        val one: Data = t"hello".sysData
        val two: Data = t"world!".sysData
        val whole: Data = Frames.join(List(Frames.frame(one), Frames.frame(two)))

        val chunks: List[Data] =
          List
            ( Frames.slice(whole, 0, 3),
              Frames.slice(whole, 3, 12),
              Frames.slice(whole, 12, whole.length) )

        Frames.split(chunks).map(_.utf8)

      . assert(_ == List(t"hello", t"world!"))

      test(m"an empty frame survives"):
        Frames.split(Frames.frame(Frames.join(Nil))).stdlib.length

      . assert(_ == 1)

    suite(m"ObjectStore"):
      test(m"a blob is stored under its digest, verified, and pruned"):
        Filing.temporary: directory =>
          val store: ObjectStore = ObjectStore(directory, t".blob")
          val data: Data = t"content".sysData
          val digest: Text = store.put(data)
          val verified: Boolean = store.put(t"bad", data)
          val present: Boolean = store.has(digest) && store.get(digest).let(_.utf8) == t"content"
          val missing: List[Text] = store.missing(List(digest, t"nothere"))
          val pruned: Int = store.prune(Set())
          (digest == Digests.of(data), verified, present, missing, pruned, store.has(digest))

      . assert(_ == (true, false, true, List(t"nothere"), 1, false))

    suite(m"Filing"):
      test(m"a file is replaced whole, with its parents made"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "deep" / "file.txt")
          val first: Boolean = Filing.replace(file, t"one")
          val second: Boolean = Filing.replace(file, t"two")
          (first, second, Filing.text(file))

      . assert(_ == (true, true, t"two"))

      test(m"a tree digest is stable and names its files"):
        Filing.temporary: directory =>
          Filing.replace(unsafely(directory / "a.txt"), t"a")
          Filing.replace(unsafely(directory / "b.txt"), t"b")
          val one: Text = Digests.tree(directory)
          Filing.replace(unsafely(directory / "b.txt"), t"c")
          (one == Digests.tree(directory), one.length)

      . assert(_ == (false, 64))

      test(m"a leading ~/ is the user's home, and any other path is itself"):
        val home: Text = Optional(java.lang.System.getProperty("user.home")).let(_.tt).or(t"~")
        (Filing.expand(t"~/a/b") == t"$home/a/b", Filing.expand(t"/a/~/b"), Filing.expand(t"~a"))

      . assert(_ == (true, t"/a/~/b", t"~a"))

    suite(m"Memo"):
      test(m"a document is read again once its file has changed, and is unset once it has gone"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "config.tel")
          val absent: Boolean = Memo.document(file).absent
          Filing.replace(file, t"tel 1.0\nport 1\n")
          val first: Optional[Text] = Memo.document(file).let(_.field(t"port")).let(_.primaryAtom)
          Filing.replace(file, t"tel 1.0\nport 2000\n")
          val second: Optional[Text] = Memo.document(file).let(_.field(t"port")).let(_.primaryAtom)
          Filing.wipe(file)
          (absent, first, second, Memo.document(file).absent)

      . assert(_ == (true, t"1", t"2000", true))

    suite(m"Shared"):
      val first: Lines = Lines(List(Line(t"alpha", t"First letter"), Line(t"beta", t"Second")))
      val second: Lines = Lines(List(Line(t"beta", t"Second letter"), Line(t"gamma", t"Third")))

      def info(reader: Shares.Reader, name: Text): Optional[Text] =
        reader.read((ratel.root / t"line").find(name).let(_.text(t"info")))

      // What tells one published file from another: a file moved onto the name is a new one.
      def key(file: Path on Linux): AnyRef =
        jnf.Files.readAttributes(jnf.Path.of(file.encode.s), classOf[jnfa.BasicFileAttributes])
        . nn.fileKey().nn

      test(m"a published value is found by its key, with its parents made"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "deep" / "lines.ratel")
          val published: Boolean = Shares.publish(file, first)
          val reader: Shares.Reader = Shares.Reader(file, 0L)

          try (published, info(reader, t"beta"), info(reader, t"gamma")) finally reader.close()

      . assert(_ == (true, t"Second", Unset))

      test(m"a reader made before anything is published reads what is published later"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "lines.ratel")
          val reader: Shares.Reader = Shares.Reader(file, 0L)

          try
            val before: Optional[Text] = info(reader, t"alpha")
            Shares.publish(file, first)
            (before, reader.attached, info(reader, t"alpha"))
          finally reader.close()

      . assert(_ == (Unset, false, t"First letter"))

      test(m"a reader sees a newer edition at its next read"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "lines.ratel")
          Shares.publish(file, first)
          val reader: Shares.Reader = Shares.Reader(file, 0L)

          try
            val before: List[Optional[Text]] = List(t"alpha", t"beta").map(info(reader, _))
            Shares.publish(file, second)
            (before, List(t"alpha", t"beta", t"gamma").map(info(reader, _)))
          finally reader.close()

      . assert(_ == (List(t"First letter", t"Second"), List(Unset, t"Second letter", t"Third")))

      test(m"a reader does not look for a newer edition within its interval"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "lines.ratel")
          Shares.publish(file, first)
          val reader: Shares.Reader = Shares.Reader(file, 3600000L)

          try
            val before: Optional[Text] = info(reader, t"alpha")
            Shares.publish(file, second)
            (before, info(reader, t"alpha"))
          finally reader.close()

      . assert(_ == (t"First letter", t"First letter"))

      test(m"a value which is already published is not written again"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "lines.ratel")
          Shares.publish(file, first)
          val one: AnyRef = key(file)
          val again: Boolean = Shares.publish(file, first)
          val same: Boolean = key(file) == one
          Shares.publish(file, second)
          (again, same, key(file) == one)

      . assert(_ == (true, true, false))

      test(m"a file which is not an image is read as nothing, and replaced by a publication"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "lines.ratel")
          Filing.replace(file, t"Two households, both alike in dignity")
          val reader: Shares.Reader = Shares.Reader(file, 0L)

          try
            val before: Optional[Text] = info(reader, t"alpha")
            (before, Shares.publish(file, first), info(reader, t"alpha"))
          finally reader.close()

      . assert(_ == (Unset, true, t"First letter"))

      test(m"a closed reader reads nothing"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "lines.ratel")
          Shares.publish(file, first)
          val reader: Shares.Reader = Shares.Reader(file, 0L)
          val before: Optional[Text] = info(reader, t"alpha")
          reader.close()
          (before, info(reader, t"alpha"), reader.attached)

      . assert(_ == (t"First letter", Unset, false))

      test(m"readers on many threads read while a publisher replaces the file"):
        Filing.temporary: directory =>
          val file: Path on Linux = unsafely(directory / "lines.ratel")
          Shares.publish(file, first)
          val reader: Shares.Reader = Shares.Reader(file, 0L)
          val wrong: juca.AtomicInteger = juca.AtomicInteger(0)

          // `beta` is in both editions, so every read finds one or the other, whole.
          val threads: List[Thread] =
            List(1, 2, 3, 4).map: _ =>
              Thread(new Runnable:
                def run(): Unit =
                  List.range(0, 200).each: _ =>
                    val read: Optional[Text] = info(reader, t"beta")
                    if read != t"Second" && read != t"Second letter" then wrong.incrementAndGet())

          try
            threads.each(_.start())

            List.range(0, 20).each: turn =>
              Shares.publish(file, if turn%2 == 0 then second else first)

            threads.each(_.join())
            wrong.get
          finally reader.close()

      . assert(_ == 0)

      test(m"a share is a file under the tool's cache for the project, one for each project"):
        import environments.javaBaseEnvironment
        val one: Optional[Text] = Shares.path(t"fuel", t"/work/one", t"help").let(_.encode)
        val two: Optional[Text] = Shares.path(t"fuel", t"/work/two", t"help").let(_.encode)
        val cache: Optional[Text] = Shares.cache(t"fuel", t"/work/one").let(_.encode)
        (one != two, one.lay(t"")(_.skip(cache.or(t"").length)))

      . assert(_ == (true, t"/share/help.ratel"))

      test(m"a tool's project is found above a directory, which is its own root without one"):
        Filing.temporary: directory =>
          val root: Text = directory.encode
          Filing.replace(unsafely(directory / ".pyrocosm" / "fuel" / "config.tel"), t"")
          Filing.replace(unsafely(directory / "src" / "main" / "x.scala"), t"")

          ( Shares.root(t"fuel", t"$root/src/main") == root, Shares.root(t"fuel", root) == root,
            Shares.root(t"flame", t"$root/src/main") == t"$root/src/main" )

      . assert(_ == (true, true, true))

    suite(m"Project"):
      test(m"an entry resolves under the root unless absolute"):
        val project = Tool.Project(unsafely(t"/tmp/root".as[Path on Linux]), Unset, Unset)
        List(project.resolve(t"src").encode, project.resolve(t"/abs").encode)

      . assert(_ == List(t"/tmp/root/src", t"/abs"))

      // A configuration may say `store .`, which a path is not decoded from as it is written.
      test(m"an entry which is the root, or is written with dots or a stray slash, resolves"):
        val project = Tool.Project(unsafely(t"/tmp/root".as[Path on Linux]), Unset, Unset)

        List(t".", t"./src", t"src/", t"src//main", t"../shared", t"src/../doc", t"/abs/./x/..")
        . map(project.resolve(_).encode)

      . assert:
          _ == List
            ( t"/tmp/root", t"/tmp/root/src", t"/tmp/root/src", t"/tmp/root/src/main",
              t"/tmp/shared", t"/tmp/root/doc", t"/abs" )

      test(m"an entry which climbs above the filesystem's root resolves to the root"):
        val project = Tool.Project(unsafely(t"/tmp".as[Path on Linux]), Unset, Unset)
        project.resolve(t"../../..").encode

      . assert(_ == t"/")

      test(m"a path relative to the root loses the root"):
        val project = Tool.Project(unsafely(t"/tmp/root".as[Path on Linux]), Unset, Unset)
        project.relative(t"/tmp/root/src/x.scala")

      . assert(_ == t"src/x.scala")

      test(m"entries split a setting on colons"):
        val project = Tool.Project(unsafely(t"/tmp/root".as[Path on Linux]), Unset, Unset)
        project.entries(t"a::b").map(_.encode)

      . assert(_ == List(t"/tmp/root/a", t"/tmp/root/b"))

    suite(m"Diversions"):
      test(m"two threads' output stays apart"):
        val left = ji.ByteArrayOutputStream()
        val right = ji.ByteArrayOutputStream()
        val sink = ji.ByteArrayOutputStream()

        def print(text: String): Unit = java.lang.System.out.nn.print(text)

        val thread1 = Thread(new Runnable:
          def run(): Unit = Diversions.threaded(left, sink)(print("left")))

        val thread2 = Thread(new Runnable:
          def run(): Unit = Diversions.threaded(right, sink)(print("right")))

        thread1.start(); thread2.start(); thread1.join(); thread2.join()
        (left.toString("UTF-8").nn.tt, right.toString("UTF-8").nn.tt)

      . assert(_ == (t"left", t"right"))
