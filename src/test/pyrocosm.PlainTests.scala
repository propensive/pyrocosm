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

import soundness.{Channel as _, Control as _, Filter as _, Glyph as _, Language as _, Origin as _,
  Status as _, *}

import ethereal.Terminus
import palettes.solarizedDarkGaugePalette
import tableStyles.thickTableStyle
import textMetrics.uniformMetric

// What a tool prints where its output is not a terminal: the choice of a screen or a stream,
// and the main panel of an interface alone, plainly, once it has come to rest.
object PlainTests extends Suite(m"Pyrocosm plain output tests"):
  def run(): Unit =
    given Environment = name => Unset

    val colourful: Termcap = new Termcap:
      def ansi: Boolean = true
      def color: ColorDepth = ColorDepth.TrueColor

    // A frontend printing into memory, through streams which say they are a terminal's.
    def capture(run: PlainFrontend => Unit): Text =
      val bytes = ji.ByteArrayOutputStream()
      val out = ji.PrintStream(bytes, true, "UTF-8")
      given Stdio = Stdio(out, out, null, colourful)
      run(PlainFrontend(width = 40))
      out.flush()
      String(bytes.toByteArray, "UTF-8").nn.tt

    def panel(id: Text, role: Panel.Role, content: Live[Sequence[Block]]): Panel =
      Panel(Panel.Id(id), role, Unset, content)

    def lines(text: Text): List[Text] = text.cut(t"\n").map(_.trim).filter(!_.nil)

    test(m"a screen needs a terminal for both input and output"):
      List
        ( Medium(Terminus.Terminal, Terminus.Terminal),
          Medium(Terminus.Terminal, Terminus.Pipe),
          Medium(Terminus.Pipe, Terminus.Terminal),
          Medium(Terminus.Pipe, Terminus.Pipe) )

    . assert(_ == List(Medium.Screen, Medium.Stream, Medium.Stream, Medium.Stream))

    test(m"the two streams are one only where both are a terminal"):
      List
        ( Medium.joined(Terminus.Terminal, Terminus.Terminal),
          Medium.joined(Terminus.Terminal, Terminus.Pipe),
          Medium.joined(Terminus.Pipe, Terminus.Terminal),
          Medium.joined(Terminus.Pipe, Terminus.Pipe) )

    . assert(_ == List(true, false, false, false))

    // What is printed on each stream, through the streams as they are routed for a client
    // whose output and error streams are these.
    def routes(output: Terminus, error: Terminus): (Text, Text) =
      val outBytes = ji.ByteArrayOutputStream()
      val errBytes = ji.ByteArrayOutputStream()
      val out = ji.PrintStream(outBytes, true, "UTF-8")
      val err = ji.PrintStream(errBytes, true, "UTF-8")
      given Stdio = Medium.routed(Stdio(out, err, null, colourful), output, error)
      Err.println(t"wrong")
      Out.println(t"result")
      Err.println(t"abandoned")
      def text(bytes: ji.ByteArrayOutputStream): Text = String(bytes.toByteArray, "UTF-8").nn.tt
      (text(outBytes), text(errBytes))

    test(m"at a terminal, the error stream's lines go down the output stream, in order"):
      routes(Terminus.Terminal, Terminus.Terminal)
    . assert(_ == (t"wrong\nresult\nabandoned\n", t""))

    test(m"a stream which is redirected keeps the two apart"):
      List
        ( routes(Terminus.Terminal, Terminus.Pipe),
          routes(Terminus.Pipe, Terminus.Terminal),
          routes(Terminus.Pipe, Terminus.Pipe) )

    . assert(_.all(_ == (t"result\n", t"wrong\nabandoned\n")))

    test(m"the error stream is bare where it alone is not a terminal"):
      List
        ( Medium.bare(Terminus.Terminal, Terminus.Terminal),
          Medium.bare(Terminus.Terminal, Terminus.Pipe),
          Medium.bare(Terminus.Pipe, Terminus.Terminal),
          Medium.bare(Terminus.Pipe, Terminus.Pipe) )

    . assert(_ == List(false, true, false, false))

    // Styled text, a link, a cursor saved and a character of several bytes, printed on each
    // stream of a client whose output is a terminal and whose errors go to a file.
    test(m"a redirected error stream is sent no escape sequence, and the terminal still is"):
      val outBytes = ji.ByteArrayOutputStream()
      val errBytes = ji.ByteArrayOutputStream()
      val out = ji.PrintStream(outBytes, true, "UTF-8")
      val err = ji.PrintStream(errBytes, true, "UTF-8")
      val streams: Stdio = Stdio(out, err, null, colourful)
      given Stdio = Medium.routed(streams, Terminus.Terminal, Terminus.Pipe)
      Err.println(e"$Bold(wrong) ↯")
      val link: Text = t"\u001b]8;;https://example.com/\u001b\\link\u001b]8;;\u0007"
      Err.println(t"$link \u001b7kept\u001b[0m")
      Out.println(e"$Bold(result)")
      def text(bytes: ji.ByteArrayOutputStream): Text = String(bytes.toByteArray, "UTF-8").nn.tt
      (text(errBytes), text(outBytes).contains(t"\u001b["))

    . assert(_ == (t"wrong ↯\nlink kept\n", true))

    // A variable set to nothing is as good as unset, and set to anything else, even `0`, is set.
    test(m"output is styled only on a terminal, and only where NO_COLOR is not set"):
      List[Optional[Text]](Unset, t"", t"1", t"0").map: noColor =>
        (Medium.styled(Terminus.Terminal, noColor), Medium.styled(Terminus.Pipe, noColor))

    . assert(_ == List((true, false), (true, false), (false, false), (false, false)))

    test(m"NO_COLOR is read from the environment a command was invoked in"):
      val unset: Environment = name => Unset
      val empty: Environment = name => if name == t"NO_COLOR" then t"" else Unset
      val set: Environment = name => if name == t"NO_COLOR" then t"1" else Unset
      val other: Environment = name => if name == t"COLOR" then t"1" else Unset

      List(unset, empty, set, other).map: environment =>
        (Medium.styled(Terminus.Terminal, environment), Medium.styled(Terminus.Pipe, environment))

    . assert(_ == List((true, false), (true, false), (false, false), (true, false)))

    // `COLUMNS` first, then what the terminal says, then 100; and never more than 160.
    test(m"the width is COLUMNS, else the terminal's, else 100, and at most 160"):
      def wide(columns: Int): Termcap = new Termcap:
        def ansi: Boolean = true
        def color: ColorDepth = ColorDepth.TrueColor
        override def width: Int = columns

      def declared(columns: Text): Environment =
        name => if name == t"COLUMNS" then columns else Unset

      val undeclared: Environment = name => Unset

      List
        ( Medium.columns(wide(72))(using declared(t"90")),
          Medium.columns(wide(72))(using undeclared),
          Medium.columns(wide(72))(using declared(t"0")),
          Medium.columns(colourful)(using undeclared),
          Medium.columns(using undeclared),
          Medium.columns(wide(200))(using undeclared),
          Medium.columns(using declared(t"200")) )

    . assert(_ == List(90, 72, 72, 100, 100, 160, 160))

    test(m"only the main panel of an interface is printed"):
      val interface =
        Interface
          ( Inline.text(t"The title"),
            List
              ( panel(t"nav", Panel.Role.Navigation, Live(Sequence(Block.paragraph(t"contents")))),
                panel(t"main", Panel.Role.Primary, Live(Sequence(Block.paragraph(t"the matter")))),
                panel(t"log", Panel.Role.Log, Live(Sequence(Block.paragraph(t"a message")))) ) )

      lines(capture(_.run(interface)(_ => ())))

    . assert(_ == List(t"the matter"))

    test(m"a transcript is the main panel where nothing is primary"):
      val interface =
        Interface
          ( Inline.text(t"The title"),
            List
              ( panel(t"nav", Panel.Role.Navigation, Live(Sequence(Block.paragraph(t"contents")))),
                panel
                  ( t"main", Panel.Role.Transcript,
                    Live(Sequence(Block.paragraph(t"an entry"))) ) ) )

      lines(capture(_.run(interface)(_ => ())))

    . assert(_ == List(t"an entry"))

    test(m"styled content is printed without escape sequences"):
      val content: Sequence[Block] =
        Sequence(Block.Notice(Tone.Failure, Unset, List(Block.paragraph(t"bad"))))

      val interface = Interface(Nil, List(panel(t"main", Panel.Role.Primary, Live(content))))
      val output = capture(_.run(interface)(_ => ()))
      (output.contains(t"bad"), output.contains(t"\u001b"))

    . assert(_ == (true, false))

    test(m"the frontend closes once it has printed"):
      val interface = Interface(Nil, List(panel(t"main", Panel.Role.Primary, Live(Sequence()))))
      var events: List[Event] = Nil
      capture(_.run(interface) { event => events = event :: events })
      events

    . assert(_ == List(Event.Closed))

    test(m"nothing is printed until the work in flight is over, and no gauge of it then"):
      val content: Live[Sequence[Block]] = Live(Sequence(Block.paragraph(t"first")))
      val interface = Interface(Nil, List(panel(t"main", Panel.Role.Primary, content)))
      interface.activities() =
        Sequence(Activity(t"work", Inline.text(t"working"), Status.Fraction(0.5)))

      val output = capture: frontend =>
        val task: Runnable = () =>
          Thread.sleep(100)
          content() = Sequence(Block.paragraph(t"first"), Block.paragraph(t"second"))
          interface.activities() = Sequence()

        val worker = Thread(task)

        worker.start()
        frontend.run(interface)(_ => ())
        worker.join()

      lines(output)

    . assert(_ == List(t"first", t"second"))

    test(m"a frontend stopped while the work is in flight prints what is at rest"):
      val spinner: Block = Block.Gauge(Status.Indeterminate(), Inline.text(t"thinking"))
      val content: Live[Sequence[Block]] = Live(Sequence(Block.paragraph(t"settled"), spinner))
      val interface = Interface(Nil, List(panel(t"main", Panel.Role.Primary, content)))
      interface.activities() =
        Sequence(Activity(t"work", Inline.text(t"working"), Status.Indeterminate()))

      val output = capture: frontend =>
        val task: Runnable = () =>
          Thread.sleep(100)
          frontend.stop()

        val stopper = Thread(task)

        stopper.start()
        frontend.run(interface)(_ => ())
        stopper.join()

      lines(output)

    . assert(_ == List(t"settled"))

    test(m"a stream's termcap writes styled text as its characters alone"):
      val bytes = ji.ByteArrayOutputStream()
      val out = ji.PrintStream(bytes, true, "UTF-8")
      given Stdio = Medium.plain(Stdio(out, out, null, colourful))
      Out.println(e"$Bold(strong)")
      out.flush()
      String(bytes.toByteArray, "UTF-8").nn.tt.trim

    . assert(_ == t"strong")
