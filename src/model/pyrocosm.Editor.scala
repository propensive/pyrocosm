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

import java.util.concurrent.atomic as juca

// How a place in a file is linked to, so that a terminal which follows links opens the file
// there: a URL with `{path}`, `{line}` and `{column}` where the file's absolute path and the
// position within it, each counted from one, are to be written. The default is a `file:` URL
// with the position as its fragment, which a terminal hands to whatever opens the file and
// which iTerm2 reads itself; an editor with a URL scheme of its own is given by its template,
//
//     zed://file{path}:{line}:{column}
//     vscode://file{path}:{line}:{column}
//
// The user says which once for every tool, as `editor-link` in the shared `config.tel`; a tool
// tells the renderers of its process with `prefer`, and a renderer made without an editor
// takes the one preferred.
object Editor:
  val default: Editor = Editor(t"file://{path}#{line}:{column}")

  private val chosen: juca.AtomicReference[Editor] = juca.AtomicReference(default)

  def preferred: Editor = chosen.get.nn
  def prefer(editor: Editor): Unit = chosen.set(editor)

case class Editor(template: Text):
  // The link to a location, if its file is known by an absolute path; a location with no line
  // is the start of its file.
  def link(location: Block.Location): Optional[Text] =
    location.file.let: (file: Text) =>
      template
      . sub(t"{path}", file.sub(t"%", t"%25").sub(t" ", t"%20").sub(t"#", t"%23"))
      . sub(t"{line}", location.line.or(1).show)
      . sub(t"{column}", location.column.or(1).show)
