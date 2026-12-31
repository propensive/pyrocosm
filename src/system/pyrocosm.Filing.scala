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

import charsets.utf8Charset
import filesystemBackends.javaBaseFilesystem
import filesystemOptions.{deleteRecursively, dereferenceSymlinks}
import filesystemTraversal.preOrderTraversal
import logging.silentLogging
import textSanitizers.skipSanitizer

// The handful of filesystem operations every tool writes for itself, each the one place it is
// written: a file replaced whole (authored beside the target and moved onto it, so a reader
// never sees half of one), a file's text, the regular files beneath a directory, a directory
// emptied, a scratch directory for the length of a block, and a path's canonical form.
object Filing:
  // Replaces `path` with `data`, creating its parents; `false` if it could not be written.
  def replace(path: Path on Linux, data: Data): Boolean =
    def write(handle: (Handle & Granting[Grant.Read & Grant.Write])^)(using Emit[Truncation.Error])
    :   Unit =

      handle.write(data)

    safely(path.create[File](CreateFlag.Replace, CreateFlag.Parents) { handle ?=> write(handle) })
    . present

  def replace(path: Path on Linux, text: Text): Boolean = replace(path, text.sysData)

  // The whole text of `path`, or `Unset` if it is absent or unreadable.
  def text(path: Path on Linux): Optional[Text] = safely(path.read[Text])

  def data(path: Path on Linux): Optional[Data] = safely(path.read[Data])

  // The regular files beneath `directory`, in pre-order; nothing for a path that is not one.
  def beneath(directory: Path on Linux): List[Path on Linux] =
    safely(directory.descendants.to[List].filter(_.entry() != Directory)).or(Nil)

  // Deletes `path` and everything beneath it, if it exists.
  def wipe(path: Path on Linux): Unit = safely(path.wipe())

  // Whether `path` exists.
  def exists(path: Path on Linux): Boolean = safely(path.existent()).or(false)

  // Whether `path` is a directory.
  def directory(path: Path on Linux): Boolean =
    safely(path.entry() == Directory).or(false)

  // The size of `path` in bytes and when it was last modified, in milliseconds since the
  // epoch, read without opening it; a directory's size is nothing. `Unset` if it is absent.
  def stat(path: Path on Linux): Optional[(Long, Long)] =
    safely:
      val size: Long = if path.entry() == File then path.filesize().long else 0L
      (size, path.modified[Instant over Unix]().long)

  // The nearest `marker` at or above `directory`: `directory/<marker…>` if it exists, else
  // its parent's, and so on to the root, as `.git` is found, so that a command works from
  // anywhere inside a project. `marker` is the names of a path beneath each directory tried
  // (`.pyrocosm`, a tool's name, `config.tel`), and what is sought is that whole path: a
  // directory holding only its first names does not end the search. `Unset` if no ancestor
  // has one.
  def nearest(directory: Path on Linux, marker: Text*): Optional[Path on Linux] =
    val names: List[Text] = List(marker*)

    def beneath(directory: Path on Linux): Optional[Path on Linux] =
      safely:
        names.fold(directory) { (path: Path on Linux, name: Text) => path / Name[Linux](name) }

    def recur(directory: Path on Linux): Optional[Path on Linux] =
      beneath(directory).let { (found: Path on Linux) => if exists(found) then found else Unset }
      . or(safely(directory.parent).let(recur(_)))

    recur(directory)

  def nearest(directory: Text, marker: Text*): Optional[Path on Linux] =
    safely(directory.as[Path on Linux]).let(nearest(_, marker*))

  // The directory at or above `directory` which holds the nearest `marker`: a project's root.
  def holding(directory: Path on Linux, marker: Text*): Optional[Path on Linux] =
    // One level up for each name of the marker.
    List(marker*).fold(nearest(directory, marker*)):
      (path: Optional[Path on Linux], name: Text) =>
        path.let { (path: Path on Linux) => path.parent }

  // A fresh, empty directory under the JVM's temporary directory for the duration of `block`:
  // a galilei `Scratch` loan, so it and everything in it are deleted when `block` ends, however
  // it ends. Nothing here makes temporary storage through the JDK, whose files outlive a
  // long-lived JVM.
  def temporary[result](block: Path on Linux => result): result =
    import temporaryDirectories.javaBaseTemporaryDirectory

    unsafely:
      temporaryDirectory[Path on Linux].open[Scratch](Read & Write): handle ?=>
        block(handle.stem)

  // A path somebody wrote, as an absolute one: itself if it starts with `/`, and from the
  // directory `base` otherwise. It is written by hand, so it may name the base itself (`.`), a
  // directory above it (`../shared`), or end in a `/`: its `.`s and empty names are dropped
  // and each `..` takes the name before it, as far as `/`, since a path is not decoded from a
  // text which has them. This is the one place a relative path becomes an absolute one, and
  // `base` is always given: the directory of the file the path is written in (`beside`), the
  // root of the project a configuration speaks of, or the directory a command was run in,
  // which the command brings with it. It is never the directory the process was started in,
  // which for a daemon is wherever its first command happened to be run.
  def resolve(base: Text, entry: Text): Path on Linux =
    val written: Text = if entry.starts(t"/") then entry else base + t"/" + entry

    def recur(names: List[Text], done: List[Text]): List[Text] = names match
      case name :: more =>
        if name == t"" || name == t"." then recur(more, done)
        else if name == t".." then
          done match
            case _ :: above => recur(more, above)
            case _          => recur(more, Nil)
        else recur(more, name :: done)

      case _ =>
        done.reverse

    unsafely((t"/" + recur(written.cut(t"/"), Nil).join(t"/")).as[Path on Linux])

  def resolve(base: Path on Linux, entry: Text): Path on Linux = resolve(base.encode, entry)

  // A path written in the file `file`, which is from that file's own directory: a stylesheet a
  // presentation names, or a source a document quotes. A file which is at the root has the
  // root for its directory.
  def beside(file: Text, entry: Text): Path on Linux =
    val directory: List[Text] = file.cut(t"/").reverse match
      case _ :: above => above.reverse
      case _          => Nil

    resolve(directory.join(t"/"), entry)

  def beside(file: Path on Linux, entry: Text): Path on Linux = beside(file.encode, entry)

  // `path` with `root/` removed from its front, if it is beneath it: how a tool names a file
  // of a project to its user.
  def relative(root: Text, path: Text): Text =
    if path.starts(t"$root/") then path.skip(root.length + 1) else path

  // `path` with a leading `~/` as the invoking user's home, as a shell would expand it; any
  // other path as it is, and this one too where the JVM knows no home.
  def expand(path: Text): Text =
    val home: Optional[Text] = _root_.pyrocosm.Platform.property(t"user.home")
    if path.starts(t"~/") then home.lay(path) { home => t"$home${path.skip(1)}" } else path

  // The canonical form of `path`: symlinks resolved, as `realpath`, or `path` itself if it
  // does not exist. One which is relative is taken from the JVM's working directory. The
  // JDK's, here and nowhere else: galilei's `realPath` is of a path already read as one, which
  // a relative path, or one with `.` or `..` in it, is not.
  def canonical(path: Text): Text =
    try java.nio.file.Path.of(path.s).nn.toRealPath().nn.toString.tt
    catch case _: Exception => path
