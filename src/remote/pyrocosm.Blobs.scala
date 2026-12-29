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

// Excluded from the umbrella: `Channel` (anticipation's, of a colour), which would outrank this
// package's own, since a wildcard import beats a package member declared in another file.
import soundness.{Channel as _, *}

import filesystemBackends.javaBaseFilesystem
import filesystemOptions.dereferenceSymlinks
import filesystemTraversal.preOrderTraversal
import systems.javaBaseSystem

// Content-addressed shipping of classpath entries between machines. A jar is named by the
// Blake3 digest of its bytes (`Digests`); a directory of classes is first bundled into a jar
// deterministically — entries sorted by path, epoch timestamps — so that the same classes give
// the same digest however they were laid down. A machine keeps every blob it has received under
// `$XDG_CACHE_HOME/pyrocosm/blobs/<digest>.jar`, shared by every tool on it, so a worker asks
// only for the digests it lacks and a controller sends only those.
object Blobs:
  // One classpath entry as the wire describes it: its digest, whether it was a directory at
  // the sender (so the receiver knows the blob is a bundle), and its name for messages.
  case class Entry(digest: Text, directory: Boolean, name: Text)

  // A frame's worth of a blob in transit.
  val chunk: Int = 1024*1024

  def digest(data: Data): Text = Digests.of(data)

  private def relative(root: Path on Linux, path: Path on Linux): Text =
    val prefix: Text = root.encode
    val whole: Text = path.encode

    if whole.starts(prefix)
    then whole.s.substring((prefix.s.length + 1).min(whole.s.length)).nn.tt
    else whole

  // A file's name within a jar as the path it is there: its segments, without any which is
  // empty.
  private def within(name: Text): Path on Zip =
    unsafely:
      name.cut(t"/").filter(_ != t"").stdlib.foldLeft(% : Path on Zip): (path, segment) =>
        path / Name[Zip](segment)

  // Files as one jar, each under the name it is given, which is its path of `/`-separated
  // segments: in the order of their names and with no times, so that the same files are the
  // same bytes, and have the same digest, wherever and whenever they are put together. Of two
  // files given one name, the later is kept.
  def pack(files: List[(Text, Data)]): Data =
    val sorted: List[(Text, Data)] =
      files.stdlib.reverse.distinctBy(_(0)).sortBy(_(0).s).to(List)

    val entries: List[Zip.Entry] = sorted.map: (name, data) => Zip.Entry(within(name), data)
    unsafely(Zipfile(entries).serialize).memoize

  // Whether a jar's entry may be written beneath a directory by its name: one whose name, read
  // as a path, would climb out of the directory, or is no path at all, may not.
  private def confined(segments: List[Text]): Boolean =
    def plain(segment: Text): Boolean =
      segment != t".." && segment != t"." && !segment.contains(t"\\") &&
        !segment.contains(t"\u0000")

    !segments.nil && segments.all(plain(_))

  // Writes each file of a jar beneath `directory`, and nowhere else, whatever it is named:
  // `false` if the data is not a jar, if a file could not be written, or if any entry is
  // named for somewhere which is not beneath the directory, in which case nothing at all is
  // written.
  def unpack(data: Data, directory: Path on Linux): Boolean =
    val files: Optional[List[(List[Text], Zip.Entry)]] = safely:
      Zipfile.read(data).entries.filter(!_.directory).map: entry =>
        (entry.ref.encode.cut(t"/").filter(_ != t""), entry)

    files.lay(false): files =>
      files.all { (segments, _) => confined(segments) } && files.all: (segments, entry) =>
        val target: Optional[Path on Linux] = safely:
          segments.stdlib.foldLeft(directory): (path, segment) => path / Name[Linux](segment)

        val content: Optional[Data] = safely(entry.contents.memoize)

        target.lay(false): target =>
          content.lay(false)(Filing.replace(target, _))

  // A directory's regular files as one jar, in a canonical order with no timestamps.
  def bundle(directory: Path on Linux): Data raises Io.Error =
    val files: List[Path on Linux] =
      directory.descendants.to[List].filter(_.entry() != Directory)

    pack(files.map { file => (relative(directory, file), file.read[Data]) })

  // The entry and the bytes for a classpath path: a jar is read as it is, a directory bundled.
  def prepare(path: Path on Linux, name: Text): (Entry, Data) raises Io.Error =
    if path.entry() == Directory then
      val data: Data = bundle(path)
      (Entry(digest(data), true, name), data)
    else
      val data: Data = path.read[Data]
      (Entry(digest(data), false, name), data)

  // The offsets at which `data` splits into frames of at most `chunk` bytes; a single empty
  // chunk for empty data, so the receiver always sees a last chunk.
  def chunks(data: Data): List[(Int, Data)] =
    if data.length == 0 then List((0, data)) else
      def recur(offset: Int, acc: List[(Int, Data)]): List[(Int, Data)] =
        if offset >= data.length then acc.reverse
        else
          val until: Int = (offset + chunk).min(data.length)
          recur(until, (offset, Frames.slice(data, offset, until)) :: acc)

      recur(0, Nil)

  // The cache directory, created if absent; `Unset` if the environment names no cache home or
  // it cannot be created.
  def store(using Environment): Optional[Store] =
    safely(Xdg.cacheHome[Path on Linux] / "pyrocosm" / "blobs").let(ObjectStore.at(_, t".jar"))

  // The blob cache is a content-addressed store of `.jar` files.
  type Store = ObjectStore

  // Reassembles blobs from chunks as they arrive, in any interleaving, and stores each when
  // its last chunk has come. `receive` answers whether a completed blob was good.
  class Assembly(store: Store):
    private val mutex: Mutex = Mutex()

    // The chunks of each blob still arriving, newest first: written in place, under the
    // mutex, so that a chunk costs the same however many blobs are in transit.
    private val parts: Registry.Shared[Text, List[Data]] = Registry.Shared()

    def receive(digest: Text, data: Data, last: Boolean): Optional[Boolean] = mutex:
      if !last then
        parts: registry =>
          registry(digest) = data :: registry.fetch(digest, Nil)

        Unset
      else
        val sofar: List[Data] = data :: parts(_.pull(digest, Nil))
        val whole: Data = Frames.join(sofar.reverse)
        store.put(digest, whole)

    // The chunk a tool's `blob` message has just announced on `session`, which is the raw
    // frame after it: received as `receive` would. `false`, too, where what follows is not a
    // raw frame, since the blob is then lost.
    def take[message](session: Peer.Session[message], digest: Text, last: Boolean)
    :   Optional[Boolean] =

      session.receive() match
        case Channel.Frame.Raw(data) => receive(digest, data, last)
        case _                       => false

  // Sends a blob over `session` in chunks, each announced by the tool's own message for one,
  // which `announce` makes of the blob's digest, the chunk's offset and whether it is the
  // last, and followed by the chunk as a raw frame. A blob is to be sent whole before another
  // is begun on the same session by anyone else, which is the caller's to see to.
  def supply[message](session: Peer.Session[message], digest: Text, data: Data)
    ( announce: (Text, Int, Boolean) => message )
  :   Unit =

    chunks(data).each: (offset, chunk) =>
      session.send(announce(digest, offset, offset + chunk.length >= data.length), chunk)

  // How the gathering of blobs over a session ended: everything announced arrived, and the
  // message which ends the supply came; the bytes sent for a digest were not that digest's;
  // or the session gave something else, or closed.
  enum Gathered:
    case Complete
    case Corrupt(digest: Text)
    case Lost

  // Receives blobs from `session` into `assembly` until the message which ends their supply:
  // `announced` reads the digest and whether the chunk is the last from a tool's message
  // announcing one, and is `Unset` of any other message; `finished` says whether a message is
  // the one which ends the supply.
  def gather[message](session: Peer.Session[message], assembly: Assembly)
    ( announced: message => Optional[(Text, Boolean)] )
    ( finished: message => Boolean )
  :   Gathered =

    session.receive() match
      case Channel.Frame.Message(message) =>
        announced(message) match
          case (digest: Text, last: Boolean) =>
            if assembly.take(session, digest, last) == false then Gathered.Corrupt(digest)
            else gather(session, assembly)(announced)(finished)

          case _ =>
            if finished(message) then Gathered.Complete else Gathered.Lost

      case _ =>
        Gathered.Lost
