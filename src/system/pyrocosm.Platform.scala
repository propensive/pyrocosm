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

// The machine and the JVM this process runs on, as every tool asks of them: which operating
// system and processor, for the executable to fetch or the target to build for; and the
// processors, the heap, the load, the name and the process, for a dashboard, a scheduler or a
// record of where something ran.
object Platform:
  enum Os:
    case Linux, Macos, Windows

  enum Arch:
    case X64, Arm64

  // The platform the JVM names with its `os.name` and `os.arch`, each as the families the
  // tools tell apart, or nothing for one which is none of them.
  def of(os: Text, arch: Text): Platform =
    val system: Text = os.lower
    val processor: Text = arch.lower

    val family: Optional[Os] =
      if system.contains(t"mac") || system.contains(t"darwin") then Os.Macos
      else if system.contains(t"win") then Os.Windows
      else if system.contains(t"linux") then Os.Linux
      else Unset

    val architecture: Optional[Arch] =
      if processor == t"x86_64" || processor == t"amd64" then Arch.X64
      else if processor == t"aarch64" || processor == t"arm64" then Arch.Arm64
      else Unset

    Platform(family, architecture)

  // The platform of the running JVM.
  def host: Platform =
    of(property(t"os.name").or(t""), property(t"os.arch").or(t""))

  // A property of the JVM's, `java.version` say; nothing if it has none of the name.
  def property(name: Text): Optional[Text] =
    import systems.javaBaseSystem
    summon[System](name)

  // Those which follow are the JVM's own, each asked here and nowhere else: Soundness has no
  // way to ask for the number of processors, the heap's limit or what is allocated of it, the
  // load average, the number of threads or this machine's hostname
  // (propensive/soundness#2952).

  // The processors the JVM may use.
  def cores: Int = java.lang.Runtime.getRuntime.nn.availableProcessors

  // The most the heap may grow to, which `-Xmx` sets.
  def heapLimit: Memory = Memory(java.lang.Runtime.getRuntime.nn.maxMemory)

  // The heap as it is now: what is in use, what the JVM has taken from the machine for it, and
  // the most it may take.
  case class Heap(used: Memory, allocated: Memory, limit: Memory)

  def heap: Heap =
    val runtime: java.lang.Runtime = java.lang.Runtime.getRuntime.nn

    Heap
      ( Memory(runtime.totalMemory - runtime.freeMemory),
        Memory(runtime.totalMemory),
        Memory(runtime.maxMemory) )

  // An estimate of the threads alive in this thread's group and the groups beneath it.
  def threads: Int = java.lang.Thread.activeCount

  // The one-minute load average, or nothing where the platform keeps none: the JVM answers a
  // negative number then, as it always does on Windows.
  def loadAverage: Optional[Double] =
    val bean: java.lang.management.OperatingSystemMXBean =
      java.lang.management.ManagementFactory.getOperatingSystemMXBean.nn

    val value: Double = bean.getSystemLoadAverage
    if value < 0.0 then Unset else value

  // The name the machine gives itself, or `localhost` where it cannot be found.
  def hostname: Text =
    try java.net.InetAddress.getLocalHost.nn.getHostName.nn.tt
    catch case _: Exception => t"localhost"

  // This process's id, which guillotine knows.
  def pid: Long = Process().pid.value

// An operating system and a processor, each one of the families the tools tell apart, or
// nothing for one which is not. A tool which names platforms in a vocabulary of its own (a
// Rust target, a Go one, a release's asset) matches on the two; `label` is Pyrocosm's own, as
// a release names its executables.
case class Platform(os: Optional[Platform.Os], arch: Optional[Platform.Arch]):
  // `linux-x64`, `linux-arm64`, `macos-x64`, `macos-arm64`, `windows-x64` or `windows-arm64`;
  // nothing if either part is unknown.
  def label: Optional[Text] =
    val system: Optional[Text] = os.let:
      case Platform.Os.Linux   => t"linux"
      case Platform.Os.Macos   => t"macos"
      case Platform.Os.Windows => t"windows"

    val architecture: Optional[Text] = arch.let:
      case Platform.Arch.X64   => t"x64"
      case Platform.Arch.Arm64 => t"arm64"

    system.let { (system: Text) => architecture.let { (arch: Text) => t"$system-$arch" } }
