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

extension [value: Presentable as presentable](value: value)
  def exhibit: presentable.Form = presentable.exhibit(value)

// Each element beside the one at its position in `others`, or `Unset` where they have run out:
// what indexing `others` by each element's position gives, from one walk of both lists.
private[pyrocosm] def beside[element, other](elements: List[element], others: List[other])
:   List[(element, Optional[other])] =

  @tailrec
  def recur
    ( elements: List[element], others: List[other], done: List[(element, Optional[other])] )
  :   List[(element, Optional[other])] =

    elements match
      case element :: more => others match
        case other :: rest => recur(more, rest, (element, other) :: done)
        case _             => recur(more, Nil, (element, Unset) :: done)

      case _ =>
        done.reverse

  recur(elements, others, Nil)
