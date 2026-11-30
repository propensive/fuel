                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                ╭────────╮                   ╭───╮                                ┃
┃                                │   ╭────╯                   │   │                                ┃
┃                                │   │                        │   │                                ┃
┃                                │   ╰──╮╭───╮ ╭───╮╭────────╮│   │                                ┃
┃                                │   ╭──╯│   │ │   ││   ╭─╮  ││   │                                ┃
┃                                │   │   │   │ │   ││   ╰─╯  ││   │                                ┃
┃                                │   │   │   │ │   ││   ╭────╯│   │                                ┃
┃                                │   │   │   ╰─╯   ││   ╰────╮│   │                                ┃
┃                                ╰───╯   ╰────╌╰───╯╰────────╯╰───╯                                ┃
┃                                                                                                  ┃
┃    Fuel, version 0.6.0.                                                                          ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://propensive.dev/fuel/                                                              ┃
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
package fuel

import soundness.*

import dysasymptotics.linearSize

object Frames:
  // A message of the compiler's without the objects fuel wraps fragments in, which it names
  // `fuel_<scope>_<n>`: what a fragment defines is known to its reader by its own name, so
  // `<empty>.fuel_doc_talk_md_5.lute.type` is `lute.type`.
  def unscoped(message: Text): Text =
    message.sub(r"(<empty>\.)?fuel_[A-Za-z0-9_]+_[0-9]+\.", t"")

  // What a frame shows of an error: the paragraph of the compiler's message which says what
  // is wrong, on one line. That is the library's own message where the compiler quotes one
  // (it begins with a bolt code), and otherwise the message's opening lines, before the
  // compiler turns to what it tried and what might be imported.
  def caption(message: Text): Text =
    val lines: List[Text] = unscoped(message).trim.cut(t"\n").map(_.trim)

    val own: Optional[Ordinal] = lines.where(_.starts(t"[↯/"))
    val from: List[Text] = own.lay(lines) { (index: Ordinal) => lines.skip(index.n0) }
    val end: Optional[Ordinal] = from.where { (line: Text) => line == t"" || line.ends(t":") }
    val paragraph: List[Text] = end.lay(from) { (index: Ordinal) => from.keep(index.n0) }

    if paragraph.nil then from.head.or(t"") else paragraph.join(t" ")
