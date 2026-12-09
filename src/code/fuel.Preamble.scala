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

import codepages.utf8Codepage
import dysasymptotics.linearSize
import pyrocosm.{Block, Inline}

// The TEL preamble a fenced block may begin with, before a line holding `##` alone, when its
// info string marks it (` ```scala fuel `). Amok's schema, walked by hand (as flare reads its
// configuration), so that no derived codec is needed:
//
//   context term                  # top (the default), term or type: how the fragment is wrapped
//   id setup                      # a name other fragments may follow
//   follows setup                 # the fragments whose text precedes this one when it compiles
//   errors show                   # fail (the default): an error fails the compile;
//                                 # show: errors are expected and shown; ignore: not compiled
//   language java                 # how the fragment is highlighted: the fence's language
//                                 # unless said
//   highlight Mi..es  the caption # a range to mark, with its caption in the remaining atoms,
//   error     Lit..ond            # as `highlight`, `error`, `caution` or `param`
//     caption  or beneath it
//     line 3                      # the range sought on one line of the fragment (from 1)
//     occurrence 2                # and the nth time it occurs
//   frame                         # a frame of an animation: several in order, each compiled
//     code                        # on its own, with the code after `##` the last frame if
//         val x = 1               # there is any; `code` holds the frame's text, indented
//     label the *first* step      # beneath it (or on the line, for a one-liner), and must be
//     hold 2                      # there; the rest may be: a label (Markdown phrasing), the
//     at 12.5                     # seconds the frame holds when played, its time on the
//     language java               # page's clock, its own language, and marks of its own
//     highlight x  the variable
//     errors show                 # the frame is meant not to compile: each of its errors is
//                                 # a note on it, and a later fragment follows the last
//                                 # frame which is not so marked; `errors ignore`: the
//                                 # frame is not compiled, as one part-way through being
//                                 # written is not, and is highlighted alone; `errors none`:
//                                 # the frame compiles, and says so beneath its last line,
//                                 # `Compilation successful`
//   autoplay                      # play when shown; `loop` to start again at the end
//   restart                       # in a session, a fresh one begins at this fragment
//   typecheck                     # how far the compiler goes: `parse` (syntax alone),
//                                 # `typecheck` (the default when none is said) or `compile`
//                                 # (every phase, which is where capture checking reports)
//   feature experimental.captureChecking   # a language import, this fragment onward; under
//                                 # capture or separation checking every fragment is
//                                 # compiled through every phase, where they report
//   run                           # compile the fragment and run it: what it writes to the
//                                 # standard streams is shown beneath it, styled as it was;
//                                 # an animation is run as its last frame, and what that
//                                 # writes is shown when the last frame is
//   path config.json              # the fragment is the content of this file, named above it,
//                                 # and written where a `run` fragment's relative paths lead
//   substitute Lit..ond  ...      # a range (as a mark names one) shown as the text after it,
//     text  ...                   # or beneath as `text`, in italics; the code compiles whole
//   focus Mi..es                  # a mark which fades everything else in the block
//   alternative Bash              # a version of the code, under a tab: its `code`, or its
//     code                        # `frame`s, its `language`, marks and substitutes of its own;
//         export X=1              # the first is the fragment's own, which joins a session
//
// A fragment which says a mode is checked by fuel but never run by a checker which runs
// fragments, so `typecheck` on its own marks one which opens a socket or a browser; `run`
// implies `compile`, and cannot be said with `parse`.
object Preamble:
  // How far the compiler takes a fragment.
  enum Mode:
    case Parse, Typecheck, Compile

  case class Mark(style: Block.Note.Style, selection: Selection, caption: Optional[Text])

  // A range of the code shown as other text, after it compiled.
  case class Substitution(selection: Selection, text: Text)

  // A version of the code, by its label: its code or its frames, as a fence has, with marks
  // and substitutions of its own, in its own language where it says one.
  case class Alternative
    ( label:         Text,
      code:          Optional[Text],
      frames:        List[Frame]        = Nil,
      language:      Optional[Text]     = Unset,
      marks:         List[Mark]         = Nil,
      substitutions: List[Substitution] = Nil )

  // A frame of an animation: its code, absent when the `code` child is missing (which is a
  // problem, reported where the frame is), and what else is said of it. Its `id`, on its line
  // or beneath it, names the state the animation is in when the frame is shown, by which a
  // presentation's transcript says when it arrives. A frame which is `typed` is arrived at by
  // typing: the change from the frame before is made a keypress at a time, behind a cursor,
  // as an editor's user would make it, where it would otherwise be made by moving its tokens.
  // A frame which is `swept` takes the place of the frame before it at once, from left to
  // right, in a quarter of a second: for a frame which follows closely on the last.
  case class Frame
    ( code:          Optional[Text],
      label:         List[Inline]       = Nil,
      hold:          Optional[Double]   = Unset,
      at:            Optional[Double]   = Unset,
      language:      Optional[Text]     = Unset,
      marks:         List[Mark]         = Nil,
      substitutions: List[Substitution] = Nil,
      errors:        Errors             = Errors.Fail,
      id:            Optional[Text]     = Unset,
      typed:         Boolean            = false,
      swept:         Boolean            = false )

  // `None` is a frame's alone: it must compile, as one which says nothing must, and is
  // shown to have done so, by the words `Compilation successful` beneath its last line.
  enum Errors:
    case Fail, Show, Ignore, None

  val empty: Preamble = Preamble(Unset, Unset, Nil, Errors.Fail, Nil, Nil, false, false, Unset)

  // The fence's content as its preamble and its code: the preamble is everything before the
  // first line holding `##` alone, and `Unset` when there is no such line.
  def split(content: Text): (Optional[Text], Text) =
    val lines: List[Text] = content.cut(t"\n")
    val index: Optional[Ordinal] = lines.where(_ == t"##")

    index.lay((Unset, content)): (index: Ordinal) =>
      (lines.keep(index.n0).join(t"\n"), lines.skip(index.n0 + 1).join(t"\n"))

  // A preamble parsed from its text, or the TEL error if it is not TEL.
  // A label in it is phrased as `phrasing` says.
  def parse(text: Text, phrasing: Phrasing = Phrasing.markdown): Preamble | Tel.Error =
    recover:
      case error: Tel.Error => error

    . protect[Preamble | Tel.Error](of(text.read[Tel], phrasing))

  // A preamble's TEL error as a diagnostic at its place in the file: the preamble's text is
  // the excerpt, and its line is counted from `line`, where it begins in the file (from zero).
  def diagnostic(error: Tel.Error, path: Text, text: Text, line: Int): Block.Diagnostic =
    val raw: Block.Diagnostic = Block.Diagnostic.of(error, path, text)

    val location: Optional[Block.Location] =
      raw.location.let: (location: Block.Location) =>
        location.copy(line = location.line.let(_ + line))

    val excerpt: List[Block] = raw.excerpt.map:
      case code: Block.Code => code.copy(start = code.start.let(_ + line))
      case other            => other

    raw.copy(location = location, excerpt = excerpt)

  // A preamble read from a TEL node whose children are its keywords: the document above a
  // fence's `##`, or anything else which says what a fragment's preamble says — a slide's code.
  // A keyword the preamble does not know is left for the node's owner to read.
  def of(tel: Tel, phrasing: Phrasing = Phrasing.markdown): Preamble =
    locally:
      def atoms(keyword: Text): List[Text] =
        tel.fields(keyword).to[List].map(_.primaryAtom).filter(_ != t"")

      // The text of a node's first child by a keyword: its atoms, inline then the indented
      // source, joined, so that a one-liner serves as well as an indented block.
      def child(node: Tel, keyword: Text): Optional[Text] =
        node.fields(keyword).to[List].head.let(_.atomTexts.to[List].filter(_ != t"").join(t" "))

      def number(text: Optional[Text]): Optional[Double] =
        text.let: (text: Text) => safely(text.as[Double])

      // The marks beneath a node — the preamble's own, or a frame's — each with its caption
      // in its remaining atoms or a `caption` beneath it, and its selection read whole.
      def marks(node: Tel): List[Mark] =
        def of(keyword: Text, style: Block.Note.Style): List[Mark] =
          node.fields(keyword).to[List].bind[List[Mark], Mark, List[Mark]]: (mark: Tel) =>
            val texts: List[Text] = mark.atomTexts.to[List].filter(_ != t"")

            texts match
              case _ :: rest =>
                val inline: Optional[Text] = if rest.nil then Unset else rest.join(t" ")

                val beneath: Optional[Text] =
                  mark.fields(t"caption").to[List].head.let(_.atomTexts.to[List].join(t" "))

                List(Mark(style, Selection.read(mark), beneath.or(inline)))

              case _ =>
                Nil

        of(t"highlight", Block.Note.Style.Highlight) +
          of(t"error", Block.Note.Style.Erroneous) +
          of(t"caution", Block.Note.Style.Caution) +
          of(t"param", Block.Note.Style.Param) +
          of(t"focus", Block.Note.Style.Focus)

      // The substitutions beneath a node: each a selection, and its text in the remaining
      // atoms or a `text` beneath it.
      def substitutions(node: Tel): List[Substitution] =
        node.fields(t"substitute").to[List].bind: (sub: Tel) =>
          val texts: List[Text] = sub.atomTexts.to[List].filter(_ != t"")
          val beneath: Optional[Text] =
            sub.fields(t"text").to[List].head.let(_.atomTexts.to[List].join(t" "))

          texts match
            case _ :: rest =>
              val inline: Optional[Text] = if rest.nil then Unset else rest.join(t" ")
              List(Substitution(Selection.read(sub), beneath.or(inline).or(t"...")))

            case _ =>
              Nil

      def named(id: Text): Optional[Text] = if id.trim == t"" then Unset else id.trim

      // A frame's code is its `code` child's text; what else is said of it is beneath it, but
      // for its id, which may be on its line.
      def framesOf(parent: Tel): List[Frame] =
        parent.fields(t"frame").to[List].map: (node: Tel) =>
          Frame
            ( node.fields(t"code").to[List].head.let(_.atomTexts.to[List].join(t" ")),
              child(node, t"label").lay(Nil)(phrasing.inline(_, Linker.none)),
              number(child(node, t"hold")),
              number(child(node, t"at")),
              child(node, t"language"),
              marks(node),
              substitutions(node),
              child(node, t"errors").lay(Errors.Fail):
                case t"show"   => Errors.Show
                case t"ignore" => Errors.Ignore
                case t"none"   => Errors.None
                case _         => Errors.Fail,
              named(child(node, t"id").or(node.primaryAtom)),
              !node.fields(t"typed").to[List].nil,
              !node.fields(t"swept").to[List].nil )

      val frames: List[Frame] = framesOf(tel)

      // An alternative's label is on its line; its code, frames and the rest are beneath it.
      val alternatives: List[Alternative] =
        tel.fields(t"alternative").to[List].map: (node: Tel) =>
          Alternative
            ( node.atomTexts.to[List].filter(_ != t"").join(t" "),
              node.fields(t"code").to[List].head.let(_.atomTexts.to[List].join(t" ")),
              framesOf(node),
              child(node, t"language"),
              marks(node),
              substitutions(node) )

      def flag(keyword: Text): Boolean = !tel.fields(keyword).to[List].nil

      val mode: Optional[Mode] =
        if flag(t"parse") then Mode.Parse
        else if flag(t"compile") then Mode.Compile
        else if flag(t"typecheck") then Mode.Typecheck
        else Unset

      val errors: Errors = atoms(t"errors").head match
        case t"show"   => Errors.Show
        case t"ignore" => Errors.Ignore
        case _         => Errors.Fail

      Preamble
        ( atoms(t"context").head,
          atoms(t"id").head,
          atoms(t"follows"),
          errors,
          marks(tel),
          frames,
          flag(t"autoplay"),
          flag(t"loop"),
          atoms(t"language").head,
          mode,
          flag(t"restart"),
          atoms(t"feature"),
          flag(t"run"),
          atoms(t"path").head,
          substitutions(tel),
          alternatives,
          flag(t"typed"),
          flag(t"swept") )

case class Preamble
  ( context:  Optional[Text],
    id:       Optional[Text],
    follows:  List[Text],
    errors:   Preamble.Errors,
    marks:    List[Preamble.Mark],
    frames:   List[Preamble.Frame] = Nil,
    autoplay: Boolean              = false,
    loop:     Boolean              = false,
    language: Optional[Text]       = Unset,
    mode:     Optional[Preamble.Mode] = Unset,
    restart:  Boolean              = false,
    features: List[Text]           = Nil,
    run:      Boolean              = false,
    path:     Optional[Text]       = Unset,
    substitutions: List[Preamble.Substitution] = Nil,
    alternatives:  List[Preamble.Alternative]  = Nil,
    typed:         Boolean                     = false,
    swept:         Boolean                     = false ):

  def scalaContext: Optional[harlequin.Scala.Context] = context match
    case t"term" => harlequin.Scala.Context.Term
    case t"type" => harlequin.Scala.Context.Type
    case _       => Unset
