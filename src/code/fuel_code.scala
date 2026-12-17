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

// Excluded from the umbrella: `Language` and `Token`, which are Pyrocosm's here (the model's own,
// which `Block.Code` carries), not cosmopolite's and harlequin's.
import soundness.{Language as _, *}

import dysasymptotics.linearSize
import pyrocosm.{Block, Digests, Filing, Inline, Language, Token, Tone}

object Embedding:
  // A Scala fence, highlighted by the checker — typechecked, in a compile with a classpath —
  // with the preamble a ` ```scala fuel ` fence carries honoured: its context, its marks, the
  // fragments it follows (whose text precedes it in the compile), what its errors mean, how
  // far the compiler takes it, and its language when it is not Scala's (a ` ```java fuel `
  // fence comes here for its preamble, and is highlighted, not compiled). One instance per
  // document: the fragments seen so far are what `follows` names, and `problems` is what the
  // compile reports — a diagnostic each, at its place in the file.
  //
  // In a *session*, every fragment follows the ones before it, as a REPL's do: each is
  // compiled once, as an object of its own, and a later one's object imports the objects of
  // those which joined before it (the document's fixture first), whose names the warm
  // session's symbol table retains; so a bare expression is a statement, a definition is in
  // scope from then on, and a fragment costs its own size rather than the whole document's.
  // `restart` begins again. An object opens at column zero, so a diagnostic's column is the
  // fragment's own and only its line shifts.
  //
  // With a `cache`, each fence's output is kept by a key of its inputs — `base`, which stands
  // for everything the whole compile depends on and this document's path, with the fence's own
  // info string and content and, in a session, the key of the fence before it (the fixture's
  // first), or outside one, the text of the fragments it follows — and a fence whose key is
  // kept is not compiled: its output is shifted to the fence's line, and what it left to the
  // session is taken from what was kept, its unit being entered into the warm session only if
  // a later fence must be compiled after it.
  final class ScalaCode
    ( checker: Checker,
      path:    Text,
      session: Boolean                = false,
      fixture: Optional[(Text, Text)] = Unset,
      linker:  Linker                 = Linker.none,
      cache:   Optional[FragmentCache] = Unset,
      base:    Text                   = t"",
      section: Optional[Text]         = Unset,
      runner:  Optional[Running]      = Unset,
      phrasing: Phrasing              = Phrasing.markdown )
  extends Embedding:

    // A fragment's lines as the model's, each typed token linked to what it names.
    private def linked(source: SourceCode): List[Block.Line] = Linker.lines(linker, source)

    // What a fragment left to the session: its object, with the names it defines (so that a
    // later definition of the same name excludes it from the import) and its own top-level
    // imports, which an import of the object does not carry; or, when it failed, its imports
    // alone. A fragment's imports are replayed at file scope before every later object, where
    // the objects' members, imported inside it, outrank them.
    private enum Joined:
      case Object(name: Text, defined: List[Text], imports: List[Text])
      case Imports(lines: List[Text])

    private var fragments: List[(Text, Text)] = Nil
    private var history: List[Joined] = Nil

    // Where a fence with a `path` writes its content: a directory of this document's own, made
    // as the first file is written into it, which a `run` fragment's relative paths resolve
    // against, through the `WorkingDirectory` its unit is given.
    private lazy val samples: Text =
      import temporaryDirectories.javaBaseTemporaryDirectory
      import strategies.throwUnsafely

      val id: Uuid = Uuid()(using capricious.Random.secure)
      (temporaryDirectory[Path on Linux] / t"fuel-samples-${id.show}").encode

    private var sampled: Boolean = false

    // The content written at its path, within the samples: a path which leads out of them (or
    // nowhere) is a problem at the fence.
    private def sample(relative: Text, content: Text, line: Int): Unit =
      val segments: List[Text] = relative.cut(t"/")
      val escapes: Boolean = relative.starts(t"/") || segments.exists { s => s == t".." || s == t"" }

      if escapes then
        val message: Text = t"A `path` is a file within the document's own directory, as `data/config.json`; `$relative` is not."
        report(Block.Location(path, line), message, bolt(FuelBolts.sample, 1))
      else
        val written: Boolean =
          safely(t"$samples/$relative".as[Path on Linux]).lay(false)(Filing.replace(_, content))

        if written then sampled = true
        else
          val message: Text = t"The file `$relative` could not be written."
          report(Block.Location(path, line), message, bolt(FuelBolts.sample, 2))

    // The given a `run` fragment resolves a relative path against, once a sample has been
    // written: written in full, since a fragment's own imports are its own to say.
    private def workingDirectory(preamble: Preamble): Text =
      if !sampled || !preamble.run then t"" else
        t"given ambience.WorkingDirectory = new ambience.WorkingDirectory { " +
          t"def directory(): anticipation.Text = anticipation.Text(\"$samples\") }\n"

    private var features: List[Text] = Nil

    // The features said so far, as the language imports which turn them on.
    private def languageImports: Text =
      features.map { (feature: Text) => t"import scala.language.$feature\n" }.join(t"")

    // Whether a feature is on whose checking is a phase after the typer, as capture checking
    // and separation checking are: a fragment the typer accepts may still be rejected, and
    // would then fail to join the session without a word, so it is compiled through every
    // phase, whether or not its preamble says `compile`.
    private def checkedLater: Boolean =
      features.has(t"experimental.captureChecking") ||
        features.has(t"experimental.separationChecking")
    private var prepared: Boolean = false
    private var count: Int = 0
    private var problems0: List[Block] = Nil

    // The units of kept fragments not yet entered into the session, newest first, and the key
    // of the last fence in a session's chain.
    private var pending: List[(Text, Text)] = Nil
    private var chain: Text = Digests.of(base, t"fixture", fixture.let(_(1)).or(t""))

    // The kept fragments' units, entered before a fence is compiled after them.
    private def flush(): Unit =
      pending.reverse.each: (name: Text, unit: Text) => checker.enter(name, unit)
      pending = Nil

    // What a fragment left to the session, as `history` grew from `before`: whether it joined
    // it as an object, with the names it defines, and the imports it left.
    private def left(before: List[Joined]): (Boolean, List[Text], List[Text]) =
      val none: List[Text] = Nil
      val grew: Boolean = history.size == before.size + 1

      history match
        case Joined.Object(_, defined, imports) :: _ if grew => (true, defined, imports)
        case Joined.Imports(lines) :: _ if grew              => (false, none, lines)
        case _                                               => (false, none, none)

    // A kept fragment's effect on the session, as if it had been compiled: its object, whose
    // unit is entered when a later fence is compiled, or its imports.
    private def rejoin(fragment: Fragment, unit: Text => Text, index: Int): Unit =
      if session then
        if fragment.joined then
          history = Joined.Object(objectName(index), fragment.defined, fragment.imports) :: history
          val entry: (Text, Text) = (t"${objectName(index)}.scala", unit(fragment.follow))
          if checker.compiles then pending = entry :: pending
        else if !fragment.imports.nil then
          history = Joined.Imports(fragment.imports) :: history

    def problems: List[Block] = problems0.reverse

    private def fragment(name: Text): Text =
      fragments.seek(_(0) == name).lay(t""): (entry: (Text, Text)) => entry(1)

    private def report(location: Block.Location, text: Text, code: fulminate.Bolt): Unit =
      val paragraphs: List[Block] = List(Block.paragraph(text))
      problems0 = Block.Diagnostic(Tone.Failure, location, paragraphs, code = code) :: problems0

    // The code of a fence's problem, `↯/f.25.<error>.<variant>`: of the sample file it writes
    // (`FuelBolts.sample`), of the fixture compiled before it (`fixture`), of a frame of its
    // animation (`frame`), of its run (`run`), or of the fragment itself (`fragment`).
    private def bolt(error: Int, variant: Int): fulminate.Bolt =
      FuelBolts(FuelBolts.core, error, variant)

    // A message of the compiler's, without the code Proscala begins it with under
    // `-Zbolt-codes`, and the code `base`, carrying that code where it has one.
    private def compiled(message: Text, base: fulminate.Bolt): (Text, fulminate.Bolt) =
      val (code, length) = fulminate.Bolt.prefix(message)
      (Frames.unscoped(message.skip(length)), base.carrying(code))

    // What is compiled around a fragment: the text before it, whose length shifts every
    // diagnostic and whose lines are dropped from the rendering; the text after it; and the
    // context harlequin wraps it in, when the framing does not do so itself.
    private case class Framing
      ( head: Text, foot: Text, wrapper: Int, context: Optional[harlequin.Scala.Context] ):

      def shift: Int = head.length + wrapper
      def unit(code: Text): Text = head + code + foot

      // The fragment's own lines, out of the unit's: all of them when nothing framed it (the
      // tokenized path, or harlequin having dropped its wrapper), else those after the head.
      def own(all: List[Block.Line], count: Int): List[Block.Line] =
        if all.size == count then all
        else if foot == t"" then all.skip(all.size - count)
        else all.skip(head.cut(t"\n").size - 1).keep(count)

    // A fragment's object name, unique across the whole corpus: one session is shared by every
    // document, so a name that reset per document would redefine an earlier document's object
    // and leave a stale symbol behind. The document's section and its path, reduced to word
    // characters, scope it: two documents of the same name in different sections are apart.
    private val scope: Text =
      val qualified: Text = section.lay(path) { (section: Text) => t"$section/$path" }
      qualified.sub(r"[^A-Za-z0-9]", t"_")

    private def objectName(index: Int): Text = t"fuel_${scope}_${index.show}"

    // The names a fragment defines at its top level, by their declarations, so that a later
    // fragment defining one of them again hides the earlier from its import — as a REPL
    // lets a name be redefined — rather than leaving the two ambiguous.
    private def defined(code: Text): List[Text] = Embedding.definitions(code).map(_(0))

    // The top-level imports of a fragment, which its object would not carry.
    private def imported(code: Text): List[Text] = code.cut(t"\n").filter(_.starts(t"import "))

    // The imports of what has joined the session so far, as those to replay at file scope
    // (every fragment's own, oldest first so an `import soundness.*` precedes what depends on
    // it) and those inside the object (one per joined object, importing its members and
    // givens, less any name a later object defines again).
    private def replayed: (List[Text], List[Text]) =
      val ordered: List[Joined] = history.reverse   // oldest fragment first

      val fileScope: List[Text] = ordered.bind:
        case Joined.Object(_, _, imports) => imports
        case Joined.Imports(lines)        => lines

      val objects: List[(Text, List[Text])] =
        ordered.bind:
          case Joined.Object(name, defined, _) => List((name, defined))
          case _                               => Nil

      val inner: List[Text] =
        objects.indexed.map: (entry: (Text, List[Text]), index: Ordinal) =>
          val later: List[Text] = objects.skip(index.n0 + 1).bind(_(1))
          val hidden: List[Text] = entry(1).filter(later.has(_)).map: (name: Text) => t"$name as _"
          val selectors: Text = (hidden + List(t"*", t"given")).join(t", ")
          t"import ${entry(0)}.{$selectors}"

      (fileScope, inner)

    // A session's framing: the language imports, this fragment's object with the session's
    // imports inside it, then the fragment, wrapped as a term or a type when its context says,
    // and the closing brace; outside a session, the fragments it follows, with harlequin's own
    // wrapping.
    private def framing
      ( preamble: Preamble, context: Optional[harlequin.Scala.Context], wrapper: Int )
    :   Framing =

      if !session then
        // Outside a session harlequin wraps a fragment which has a context, and a language
        // import may only be at the top of a file, so the features are turned on only where
        // nothing is wrapped.
        val language: Text = if context.absent then languageImports else t""
        val followed: Text = preamble.follows.map(fragment(_)).join(t"", t"\n", t"\n")
        Framing(language + followed, t"", wrapper, context)
      else
        val (fileScope, inner) = replayed
        enclosed(preamble, context, fileScope, inner)

    // A fragment as the session compiles it: an object of its name holding the imports in scope
    // (the file's, then the session's), what it follows, and the fragment, as a value or a type
    // where its context says so — which is also how a fragment is compiled to be run.
    private def enclosed
      ( preamble:  Preamble,
        context:   Optional[harlequin.Scala.Context],
        fileScope: List[Text],
        inner:     List[Text] )
    :   Framing =

      val followed: List[Text] = preamble.follows.map(fragment(_))
      // Each `feature` said so far is a language import at the top of the unit, where alone
      // one is allowed, before the imports of the session.
      val scope: Text = fileScope.map { (line: Text) => t"$line\n" }.join(t"")
      val imports: Text = languageImports + scope + workingDirectory(preamble)
      val opening: Text = t"object ${objectName(count)} {\n"
      val body: Text = (inner + followed).map { (text: Text) => t"$text\n" }.join(t"")

      val (open, close) = context match
        case harlequin.Scala.Context.Term => (t"val x${count.show} = {\n", t"\n}")
        case harlequin.Scala.Context.Type => (t"type X${count.show} =\n", t"")
        case _                            => (t"", t"")

      Framing(imports + opening + body + open, close + t"\n}", 0, Unset)

    // The fixture, compiled before the document's first fragment: it opens the session when it
    // compiles, and is a problem at its own place, and left out, when it does not.
    private def prepare(): Unit =
      if session && !prepared then
        prepared = true

        fixture.let: (entry: (Text, Text)) =>
          val (fixturePath, text) = entry
          val framed: Framing = Framing(t"object ${objectName(0)} {\n", t"\n}", 0, Unset)
          val kept: Optional[Fragment] = cache.let(_.fragment(chain))

          kept.let: (fragment: Fragment) =>
            rejoin(fragment.copy(follow = text), framed.unit, 0)
            problems0 = fragment.problems.reverse + problems0

          if kept.absent then
            val before: List[Block] = problems0
            compileFixture(fixturePath, text, framed)
            val (joined, defined, imports) = left(Nil)
            val raised: List[Block] = problems0.keep(problems0.size - before.size).reverse

            val fragment: Fragment =
              Fragment(Nil, raised, joined, defined, imports, text, 0)

            cache.let(_.fragment(chain, fragment))

    private def compileFixture(fixturePath: Text, text: Text, framed: Framing): Unit =
      highlight(t"scala", text, framed, Preamble.Mode.Typecheck, checker.compiles) match
        case source: SourceCode =>
          val errors: List[harlequin.Diagnostic] =
            source.diagnostics.filter(_.importance == harlequin.Diagnostic.Importance.Error)

          if errors.nil && checker.enter(t"${objectName(0)}.scala", framed.unit(text))
          then history = List(Joined.Object(objectName(0), defined(text), imported(text)))
          else if errors.nil then
            val message: Text = t"The fixture could not be entered into the session."
            report(Block.Location(fixturePath), message, bolt(FuelBolts.fixture, 1))
          else
            errors.each: (diagnostic: harlequin.Diagnostic) =>
              val from: Int = (diagnostic.span.offset.let(_.n0).or(0) - framed.shift).max(0)
              val note: Block.Note = Notes.of(text, from, from, Block.Note.Style.Erroneous)
              val location = Block.Location(fixturePath, note.line + 1, note.start + 1)
              val (message, code) = compiled(diagnostic.message, bolt(FuelBolts.fixture, 2))
              report(location, message, code)

        case error: Throwable =>
          val message: Text = t"The fixture could not be compiled: ${error.toString.tt}"
          report(Block.Location(fixturePath), message, bolt(FuelBolts.fixture, 3))

        case _ =>
          ()

    // A fragment joins the session when it compiled as its preamble asked, at full depth, and
    // stands alone; one which failed leaves only its imports, so the names they bring stay in
    // scope for what follows, as a checker which runs fragments does.
    private def join
      ( code: Text, framing: Framing, failed: Boolean, preamble: Preamble, mode: Preamble.Mode )
    :   Unit =

      val joinable: Boolean =
        session && mode != Preamble.Mode.Parse && preamble.errors == Preamble.Errors.Fail &&
          preamble.scalaContext.absent

      if joinable then
        def entered: Boolean = checker.enter(t"${objectName(count)}.scala", framing.unit(code))

        if !failed && (!checker.compiles || entered)
        then history = Joined.Object(objectName(count), defined(code), imported(code)) :: history
        else
          val imports: List[Text] = code.cut(t"\n").filter(_.trim.starts(t"import "))

          if !imports.nil then history = Joined.Imports(imports) :: history

    // The lines of a fragment marked as not compiling, which are compiled alone, each in its
    // place, and must fail.
    // A line is marked, in any case, by a comment which says it does not compile.
    private def negative(line: Text): Boolean =
      val comment = r"//\s*(does\s+not|doesn't|will\s+not|won't|cannot|can't)\s+compile\b"
      comment.seek(line.lower).present

    private def negatives(code: Text): List[Int] =
      val marked: List[(Text, Ordinal)] = code.cut(t"\n").indexed.filter:
        (line: Text, index: Ordinal) => negative(line)

      marked.map(_(1).n0)

    // The code with the marked lines blanked — their numbering kept — but for `except`.
    private def blank(code: Text, marked: List[Int], except: Optional[Int]): Text =
      code.cut(t"\n").indexed.map: (line: Text, index: Ordinal) =>
        if marked.has(index.n0) && !except.let(_ == index.n0).or(false) then t"" else line

      . join(t"\n")

    def embed(info: List[Text], content: Text, fence: Int): Optional[List[Block]] =
      if info.head != t"scala" && !info.has(t"fuel") then Unset else
        prepare()
        val before: List[Block] = problems0

        val (header, code0) =
          if info.has(t"fuel") then Preamble.split(content) else (Unset, content)

        val code: Text = trimmed(code0)
        count += 1
        linker.learn(imported(code))

        // The file's line, counted from one, on which the code begins: after the fence and
        // the preamble with its `##`.
        val preambleLines: Int = header.lay(0): (text: Text) => text.cut(t"\n").size + 1
        val start: Int = fence + 2 + preambleLines

        // A preamble that is not TEL is reported at its place, and the fence read as if it
        // had none.
        val preamble: Preamble = header.lay(Preamble.empty): (text: Text) =>
          Preamble.parse(text, phrasing) match
            case preamble: Preamble => preamble

            case error: Tel.Error =>
              problems0 = Preamble.diagnostic(error, path, text, fence + 1) :: problems0
              Preamble.empty

        embedded(info, header, preamble, code, content, fence, start, before)

    // A fragment whose preamble is read already — a slide's code, whose preamble is the
    // slide's own TEL — compiled as a fence with that preamble would be, at `line`.
    def embedWith(info: List[Text], preamble: Preamble, code: Text, line: Int): List[Block] =
      prepare()
      val before: List[Block] = problems0
      val trimmedCode: Text = trimmed(code)
      count += 1
      linker.learn(imported(trimmedCode))
      embedded(info, Unset, preamble, trimmedCode, code, line, line, before)

    // A fragment, its preamble read: `header` is the preamble's text, when it was a fence's,
    // which places a frame without code at its line; `content` is what the fence held, which
    // keys what is kept of it; `start` is the line its code begins on; and `before` the
    // problems before it, from which what it raises is told.
    private def embedded
      ( info:     List[Text],
        header:   Optional[Text],
        preamble: Preamble,
        code:     Text,
        content:  Text,
        fence:    Int,
        start:    Int,
        before:   List[Block] )
    :   List[Block] =

      if preamble.restart then history = Nil
      features = features + preamble.features.filter: (feature: Text) => !features.has(feature)

      val id: Text = preamble.id.or(t"fragment-${count.show}")
      val context: Optional[harlequin.Scala.Context] = preamble.scalaContext
      val language: Text = preamble.language.or(info.head.or(t"scala"))
      // A fragment to be run is compiled through every phase, since it is run from what that
      // emits, and so is one checked under a feature whose checking follows the typer; one
      // only parsed cannot be.
      val mode: Preamble.Mode =
        if preamble.mode == Preamble.Mode.Parse then Preamble.Mode.Parse
        else if preamble.run || checkedLater then Preamble.Mode.Compile
        else preamble.mode.or(Preamble.Mode.Typecheck)

      val wrapper: Int = context match
        case harlequin.Scala.Context.Term => 10  // `val x = {\n`
        case harlequin.Scala.Context.Type => 9   // `type X =\n`
        case _                            => 0

      val checked: Boolean = checker.compiles && preamble.errors != Preamble.Errors.Ignore
      val framed: Framing = framing(preamble, context, wrapper)

      // The preamble's frames which have code: one without its `code` child is a problem
      // at its line in the file — the line of the preamble's nth `frame`, which begins on the
      // file's line `fence + 2` — and is dropped.
      val positioned: Optional[Tel] = header.let: (text: Text) =>
        import codepages.utf8Codepage
        import parsing.trackPositions
        safely(text.read[Tel])

      val described: List[Preamble.Frame] =
        preamble.frames.indexed.bind: (frame: Preamble.Frame, index: Ordinal) =>
          if frame.code.present then List(frame) else
            val line: Int =
              positioned.lay(1)(Compounds.line(_, List(t"frame", index.n0.show)))

            val location = Block.Location(path, fence + 1 + line)
            val message: Text = t"Frame ${(index.n0 + 1).show} has no `code`."
            report(location, message, bolt(FuelBolts.frame, 1))
            Nil

      // An animated fence: its frames, then the code after `##` as the last if there is any.
      val frames: List[Preamble.Frame] =
        if preamble.frames.nil then Nil
        else if code.trim == t"" then described
        else described + List(Preamble.Frame(code))

      // A fragment is run when its preamble asks and it can be: one only parsed, or a type,
      // cannot, which is a problem at the preamble's `run` line. An animation is run as its
      // last frame.
      val runnable: Boolean = preamble.run && {
        val line: Int = header.lay(fence + 1): (text: Text) =>
          fence + 2 + text.cut(t"\n").indexed.seek(_(0).trim == t"run").let(_(1).n0).or(0)

        val reason: Optional[(Text, Int)] =
          if mode == Preamble.Mode.Parse
          then (t"A fragment which is only parsed cannot be run.", 1)
          else if context == harlequin.Scala.Context.Type then (t"A type cannot be run.", 2)
          else Unset

        reason.let: (text: Text, variant: Int) =>
          report(Block.Location(path, line), text, bolt(FuelBolts.run, variant))

        reason.absent
      }

      // The frames of an alternative which have code, as `described` has the fence's own.
      def withCode(frames: List[Preamble.Frame], label: Text): List[Preamble.Frame] =
        frames.indexed.bind: (frame: Preamble.Frame, index: Ordinal) =>
          if frame.code.present then List(frame) else
            val message: Text = t"Frame ${(index.n0 + 1).show} of `$label` has no `code`."
            report(Block.Location(path, fence + 1), message, bolt(FuelBolts.frame, 2))
            Nil

      // One version of the fragment: animated when it has frames, compiled when Scala, else
      // highlighted; it joins the session, and is run, only as the fence's own.
      def version
        ( language:      Text,
          code:          Text,
          frames:        List[Preamble.Frame],
          marks:         List[Preamble.Mark],
          substitutions: List[Preamble.Substitution],
          joining:       Boolean,
          run:           Boolean,
          id:            Text )
      :   List[Block] =

        val versioned: Preamble = preamble.copy(marks = marks, substitutions = substitutions)

        if !frames.nil
        then animated(frames, versioned, language, framed, mode, checked, id, start, joining, run)
        else if language == t"scala"
        then embedPlain(code, versioned, framed, mode, checked, id, start, run, joining)
        else
          val bare: Framing = Framing(t"", t"", 0, Unset)

          val shown: List[Block.Line] = highlight(language, code, bare, mode, false) match
            case source: SourceCode => linked(source)
            case _                  => lines(code)

          val replaced: List[Block.Line] = Substitutions(shown, code, substitutions)
          List(Block.Code(Language(language), replaced, notes(code, marks), start, Unset, id))

      def compile(): List[Block] =
        preamble.path.let { (relative: Text) => sample(relative, code, fence + 1) }

        val own: List[Block] =
          if preamble.alternatives.nil
          then version(language, code, frames, preamble.marks, preamble.substitutions, true, runnable, id)
          else
            if code.trim != t"" then
              val message: Text =
                t"With `alternative`s, every version of the code is in one; the code after `##` is not shown."

              report(Block.Location(path, fence + 1), message, bolt(FuelBolts.fragment, 1))

            def of(alternative: Preamble.Alternative, joining: Boolean, run: Boolean, id: Text)
            :   List[Block] =

              version
                ( alternative.language.or(language),
                  alternative.code.or(t""),
                  withCode(alternative.frames, alternative.label),
                  preamble.marks + alternative.marks,
                  preamble.substitutions + alternative.substitutions,
                  joining,
                  run,
                  id )

            val all: List[Preamble.Alternative] = preamble.alternatives

            // The others are compiled before the fence's own, which joins the session: each is
            // compiled as the object the fence's own is entered as, so one compiled after the
            // join would displace it, and every later fence would find a stale object.
            val others: List[(Preamble.Alternative, List[Block])] =
              all.indexed.skip(1).map: (alternative: Preamble.Alternative, index: Ordinal) =>
                (alternative, of(alternative, false, false, t"$id-${(index.n0 + 1).show}"))

            val own: List[(Preamble.Alternative, List[Block])] =
              all.keep(1).map: (alternative: Preamble.Alternative) =>
                (alternative, of(alternative, true, runnable, id))

            val versions: List[(Preamble.Alternative, List[Block])] = own + others

            val alternatives: List[Block.Alternative] =
              versions.bind: (alternative: Preamble.Alternative, blocks: List[Block]) =>
                blocks.head match
                  case code: Block.Code =>
                    val label: List[Inline] = phrasing.inline(alternative.label, linker)

                    List:
                      Block.Alternative
                        ( label, code.language, code.lines, code.notes, code.animation )

                  case _ =>
                    Nil

            versions.head.lay(List[Block]())(_(1)) match
              case (code: Block.Code) :: rest => code.copy(alternatives = alternatives) :: rest
              case other                      => other

        own match
          case (code: Block.Code) :: rest if preamble.path.present => code.copy(path = preamble.path) :: rest
          case other                                               => other

      // The fence's key: in a session, chained from the fence before it; outside one, with
      // the text of what it follows. Its line is not part of it, since its output moves.
      val key: Text =
        val own: Text = info.join(t" ")

        if session then Digests.of(chain, own, content)
        else Digests.of(base, own, content, preamble.follows.map(fragment(_)).join(t"\u0000"))

      if session then chain = key

      cache.let(_.fragment(key)) match
        case kept: Fragment =>
          val delta: Int = fence - kept.line
          problems0 = Relocation.shift(kept.problems, path, delta).reverse + before
          fragments = (id, kept.follow) :: fragments
          rejoin(kept, framed.unit, count)
          Relocation.shift(kept.blocks, path, delta)

        case _ =>
          flush()
          val history0: List[Joined] = history
          val blocks: List[Block] = compile()
          val (joined, defined, imports) = left(history0)
          val raised: List[Block] = problems0.keep(problems0.size - before.size).reverse
          val follow: Text = fragment(id)
          val record = Fragment(blocks, raised, joined, defined, imports, follow, fence)
          cache.let(_.fragment(key, record))
          blocks

    // One fragment highlighted in a language: Scala through the checker (in its framing, as
    // far as its mode asks, when checking), Java through harlequin alone, another language
    // not at all; or the failure, which is shown plain with a diagnostic.
    private def highlight
      ( language: Text,
        code:     Text,
        framing:  Framing,
        mode:     Preamble.Mode,
        checked:  Boolean )
    :   Optional[SourceCode | Throwable] =

      language match
        case t"scala" =>
          caught:
            if checked then checker.check(framing.unit(code), mode, framing.context)
            else Checker.tokenized.check(code, mode, framing.context)

        case t"java" =>
          caught(harlequin.Java.highlight(code))

        case _ =>
          Unset

    // The notes for the marks which find their range in a fragment's text; a mark which does
    // not is nothing.
    private def notes(code: Text, marks: List[Preamble.Mark]): List[Block.Note] =
      marks.bind[List[Block.Note], Block.Note, List[Block.Note]]:
        (mark: Preamble.Mark) =>
          mark.selection.findIn(code).lay(Nil: List[Block.Note]): (range: (Int, Int)) =>
            val caption: List[Inline] = mark.caption.lay(Nil: List[Inline])(Inline.text(_))
            List(Notes.of(code, range(0), range(1), mark.style, caption))

    // Each frame highlighted (and compiled, when checking and Scala) on its own, in its own
    // language or the block's, then aligned into one animation with what the preamble says
    // of each slide: its label, hold, time, language when it differs from the block's, and
    // notes — the preamble's marks, which apply in every frame they match, and the frame's
    // own. The block's lines and notes are the first frame's. A frame that does not compile
    // is a problem naming it, at the fragment's place; the fragment a later one may follow,
    // and which joins a session, is the last Scala frame's code.
    private def animated
      ( frames:   List[Preamble.Frame],
        preamble: Preamble,
        language: Text,
        framing:  Framing,
        mode:     Preamble.Mode,
        checked:  Boolean,
        id:       Text,
        start:    Int,
        joining:  Boolean = true,
        run:      Boolean = false )
    :   List[Block] =

      val staged: List[(List[Block.Line], Block.Slide.Detail, Boolean)] =
        frames.indexed.map: (frame: Preamble.Frame, index: Ordinal) =>
          val code: Text = frame.code.or(t"")
          val own: Text = frame.language.or(language)
          val scala: Boolean = own == t"scala"
          val number: Text = (index.n0 + 1).show
          val expected: Boolean = frame.errors == Preamble.Errors.Show

          // A frame which says `errors ignore` is not compiled: code part-way through being
          // written, which is highlighted alone, and of which nothing is reported.
          val ignored: Boolean = frame.errors == Preamble.Errors.Ignore

          val highlighted: Optional[SourceCode | Throwable] =
            highlight(own, code, framing, mode, checked && scala && !ignored)

          // The errors of a frame which is meant not to compile, each a note on it whose
          // caption is the compiler's message, on one line, as far as it says what is wrong.
          val failures: List[Block.Note] = highlighted match
            case source: SourceCode if checked && scala && expected =>
              source.diagnostics.bind[List[Block.Note], Block.Note, List[Block.Note]]:
                (diagnostic: harlequin.Diagnostic) =>
                  val from: Int = diagnostic.span.offset.let(_.n0).or(0) - framing.shift
                  val length: Int = diagnostic.span.length.or(0)

                  if diagnostic.importance != harlequin.Diagnostic.Importance.Error || from < 0
                  then Nil
                  else
                    val message: Text = Frames.caption(diagnostic.message)

                    val style: Block.Note.Style = Block.Note.Style.Erroneous
                    List(Notes.of(code, from, from + length, style, Inline.text(message)))

            case _ =>
              Nil

          val raw: List[Block.Line] = highlighted match
            case error: Throwable =>
              if !ignored then
                val message: Text = t"Frame $number could not be highlighted: ${error.toString.tt}"
                report(Block.Location(path, start), message, bolt(FuelBolts.frame, 3))

              lines(code)

            case source: SourceCode =>
              if checked && scala && expected then
                if failures.nil then
                  val message: Text = t"Frame $number is marked `errors show`, but it compiled."
                  report(Block.Location(path, start), message, bolt(FuelBolts.frame, 5))

              else if checked && scala && !ignored && preamble.errors == Preamble.Errors.Fail then
                source.diagnostics.each: (diagnostic: harlequin.Diagnostic) =>
                  if diagnostic.importance == harlequin.Diagnostic.Importance.Error then
                    val (message, code) = compiled(diagnostic.message, bolt(FuelBolts.frame, 4))
                    report(Block.Location(path, start), t"Frame $number: $message", code)

              framing.own(linked(source), code.cut(t"\n").size)

            case _ =>
              lines(code)

          val frameLines: List[Block.Line] =
            Substitutions(raw, code, preamble.substitutions + frame.substitutions)

          val detail: Block.Slide.Detail =
            Block.Slide.Detail
              ( frame.label,
                frame.hold,
                frame.at,
                if own == language then Unset else Language(own),
                failures + notes(code, preamble.marks + frame.marks),
                // A frame which is typed, or any frame of a fragment which is, is arrived at
                // by an edit.
                // One which is swept, likewise, takes the last one's place at once.
                if frame.typed || preamble.typed then Block.Transition.Kind.Edit
                else if frame.swept || preamble.swept then Block.Transition.Kind.Sweep
                else Block.Transition.Kind.Morph )

          // Whether the frame is sound: one which says `errors none`, and compiled without error.
          val sound: Boolean = frame.errors == Preamble.Errors.None && checked && scala &&
            ( highlighted match
                case source: SourceCode =>
                  source.diagnostics.filter(_.importance == harlequin.Diagnostic.Importance.Error).nil

                case _ =>
                  false )

          (frameLines, detail, sound)

      // A frame which is sound says so beneath its last line, `Compilation successful`: after
      // the code, where a reader looks for what was made of it, wherever an error before it was.
      val built: List[(List[Block.Line], Block.Slide.Detail)] =
        staged.map: (frameLines, detail, sound) =>
          if !sound then (frameLines, detail) else
            val line: Int = (frameLines.size - 1).max(0)
            val said: List[Inline] = Inline.text(t"Compilation successful")
            val note = Block.Note(line, 0, 0, Block.Note.Style.Sound, said)
            (frameLines, detail.copy(notes = note :: detail.notes))

      val last: Optional[Preamble.Frame] = frames.reverse.seek: (frame: Preamble.Frame) =>
        frame.language.or(language) == t"scala" &&
          (frame.errors == Preamble.Errors.Fail || frame.errors == Preamble.Errors.None)

      val followed: Text = last.let(_.code).or(t"")

      if joining then
        fragments = (id, followed) :: fragments
        linker.define(id, Embedding.definitions(followed))
        join(followed, framing, false, preamble, mode)

      val frameLines: List[List[Block.Line]] = built.map(_(0))
      val details: List[Block.Slide.Detail] = built.map(_(1))

      val animation: Block.Animation =
        Block.Animation.of(frameLines, details)
        . copy(autoplay = preamble.autoplay, loop = preamble.loop)

      val first: List[Block.Line] = frameLines.head.or(Nil)
      val marks: List[Block.Note] = details.head.lay(Nil)(_.notes)
      // An animation which is run is run as its last sound frame, which is what has joined
      // the session; what it writes is shown beneath it when its last frame is.
      val output: List[Block] =
        if run && checked && joining && last.present then ran(followed, framing, preamble, start)
        else Nil

      Block.Code(Language(language), first, marks, start, animation, id) :: output

    private def embedPlain
      ( code:     Text,
        preamble: Preamble,
        framing:  Framing,
        mode:     Preamble.Mode,
        checked:  Boolean,
        id:       Text,
        start:    Int,
        run:      Boolean,
        joining:  Boolean = true )
    :   List[Block] =

      // The lines marked as not compiling are blanked out of the fragment proper, so that
      // it compiles without them, and compiled alone, each in its place, after it; a
      // fragment which is only parsed cannot judge them, so they stay as they are.
      val marked: List[Int] =
        if checked && mode != Preamble.Mode.Parse then negatives(code) else Nil

      val positive: Text = if marked.nil then code else blank(code, marked, Unset)

      // A fragment the highlighter cannot handle (harlequin overflows on an expression
      // nested ten deep, propensive/soundness#2284) is shown plain, with a diagnostic, and
      // the rest of the document goes on.
      val attempt: Optional[SourceCode | Throwable] =
        highlight(t"scala", positive, framing, mode, checked)

      if joining then
        fragments = (id, positive) :: fragments
        linker.define(id, Embedding.definitions(positive))

      attempt match
        case error: Throwable =>
          val message: Text = t"The fragment could not be highlighted: ${error.toString.tt}"
          report(Block.Location(path, start), message, bolt(FuelBolts.fragment, 2))
          List(Block.Code(Language.Scala, lines(code), Nil, start, Unset, id))

        case source: SourceCode =>
          val (block, reports, failed) =
            embedSource(source, positive, framing, checked, preamble, start, id)

          if joining then join(positive, framing, failed, preamble, mode)

          val (restored, cards) =
            marked.fold((block, reports)):
              case ((block: Block.Code, cards: List[Block]), index: Int) =>
                val (line, card) = negativeLine(block, code, marked, index, framing, mode, start)
                (line, cards + card)

          val output: List[Block] =
            if run && checked && !failed then ran(positive, framing, preamble, start) else Nil

          val shown: Block.Code =
            restored.copy(lines = Substitutions(restored.lines, code, preamble.substitutions))

          shown :: cards + output

        case _ =>
          List(Block.Code(Language.Scala, lines(code), Nil, start, Unset, id))

    // A fragment run, once it compiled: entered into the session as an object where `join` did
    // not already enter it (a `context term` fragment, one whose errors are shown, or any
    // outside a session), then its object loaded, which runs its body, with what it writes
    // shown beneath it; what it throws is a failure, as its `errors` says.
    // Without a runner, it is not run, and shows nothing beneath it.
    private def ran(code: Text, framing: Framing, preamble: Preamble, start: Int): List[Block] =
      runner match
        case running: Running => ranBy(running, code, framing, preamble, start)
        case _                => Nil

    private def ranBy
      ( running: Running, code: Text, framing: Framing, preamble: Preamble, start: Int )
    :   List[Block] =

      val name: Text = objectName(count)

      val entered: Boolean = history match
        case Joined.Object(`name`, _, _) :: _ => true

        case _ =>
          val unit: Text =
            if session then framing.unit(code)
            else enclosed(preamble, preamble.scalaContext, Nil, Nil).unit(code)

          checker.enter(t"$name.scala", unit)

      if !entered then
        val message: Text = t"The fragment could not be compiled to be run."
        report(Block.Location(path, start), message, bolt(FuelBolts.run, 4))
        Nil
      else
        val outcome: Running.Outcome = running.run(checker.run(t"$name$$"))
        val (text, runs) = (outcome.text, outcome.runs)

        val output: List[Block] =
          if text == t"" then Nil else List(Block.Output(text, false, runs))

        val failure: List[Block] = outcome.error.lay(Nil): (error: Throwable) =>
          val message: Text = t"The fragment threw ${error.toString.tt}."
          val location: Block.Location = Block.Location(path, start)

          val diagnostic: Block =
            val code: fulminate.Bolt = bolt(FuelBolts.run, 5)
            Block.Diagnostic(Tone.Failure, location, List(Block.paragraph(message)), code = code)

          if preamble.errors == Preamble.Errors.Fail then problems0 = diagnostic :: problems0
          List(diagnostic)

        if preamble.errors == Preamble.Errors.Show && outcome.error.absent then
          val message: Text = t"This fragment is marked `errors show`, but it ran without error."
          report(Block.Location(path, start), message, bolt(FuelBolts.run, 6))

        output + failure

    // A message of a single line is shown on its code, as the note's caption; one of several, as
    // a card after the fragment, located in the file, with the lines around it.
    private def card
      ( tone:    Tone,
        note:    Block.Note,
        message: Text,
        lines:   List[Block.Line],
        start:   Int )
    :   Block.Diagnostic =

      val location = Block.Location(path, start + note.line, note.start + 1)
      val excerpt: Block.Code = Block.Code.excerpt(Language.Scala, lines, List(note))
      val numbered: Block.Code = excerpt.copy(start = excerpt.start.let(_ + start - 1))
      val (text, code) = compiled(message, bolt(FuelBolts.fragment, 4))
      Block.Diagnostic(tone, location, List(Block.paragraph(text)), List(numbered), code = code)

    // One line marked as not compiling, compiled in its place: it must fail, and its first
    // error is a note on it, in the block whose line is now taken from that run, so that its
    // tokens are typed too, with a card where its message needs one; a line which compiles is a
    // problem.
    private def negativeLine
      ( block:   Block.Code,
        code:    Text,
        marked:  List[Int],
        index:   Int,
        framing: Framing,
        mode:    Preamble.Mode,
        start:   Int )
    :   (Block.Code, List[Block]) =

      val restored: Text = blank(code, marked, index)
      val text: Text = code.cut(t"\n").skip(index).head.or(t"")
      val count: Int = code.cut(t"\n").size

      def replaced(line: Block.Line): List[Block.Line] =
        block.lines.indexed.map: (old: Block.Line, position: Ordinal) =>
          if position.n0 == index then line else old

      highlight(t"scala", restored, framing, mode, true) match
        case source: SourceCode =>
          val fallback: Block.Line = Block.Line(List(Token.plain(text)))
          val line: Block.Line = framing.own(linked(source), count).skip(index).head.or(fallback)

          val error: Optional[harlequin.Diagnostic] =
            source.diagnostics.seek(_.importance == harlequin.Diagnostic.Importance.Error)

          if error.absent then
            val message: Text = t"This line is marked `// does not compile`, but it compiled."
            report(Block.Location(path, start + index), message, bolt(FuelBolts.fragment, 3))

          val none: List[Block] = Nil

          error.lay((block.copy(lines = replaced(line)), none)):
            (diagnostic: harlequin.Diagnostic) =>
              val from: Int = diagnostic.span.offset.let(_.n0).or(0) - framing.shift
              val length: Int = diagnostic.span.length.or(0)
              val style: Block.Note.Style = Block.Note.Style.Erroneous
              val at: Int = from.max(0)
              val placed: Block.Note = Notes.of(restored, at, at + length, style)

              val note: Block.Note =
                if from >= 0 && placed.line == index then placed
                else Block.Note(index, 0, text.length, style)

              val message: Text = Frames.unscoped(diagnostic.message).trim
              val lines: List[Block.Line] = replaced(line)

              if message.contains(t"\n") then
                val cards: List[Block] = List(card(Tone.Failure, note, message, lines, start))
                (block.copy(lines = lines, notes = block.notes + List(note)), cards)
              else
                val shown: Block.Note = note.copy(caption = Inline.text(message))
                (block.copy(lines = lines, notes = block.notes + List(shown)), none)

        case _ =>
          (block, List[Block]())

    private def embedSource
      ( source:   SourceCode,
        code:     Text,
        framing:  Framing,
        checked:  Boolean,
        preamble: Preamble,
        start:    Int,
        id:       Text )
    :   (Block.Code, List[Block], Boolean) =

      // The lines of this fragment alone, out of the unit's.
      val lines: List[Block.Line] = framing.own(linked(source), code.cut(t"\n").size)

      // Each diagnostic as a note on the fragment and a problem of the document, located in the
      // file, with the lines around it; on the page, a message of one line is the note's caption,
      // and one of several that card, after the fragment.
      val reported: List[(Block.Note, Block, Boolean, Boolean)] =
        if !checked then Nil else
          type Reported = (Block.Note, Block, Boolean, Boolean)

          source.diagnostics.bind[List[Reported], Reported, List[Reported]]:
            (diagnostic: harlequin.Diagnostic) =>
              val from: Int = diagnostic.span.offset.let(_.n0).or(0) - framing.shift
              val length: Int = diagnostic.span.length.or(0)

              if from < 0 then Nil else
                val style: Block.Note.Style = diagnostic.importance match
                  case harlequin.Diagnostic.Importance.Error => Block.Note.Style.Erroneous
                  case _                                     => Block.Note.Style.Caution

                val tone: Tone = diagnostic.importance match
                  case harlequin.Diagnostic.Importance.Error   => Tone.Failure
                  case harlequin.Diagnostic.Importance.Warning => Tone.Warning
                  case _                                       => Tone.Info

                val note: Block.Note = Notes.of(code, from, from + length, style)
                val message: Text = Frames.unscoped(diagnostic.message).trim
                val several: Boolean = message.contains(t"\n")
                val shown: Block.Note =
                  if several then note else note.copy(caption = Inline.text(message))

                val report: Block = card(tone, note, message, lines, start)
                List((shown, report, tone == Tone.Failure, several))

      val errors: List[Block] = reported.filter(_(2)).map(_(1))

      preamble.errors match
        case Preamble.Errors.Fail =>
          errors.each: (error: Block) => problems0 = error :: problems0

        // A fragment to be run may show the error it throws instead.
        case Preamble.Errors.Show =>
          if checked && errors.nil && !preamble.run then
            val message: Text = t"This fragment is marked `errors show`, but it compiled."
            report(Block.Location(path, start), message, bolt(FuelBolts.fragment, 5))

        case _ =>
          ()

      val marks: List[Block.Note] = reported.map(_(0)) + notes(code, preamble.marks)
      val block: Block.Code = Block.Code(Language.Scala, lines, marks, start, Unset, id)

      (block, reported.filter(_(3)).map(_(1)), !errors.nil)

  object JavaCode extends Embedding:
    def embed(info: List[Text], content: Text, fence: Int): Optional[List[Block]] =
      if info.head != t"java" then Unset else
        val lines: List[Block.Line] = modelLines(harlequin.Java.highlight(trimmed(content)))
        List(Block.Code(Language.Java, lines, Nil, fence + 2))

  // The top-level definitions of a fragment, by their declarations — what a later fragment
  // defining one of them again hides from its import, and what a reference in prose names —
  // each a type (a class, trait, enum or type) or a term.
  private val modifiers: Set[Text] =
    Set
      ( t"final", t"lazy", t"private", t"protected", t"inline", t"transparent", t"opaque",
        t"infix", t"open", t"case", t"abstract", t"sealed", t"override", t"implicit" )

  // A line without the modifiers it begins with.
  private def unmodified(line: Text): Text = line match
    case r"$word([a-z]+)\s+$rest([\s\S]*)" if modifiers.has(word) => unmodified(rest)
    case _                                                     => line

  // The name a declaration's text after its keyword begins with, perhaps after a type's
  // parameters (an extension's, say): plain or in backticks.
  private def named(text: Text): Optional[Text] = text match
    case r"(\[[^\]]*\]\s*)?$name([A-Za-z_][\w\x24]*|`[^`]+`)[\s\S]*" => name
    case _                                                         => Unset

  // A declaration is its modifiers, its keyword and its name; whatever follows is not read.
  def definitions(code: Text): List[(Text, Linker.Kind)] =
    code.cut(t"\n").map(unmodified).bind:
      case r"$keyword(val|var|def|object|class|trait|type|enum|given)\s+$rest([\s\S]*)" =>
        val kind: Linker.Kind = keyword match
          case t"class" | t"trait" | t"type" | t"enum" => Linker.Kind.Type
          case _                                       => Linker.Kind.Term

        named(rest).lay(Nil) { (name: Text) => List((name, kind)) }

      case _ =>
        Nil

  // What a Scala (or `fuel`) fence, the `count`th in its document, will have on the page before
  // it is compiled: its anchor — the preamble's `id`, else its number — and the definitions of
  // its code (the last Scala frame's, of an animation), which a document's prose is linked
  // against before its fences are compiled.
  def scan(info: List[Text], content: Text, count: Int)
  :   Optional[(Text, List[(Text, Linker.Kind)])] =

    if info.head != t"scala" && !info.has(t"fuel") then Unset else
      val (header, code0) =
        if info.has(t"fuel") then Preamble.split(content) else (Unset, content)

      val code: Text = trimmed(code0)

      val preamble: Preamble = header.lay(Preamble.empty): (text: Text) =>
        Preamble.parse(text) match
          case preamble: Preamble => preamble
          case _                  => Preamble.empty

      val id: Text = preamble.id.or(t"fragment-${count.show}")
      val language: Text = preamble.language.or(info.head.or(t"scala"))

      val source: Text =
        if preamble.frames.nil then code
        else
          val frames: List[Preamble.Frame] =
            if code.trim == t"" then preamble.frames
            else preamble.frames + List(Preamble.Frame(code))

          val last: Optional[Preamble.Frame] = frames.reverse.seek: (frame: Preamble.Frame) =>
            frame.language.or(language) == t"scala"

          last.let(_.code).or(Unset).or(t"")

      (id, if language == t"scala" || !preamble.frames.nil then definitions(source) else Nil)

  def standard(checker: Checker, path: Text): List[Embedding] =
    List(ScalaCode(checker, path), JavaCode)

  // The fallback: the content line by line, as unparsed tokens, numbered from the file.
  def plain(info: List[Text], content: Text, fence: Int): Block =
    val language: Language = info.head.lay(Language.Plain): (name: Text) => Language(name)
    Block.Code(language, lines(content), Nil, fence + 2)

  def lines(content: Text): List[Block.Line] =
    trimmed(content).cut(t"\n").map: (line: Text) => Block.Line(List(Token.plain(line)))

  // A fence's content ends with the newline that closed its last line, which is not a line.
  def trimmed(content: Text): Text =
    if content.ends(t"\n") then content.skip(1, Rtl) else content

  private def modelLines(source: SourceCode): List[Block.Line] =
    import pyrocosm.modelLines
    source.modelLines

// A fenced code block's rendering, chosen by the fence's info string: the first embedding in
// scope that answers wins, and a fence nobody answers is shown plain under its own language
// name. Amok's `Formattable` (punctuation's, yielding HTML) with blocks as the result, so that
// the same embedding serves the web, the terminal and a fragment. `fence` is the line of the
// file, counted from zero, on which the fence opens, so a block can number its lines.
trait Embedding:
  def embed(info: List[Text], content: Text, fence: Int): Optional[List[Block]]

// A range of a fragment's text, by character offsets, as one note: on one line, across lines,
// or a caret where it has no width.
object Notes:
  def of(code: Text, from: Int, to: Int, style: Block.Note.Style, caption: List[Inline] = Nil)
  :   Block.Note =

    val lines: List[Text] = code.cut(t"\n")

    // The line and column of an offset, clamped to the text.
    def place(offset: Int): (Int, Int) =
      def recur(rest: List[Text], index: Int, consumed: Int): (Int, Int) = rest match
        case line :: tail =>
          val end: Int = consumed + line.length

          if offset <= end || tail.nil then (index, (offset - consumed).max(0).min(line.length))
          else recur(tail, index + 1, end + 1)

        case _ =>
          (0, 0)

      recur(lines, 0, 0)

    val (line, start) = place(from)
    val (endLine, end) = place(to.max(from))
    val last: Optional[Int] = if endLine > line then endLine else Unset
    Block.Note(line, start, end, style, caption, last)

// What a block throws, kept as a value: Soundness has no means to keep whatever foreign code —
// the compiler, the highlighter — throws, an `Error` as well as an `Exception`, so that it is
// reported rather than ending the document, so this is the one place it is caught.
private[fuel] def caught[result](block: => result): result | Throwable =
  try block catch case error: Throwable => error

// Pyrocosm gives a `Block` and an `Inline` no `Discernible`, and Soundness no longer finds one
// for every type: here, as before, two are the same when they are equal as case classes, which
// is how a problem is known to be one already reported, and how a suite says what was made.
private[fuel] given blockDiscernible: Block is Discernible =
  scala.Universal.cast[Block is Discernible](Equatable.Universal)

private[fuel] given inlineDiscernible: Inline is Discernible =
  scala.Universal.cast[Inline is Discernible](Equatable.Universal)
