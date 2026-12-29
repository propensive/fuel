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

import dotty.tools.dotc.core.Contexts

import soundness.*

import ambience.systems.javaBaseSystem
import pyrocosm.{CompilerSession, Digests, Filing}
import strategies.throwUnsafely

object Checker:
  object tokenized extends Checker:
    def check(code: Text, mode: Preamble.Mode, context: Optional[harlequin.Scala.Context])
    :   SourceCode =

      harlequin.Scala.highlight(code, context)

    def enter(name: Text, unit: Text): Boolean = false
    def run(name: Text): Unit = ()
    def build(sources: Map[Text, Text], output: Text): List[Compiler.Notice] = Nil
    def context: Optional[Contexts.Context] = Unset
    def compiles: Boolean = false
    def compilations: Int = 0

// How a Scala fragment is highlighted: at tokenized depth, which needs nothing, or in a warm
// compiler session on a project's classpath, as far as its `mode` asks — parsed, typechecked
// or compiled through every phase — which is what makes a fragment's validity part of its
// rendering (its diagnostics are in the `SourceCode`).
trait Checker:
  def check(code: Text, mode: Preamble.Mode, context: Optional[harlequin.Scala.Context]): SourceCode

  // Compiles a unit into the session under its own source name, so that what it defines stays
  // in scope for every later check, as a REPL's lines do for one another; true if it compiled.
  def enter(name: Text, unit: Text): Boolean

  // Loads a class the session compiled — an object's, `fuel_x_3$` — over the session's
  // classpath, and initialises it, which runs an object's body; nothing where the session keeps
  // no classes.
  def run(name: Text): Unit

  // Compiles a project's own sources, as one compile in the session, and writes what it emits
  // — classfiles and TASTy — beneath `output`, so that they can be inspected and put on a
  // classpath; the compiler's notices say what did not compile.
  def build(sources: Map[Text, Text], output: Text): List[Compiler.Notice]

  // The session's own context, whose symbol table loads the classpath lazily — what walks a
  // dependency's API without unpickling a body — good only on the compiler's thread.
  def context: Optional[Contexts.Context]

  def compiles: Boolean

  // How many times the compiler has been asked to compile, for this checker: a unit it has
  // compiled before is answered without asking.
  def compilations: Int

// One warm session per compile, opened on the configured classpath with the configured
// options; every fragment of every document is typechecked in it.
object Checking:
  // Every use of the compiler — tokenizing, which uses its scanner, as much as a session —
  // runs on one thread: dotc pins a context base to the thread of its first run, and a run
  // from another thread overflows (`RecursionOverflow`, with no frames to say so). The daemon
  // serves each invocation on a connection thread of its own, so without this the first
  // compile after a highlight would fail. The thread is a lane of Pyrocosm's compiler
  // sessions, named `fuel-compiler`, which every session opened while it lasts shares.
  //
  // It lasts as long as it has work and no longer: it is made for the first to ask for it,
  // kept while any other asks, and closed when the last of them is done, so that a daemon, or
  // a suite run inside another's JVM, is left with no thread of Fuel's holding a compiler and
  // every class it loaded. `users` counts those who have asked and are not yet done.
  private val mutex: Mutex = Mutex()

  @scala.caps.unsafe.untrackedCaptures
  private var lane: Optional[Lane] = Unset

  @scala.caps.unsafe.untrackedCaptures
  private var users: Int = 0

  private def enter(): Lane = mutex:
    users += 1

    lane.or:
      val made: Lane = CompilerSession.lane(t"fuel-compiler")
      lane = made
      made

  private def leave(): Unit = mutex:
    users -= 1

    if users == 0 then
      lane.let(_.close())
      lane = Unset

  // Runs `body` on the compiler's thread, which it is given, and waits for it; directly when
  // already there.
  private def within[result](body: Lane => result): result =
    val lane: Lane = enter()
    try CompilerSession.exclusive(lane)(body(lane)) finally leave()

  // Runs `body` on the compiler thread and waits for it, or directly when already there.
  def exclusive[result](body: => result): result = within { _ => body }

  // How many runs a compiler is given before a fresh one takes its place: Pyrocosm's limit,
  // which is below the last run dotc can number. A corpus read in a dozen languages has more
  // runs than that.
  val runs: Int = CompilerSession.runs

  def session[result](classpath: List[Text], options: List[Text])(body: Checker => result)
  :   result =

    val entries: List[Classpath.Entry.Directory | Classpath.Entry.Jar] =
      classpath.map: (entry: Text) =>
        if entry.ends(t".jar") then Classpath.Entry.Jar(entry) else Classpath.Entry.Directory(entry)

    session(LocalClasspath(entries*), options)(body)

  // A session on a classpath already resolved — a classloader's, say, as the tests use.
  def session[result](classpath: LocalClasspath, options: List[Text])(body: Checker => result)
  :   result =

    session(classpath, options, runs)(body)

  // A session whose compiler is given `limit` runs, and no more, before a fresh one.
  def session[result](classpath: LocalClasspath, options: List[Text], limit: Int)
    ( body: Checker => result )
  :   result =

    within { (lane: Lane) => open(lane, classpath, options, limit)(body) }

  // A unit entered under a name: its text, the key of that text and of the units it names,
  // and those units' names.
  private case class Entry(unit: Text, key: Text, names: List[Text])

  // The names of the objects of a session's fragments (`fuel_<document>_<n>`, as
  // `Embedding.ScalaCode` names them) in a unit's text, each once, in the order they are first
  // met; and the one the unit declares, which is the first to begin a line of it.
  private def named(code: Text): List[Text] =
    code.search(r"fuel_[A-Za-z0-9_]+_[0-9]+").to[List].distinct

  private def declaring(line: Text): Optional[Text] = line match
    case r"object $name(fuel_[A-Za-z0-9_]+_[0-9]+) \{.*" => name
    case _                                                => Unset

  // The language features a unit turns on, by the imports at its head (`import scala.language.…`,
  // as `Embedding.ScalaCode` writes one for each `feature` a document has said).
  private def features(code: Text): List[Text] =
    val prefix: Text = t"import scala.language."

    code.cut(t"\n").bind: (line: Text) =>
      if line.starts(prefix) then List(line.skip(prefix.length).trim) else Nil

  // A compile's notice is at its lines and columns, where a diagnostic of harlequin's is at an
  // offset into the text, with a length: the one as the other.
  private def placed(text: Text, span: Span): Span =
    // The offset of a line's start: past that many line breaks.
    def begins(line: Int, from: Int): Int =
      if line <= 0 then from else
        val next: Int = text.s.indexOf('\n', from)
        if next < 0 then text.s.length else begins(line - 1, next + 1)

    def at(line: Int, column: Int): Int = begins(line, 0) + column

    val found: Optional[Span] =
      span.startLine.let: startLine =>
        span.startColumn.let: startColumn =>
          val start: Int = at(startLine.n0, startColumn.n0)

          val end: Int = span.endLine.lay(start): endLine =>
            span.endColumn.lay(start) { endColumn => at(endLine.n0, endColumn.n0) }

          Span.offset(start.z, (end - start).max(0))

    found.or(span)

  // Whether a unit turns any language feature on. Its errors from the phases after the typer —
  // a macro's, an inline method's — are not reported when harlequin compiles it, as they are
  // for a unit with none, so they are taken from a compile of it as a source of its own.
  private def featured(code: Text): Boolean = !features(code).nil

  // Whether a unit's errors after the typer are taken from a compile of it: one to be compiled,
  // under a language feature, with no context to be wrapped in, and declaring an object, by
  // whose name it can be compiled apart from the session.
  private def deferred
    ( code: Text, mode: Preamble.Mode, context: Optional[harlequin.Scala.Context] )
  :   Boolean =

    mode == Preamble.Mode.Compile && featured(code) && context.absent && declared(code) != t""

  // Whether a unit has a feature on whose checking is a phase after the typer.
  private def later(code: Text): Boolean =
    val on: List[Text] = features(code)
    on.has(t"experimental.captureChecking") || on.has(t"experimental.separationChecking")

  // A context in which a unit's language features are on by setting. A language import turns
  // a feature on for its own compilation unit, but the compiler takes a unit harlequin
  // highlights (its source is named `<highlighting>`, as the compiler's own syntax
  // highlighter names one) for a wrapper, and looks past it for the feature: so capture
  // syntax would not parse there, nor captures be checked, whatever the unit imported.
  private def featuring(context: Contexts.Context, code: Text): Contexts.Context =
    val wanted: List[Text] = features(code)

    if wanted.nil then context else
      import dotty.tools.dotc.config.Settings.Setting.ChoiceWithHelp
      given Contexts.Context = context
      val setting = context.settings.language
      val added = wanted.map { (feature: Text) => ChoiceWithHelp(feature.s, "") }.stdlib
      context.fresh.setSetting(setting, setting.value ++ added)

  private def declared(code: Text): Text =
    code.cut(t"\n").map(declaring(_)).compact.head.or(t"")

  // A unit with the object it declares, `own`, given another name: the first line which
  // declares it is the one rewritten, and the rest of the text is as it was.
  private def renaming(code: Text, own: Text, name: Text): Text =
    val opening: Text = t"object $own {"

    def recur(lines: List[Text], done: List[Text]): List[Text] = lines match
      case line :: rest if line.starts(opening) =>
        done.reverse + (t"object $name {${line.skip(opening.length)}" :: rest)

      case line :: rest =>
        recur(rest, line :: done)

      case _ =>
        done.reverse

    recur(code.cut(t"\n"), Nil).join(t"\n")

  // The session is one checker over a succession of warm compilers, which does two things a
  // compiler alone does not.
  //
  // It keeps what it is asked: a unit checked or entered again — the same text, naming units
  // which are themselves the same — is answered with what the compiler said of it before, and
  // the compiler is not run. A document read in a second language has, for the most part, the
  // code it has in the first, so a corpus costs its compiling once however many languages
  // read it. A unit so answered is not in the compiler's symbol table if another of its name
  // has been compiled since, or the compiler is a later one; so each unit a compile names is
  // entered again first, where what the compiler holds under its name is not that unit.
  //
  // And it gives each compiler `limit` runs: at the limit a fresh compiler takes its place,
  // into which a project's own sources are built again, and each unit is entered as a later
  // compile needs it.
  private def open[result]
    ( lane: Lane, classpath: LocalClasspath, options: List[Text], limit: Int )
    ( body: Checker => result )
  :   result =

    // The compiler in anthology's own classloader, and not a copy in one of its own: only a
    // session of that compiler has a front end, and fuel types and highlights in the front end.
    // That a macro on the classpath might be shadowed by fuel's own copy is what
    // `-Zisolated-macros`, below, answers.
    given Scalac.Loading = Scalac.Loading.Shared

    // Macros resolve their classes from the session's classpath, not from fuel's own: fuel
    // carries its own Soundness, and a macro on the project's classpath, run against fuel's
    // copy of a library it uses, fails wherever the two versions differ (Proscala's
    // `-Zisolated-macros`).
    val isolated: List[Text] =
      if options.has(t"-Zisolated-macros") then options else t"-Zisolated-macros" :: options

    val scalac: Scalac[3.9, Toolchain.Universe.Classfile] =
      Scalac[3.9](isolated.map { (option: Text) => Scalac.Option[3.9](option) })

    // A warm compiler: a session of Pyrocosm's on the compiler's thread, which is given
    // `limit` runs, and says it is no longer `alive` when they are spent or a compile has
    // crashed. The units entered into one are then not in the symbol table of the next.
    def warm(): CompilerSession = CompilerSession.sharing(lane, scalac, classpath, limit)

    // A unit highlighted in a session, to a depth — as far as the typer, or every phase
    // before bytecode generation, which is where capture checking reports — from the front
    // end the session gives of itself, as harlequin's own session highlighting is built, in a
    // context which has the unit's language features turned on. What the highlighting throws
    // is thrown here, as it was when the session was Fuel's own; a session which has ended,
    // or whose compiler dies of an `Error` in the highlighting, gives the unit's tokens alone.
    def inspect
      ( session: CompilerSession,
        code:    Text,
        mode:    Preamble.Mode,
        context: Optional[harlequin.Scala.Context] )
    :   SourceCode =

      def highlighting
        ( frontend: Scalac.Session.Frontend,
          depth0:   harlequin.Highlight.Depth,
          context0: Contexts.Context )
      :   harlequin.Highlight =

        new harlequin.Highlight:
          def depth: harlequin.Highlight.Depth = depth0

          val compilation: Optional[harlequin.Highlight.Compilation] =
            new harlequin.Highlight.Compilation:
              def arguments: List[Text] = frontend.options
              def classpath: Text = frontend.classpath
              def compiler(): dotty.tools.dotc.Compiler = frontend.compiler
              override def context(): Optional[Contexts.Context] = context0

      def highlit(frontend: Scalac.Session.Frontend): SourceCode =
        // Typed highlighting which fails on its own account — a tree the typer left
        // untyped, which harlequin visits (`UnAssignedTypeException`) — falls back to the
        // compiler's own word: the fragment typechecked as far as the typer, its errors
        // reported as any fragment's are, and its tokens highlighted without types.
        def typed(highlight: => SourceCode, within: Scalac.Session.Frontend): SourceCode =
          caught(highlight) match
            case source: SourceCode => source
            case _                  => stopped(within, code, context, t"typer")

        val featured: Contexts.Context = featuring(frontend.context, code)
        val within: Scalac.Session.Frontend = frontend.copy(context = featured)

        // A unit under any language feature is taken only as far as the typer here: the
        // checker compiles it as a source of its own for what the later phases say, which
        // the compiler does not say of such a unit when harlequin highlights it.
        val depth: harlequin.Highlight.Depth =
          if mode == Preamble.Mode.Compile && !deferred(code, mode, context)
          then harlequin.Highlight.Depth.Compiled
          else harlequin.Highlight.Depth.Typechecked

        mode match
          case Preamble.Mode.Parse =>
            stopped(within, code, context, t"parser")

          case _ =>
            val highlight: harlequin.Highlight = highlighting(frontend, depth, featured)
            typed(harlequin.Scala.highlight(code, context)(using highlight), within)

      val probed: Optional[SourceCode | Exception] =
        session.probe: (frontend: Scalac.Session.Frontend) =>
          try highlit(frontend) catch case error: Exception => error

      import scala.unsafeExceptions.canThrowAny

      probed match
        case source: SourceCode => source
        case error: Exception   => throw error
        case _                  => harlequin.Scala.highlight(code, context)

    // What the units entered compiled to, by the path of each classfile, and the loader which
    // runs a fragment over it: parent-first over the session's classpath, on which nothing the
    // session compiles is found; one loader for the session, whichever its compiler, so that an
    // earlier object's state outlives its fence. Units are entered on the compiler's thread,
    // and a fragment runs on a thread of its own.
    @scala.caps.unsafe.untrackedCaptures @volatile
    var entered: Map[Text, Data] = Map()

    lazy val loader: Classloader =
      val parent: Classloader = classpath.classloader(Classloader.Delegation.Deferential)
      memory(parent, () => entered)

    // Two compilers: one for units which turn on capture checking or separation checking, and
    // one for every other. A compiler keeps the symbols it has read from the classpath from run
    // to run, and a library's symbols read in a run without capture checking are not what
    // capture checking needs: in one compiler, a unit capture checking would reject compiles
    // once a unit without the feature has read the same symbols, as it does in any corpus.
    // The second is made when a unit first needs it.
    @scala.caps.unsafe.untrackedCaptures
    var current: CompilerSession = warm()

    @scala.caps.unsafe.untrackedCaptures
    var capturing: Optional[CompilerSession] = Unset

    // The unit last entered under each name; the key of the unit the compiler holds under
    // each, which is nothing once a check has compiled another of the name over it; what the
    // compiler said of each unit checked, and of each entered, by its key; the project's
    // sources built, newest first; and how many times the compiler has been asked.
    @scala.caps.unsafe.untrackedCaptures
    var units: Map[Text, Entry] = Map()

    @scala.caps.unsafe.untrackedCaptures
    var held: Map[Text, Text] = Map()

    @scala.caps.unsafe.untrackedCaptures
    var heldCapturing: Map[Text, Text] = Map()

    @scala.caps.unsafe.untrackedCaptures
    var checks: Map[Text, SourceCode] = Map()

    @scala.caps.unsafe.untrackedCaptures
    var enters: Map[Text, (Boolean, Map[Text, Data])] = Map()

    @scala.caps.unsafe.untrackedCaptures
    var built: List[Map[Text, Text]] = Nil

    @scala.caps.unsafe.untrackedCaptures
    var asked: Int = 0

    // The key of a unit: its text, and the key of each unit it names, as last entered.
    def keyOf(code: Text, names: List[Text]): Text =
      Digests.of((code :: names.map { (name: Text) => units.at(name).let(_.key).or(t"") })*)

    // The compiler for units with capture checking on, or for the rest, and what it holds.
    def compiler(captured: Boolean): CompilerSession =
      if captured then capturing.or(current) else current

    def holding(captured: Boolean): Map[Text, Text] = if captured then heldCapturing else held

    def hold(captured: Boolean, name: Text, key: Text): Unit =
      if captured then heldCapturing = heldCapturing + Map(name -> key)
      else held = held + Map(name -> key)

    // A compiler with runs to spare: a fresh one, with the project's sources built into it,
    // when this one's are spent, or a compile of it crashed, or there is none yet. The one it
    // takes the place of is retired.
    def room(captured: Boolean): Unit =
      def fresh(): CompilerSession =
        val made: CompilerSession = warm()
        built.reverse.each { (sources: Map[Text, Text]) => made.compile(sources) }
        made

      if captured then
        if capturing.lay(true)(!_.alive) then
          capturing.let(_.retire())
          capturing = fresh()
          heldCapturing = Map()
      else if !current.alive then
        current.retire()
        current = fresh()
        held = Map()

    // The unit of a name in a compiler, where it compiled and the compiler holds another, or
    // none: the units it names first, then itself.
    def restore(captured: Boolean)(name: Text): Unit =
      units.at(name).let: (entry: Entry) =>
        val compiles: Boolean = enters.at(entry.key).let(_(0)).or(false)

        if compiles && holding(captured).at(name).or(t"") != entry.key then
          entry.names.each(restore(captured)(_))
          asked += 1
          val unit: Map[Text, Text] = Map(t"$name.scala" -> entry.unit)
          val succeeded: Boolean = compiler(captured).compile(unit).succeeded
          hold(captured, name, if succeeded then entry.key else t"")

    // A unit compiled through every phase as a source of its own name, once: what the
    // compiler said of the same unit before, naming units which are the same, is the answer.
    def compiled(own: Text, name: Text, unit: Text, names: List[Text])
    :   (Boolean, Map[Text, Data]) =

      val key: Text = keyOf(unit, names)
      val captured: Boolean = later(unit)

      enters.at(key).or:
        room(captured)
        names.each(restore(captured)(_))
        asked += 1
        val compiled: CompilerSession.Compiled = compiler(captured).compile(Map(name -> unit))
        enters = enters + Map(key -> (compiled.succeeded, compiled.classes))
        hold(captured, own, if compiled.succeeded then key else t"")
        (compiled.succeeded, compiled.classes)

    // The checker captures the session, which `body` never outlives: it is vouched pure so
    // that `body` may take a plain `Checker`.
    val checker: Checker = scala.caps.unsafe.unsafeAssumePure:
      new Checker:
        def check(code: Text, mode: Preamble.Mode, context: Optional[harlequin.Scala.Context])
        :   SourceCode =

          val own: Text = declared(code)
          val names: List[Text] = named(code).filter(_ != own)
          val depth: Text = mode.toString.tt
          val place: Text = context.let(_.toString.tt).or(t"")
          val key: Text = Digests.of(t"check", depth, place, keyOf(code, names))

          checks.at(key).or:
            val captured: Boolean = later(code)
            room(captured)
            names.each(restore(captured)(_))
            asked += 1
            // The compile defines the object the unit declares, over any the compiler held.
            if own != t"" then hold(captured, own, t"")
            val checked: SourceCode = inspect(compiler(captured), code, mode, context)

            // What a phase after the typer rejects in a unit under a language feature, capture
            // checking among them, is what a compile of the unit reports, where the typer found
            // no fault in it; the compile is in the compiler which checks captures only if the
            // unit's features need it. Its object is given another name for the compile: the
            // frames of an animation share one, and a compiler which has compiled an object
            // emits nothing for it when it is compiled again, so the name is kept for the unit
            // which joins the session. The text is otherwise the same, so each diagnostic is at
            // its place.
            val erroneous: Boolean =
              checked.diagnostics.exists(_.importance == harlequin.Diagnostic.Importance.Error)

            val source: SourceCode =
              if !deferred(code, mode, context) || erroneous then checked else
                val scratch: Text = t"${own}_checked"
                val renamed: Text = renaming(code, own, scratch)
                asked += 1
                val unit: Map[Text, Text] = Map(t"$scratch.scala" -> renamed)
                val notices: List[Compiler.Notice] = compiler(captured).compile(unit).notices

                val error: harlequin.Diagnostic.Importance = harlequin.Diagnostic.Importance.Error

                val found: List[harlequin.Diagnostic] = notices.bind: (notice: Compiler.Notice) =>
                  if notice.importance != anthology.Compiler.Importance.Error then Nil else
                    val span: Span = notice.span.let(placed(code, _)).or(Span.offset(0.z, 0))
                    List(harlequin.Diagnostic(span, notice.message, error))

                checked.copy(diagnostics = checked.diagnostics + found)

            checks = checks + Map(key -> source)
            source

        def enter(name: Text, unit: Text): Boolean =
          val own: Text = if name.ends(t".scala") then name.keep(name.length - 6) else name
          val names: List[Text] = named(unit).filter(_ != own)
          val key: Text = keyOf(unit, names)
          units = units + Map(own -> Entry(unit, key, names))

          val (succeeded, classes) = compiled(own, name, unit, names)

          if succeeded then entered = entered + classes
          succeeded

        def run(name: Text): Unit = loader.on(name)

        def build(sources: Map[Text, Text], output: Text): List[Compiler.Notice] =
          room(false)
          asked += 1
          built = sources :: built
          val compiled: CompilerSession.Compiled = current.compile(sources)
          capturing.let(_.compile(sources))

          compiled.classes.each: (path, data) =>
            Filing.replace(t"$output/$path".as[Path on Linux], data)
            ()

          compiled.notices

        // The context is good on the compiler's thread alone, which is where it is asked for.
        def context: Optional[Contexts.Context] = current.probe(_.context)
        def compiles: Boolean = true
        def compilations: Int = asked

    // The compilers are retired with the session, each letting go of all it loaded.
    try body(checker) finally
      current.retire()
      capturing.let(_.retire())

  // Soundness has no classloader which defines classes from bytes held in memory, so this one
  // is the JDK's: beneath `parent`, it finds a class by the path of its classfile in `classes`.
  private def memory(parent: Classloader, classes: () => Map[Text, Data]): Classloader =
    // It reads the classes of the session, which it does not outlive: it is vouched pure.
    val loader: ClassLoader = scala.caps.unsafe.unsafeAssumePure:
      new ClassLoader(parent.java):
        override def findClass(name: String | Null): Class[?] =
          import scala.unsafeExceptions.canThrowAny
          val path: Text = t"${name.nn.tt.sub(t".", t"/")}.class"

          classes().at(path).lay(throw ClassNotFoundException(name)): (data: Data) =>
            val bytes: scala.Array[Byte] = Array.unsafeJvm(data)
            defineClass(name, bytes, 0, bytes.length).nn

    new Classloader(loader)

  // A fragment compiled in the session as far as a `phase` and no more — the parser, for a
  // fragment which is only parsed, or the typer — with its tokens highlighted without types:
  // the diagnostics of a run stopped after that phase.
  private def stopped
    ( frontend: Scalac.Session.Frontend,
      code:     Text,
      context:  Optional[harlequin.Scala.Context],
      phase:    Text )
  :   SourceCode =

    import dotty.tools.dotc.interfaces.Diagnostic.{ERROR, WARNING}
    import dotty.tools.dotc.reporting.{Diagnostic as CompilerDiagnostic, HideNonSensicalMessages}
    import dotty.tools.dotc.reporting.{Reporter, UniqueMessagePositions}
    import harlequin.Diagnostic.Importance
    import dotty.tools.dotc.util.SourceFile

    val text: Text = harlequin.Scala.preprocess(code, context)

    @scala.caps.unsafe.untrackedCaptures
    var collected: List[harlequin.Diagnostic] = Nil

    object reporter extends Reporter, UniqueMessagePositions, HideNonSensicalMessages:
      def doReport(diagnostic: CompilerDiagnostic)(using Contexts.Context): Unit =
        val pos = diagnostic.pos.span

        if pos.exists then
          val importance = diagnostic.level match
            case ERROR   => Importance.Error
            case WARNING => Importance.Warning
            case _       => Importance.Info

          val span = Span.offset(pos.start.z, pos.end - pos.start)
          collected = harlequin.Diagnostic(span, diagnostic.message.tt, importance) :: collected

    val base: Contexts.FreshContext = frontend.context.fresh
    base.setReporter(reporter)
    // The compiler's own API takes the standard library's lists.
    base.setSetting(base.settings.YstopAfter, List(phase.s).stdlib)
    given Contexts.Context = base
    val source: SourceFile = SourceFile.virtual("<fuel>", text.s)
    frontend.compiler.newRun.compileSources(List(source).stdlib)

    harlequin.Scala.highlight(code, context).copy(diagnostics = collected.reverse)
