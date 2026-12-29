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

import java.util.concurrent as juc

import dotty.tools.dotc.core.Contexts

import soundness.*

import ambience.systems.javaBaseSystem
import pyrocosm.{Digests, Filing}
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
  // runs on this one thread: dotc pins a context base to the thread of its first run, and a
  // run from another thread overflows (`RecursionOverflow`, with no frames to say so). The
  // daemon serves each invocation on a connection thread of its own, so without this the
  // first compile after a highlight would fail. Soundness has no thread of its own to which
  // work is handed and awaited, as an executor's is, so this, and `exclusive`, are the JDK's.
  private val executor: juc.ExecutorService =
    juc.Executors.newSingleThreadExecutor: (runnable: Runnable | Null) =>
      val thread = Thread(null, runnable, "fuel-compiler", 0L)
      thread.setDaemon(true)
      thread

    . nn

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var compilerThread: Optional[Thread] = Unset

  // Runs `body` on the compiler thread and waits for it, or directly when already there.
  def exclusive[result](body: => result): result =
    if compilerThread == Thread.currentThread then body else
      val callable: juc.Callable[result] = scala.caps.unsafe.unsafeAssumePure: () =>
        compilerThread = Thread.currentThread.nn
        body

      try executor.submit(callable).nn.get.nn
      catch case error: juc.ExecutionException => throw error.getCause.nn

  // How many runs a compiler is given before a fresh one takes its place. dotc numbers its runs
  // in sixteen bits of a `Period` and does not stop at the last, 65535: the run after it is
  // numbered from nothing again, and every symbol the session loaded before it then fails
  // the compiler's check that it was not made in a later run than this one ("denotation …
  // invalid in run"). A corpus read in a dozen languages has more runs than that.
  val runs: Int = 60000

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

    exclusive(open(classpath, options, limit)(body))

  // One warm compiler, as anthology's session is: a base context whose symbol table lasts from
  // run to run. What it compiled is in its symbol table alone, and is lost with it.
  private trait Warm:
    def check(code: Text, mode: Preamble.Mode, context: Optional[harlequin.Scala.Context]): SourceCode

    // The units compiled, each under its name: whether they compiled, what was emitted, by
    // the path of each classfile, and the compiler's notices.
    def compile(sources: Map[Text, Text]): (Boolean, Map[Text, Data], List[Compiler.Notice])

    def context: Optional[Contexts.Context]

    // The number of the compiler's next run, which is spent in the asking.
    def spent: Int

    // Whether anthology has replaced the compiler since this was made, as it does when a
    // compile crashes: the units entered before are then not in its symbol table.
    def stale: Boolean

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
  private def open[result](classpath: LocalClasspath, options: List[Text], limit: Int)
    ( body: Checker => result )
  :   result =

    given (Compiler.Event is Loggable) = Loggable.silent[Compiler.Event]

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

    // A warm compiler. anthology lends its session to a block, and holds nothing which is
    // released when the block ends — the session is memory alone — so this one is vouched
    // pure, and outlives the block which made it.
    def warm(): Warm = scalac.on(classpath).session:
      val frontend: Scalac.Session.Frontend = compilation.frontend

      // Highlighting in the same session, to a depth — as far as the typer, or every phase
      // before bytecode generation, which is where capture checking reports — from the
      // frontend the session gives of itself, as harlequin's own session highlighting is
      // built, in a context which has the unit's language features turned on.
      def highlighting(depth0: harlequin.Highlight.Depth, context0: Contexts.Context)
      :   harlequin.Highlight =

        new harlequin.Highlight:
          def depth: harlequin.Highlight.Depth = depth0

          val compilation: Optional[harlequin.Highlight.Compilation] =
            new harlequin.Highlight.Compilation:
              def arguments: List[Text] = frontend.options
              def classpath: Text = frontend.classpath
              def compiler(): dotty.tools.dotc.Compiler = frontend.compiler
              override def context(): Optional[Contexts.Context] = context0

      scala.caps.unsafe.unsafeAssumePure:
        new Warm:
          def check(code: Text, mode: Preamble.Mode, context: Optional[harlequin.Scala.Context])
          :   SourceCode =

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
                val highlight: harlequin.Highlight = highlighting(depth, featured)
                typed(harlequin.Scala.highlight(code, context)(using highlight), within)

          def compile(sources: Map[Text, Text])
          :   (Boolean, Map[Text, Data], List[Compiler.Notice]) =

            val process = compilation.compile(sources)

            val classes: Map[Text, Data] =
              process.classfiles.to[List].map { (path, data) => (path.encode, data) }.to[Map]

            (process.errors == 0, classes, process.notices)

          def context: Optional[Contexts.Context] = frontend.context
          def spent: Int = frontend.compiler.nextRunId
          def stale: Boolean = compilation.frontend.compiler ne frontend.compiler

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
    var current: Warm = warm()

    @scala.caps.unsafe.untrackedCaptures
    var capturing: Optional[Warm] = Unset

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
    def compiler(captured: Boolean): Warm =
      if captured then capturing.or(current) else current

    def holding(captured: Boolean): Map[Text, Text] = if captured then heldCapturing else held

    def hold(captured: Boolean, name: Text, key: Text): Unit =
      if captured then heldCapturing = heldCapturing + Map(name -> key)
      else held = held + Map(name -> key)

    // A compiler with runs to spare: a fresh one, with the project's sources built into it,
    // when this one's are spent, or anthology replaced it beneath us, or there is none yet.
    def room(captured: Boolean): Unit =
      def fresh(): Warm =
        val made: Warm = warm()
        built.reverse.each { (sources: Map[Text, Text]) => made.compile(sources) }
        made

      if captured then
        val spent: Boolean = capturing.lay(true) { warm => warm.stale || warm.spent >= limit }

        if spent then
          capturing = fresh()
          heldCapturing = Map()
      else if current.stale || current.spent >= limit then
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
          val (succeeded, _, _) = compiler(captured).compile(unit)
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
        val (succeeded, classes, _) = compiler(captured).compile(Map(name -> unit))
        enters = enters + Map(key -> (succeeded, classes))
        hold(captured, own, if succeeded then key else t"")
        (succeeded, classes)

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
            val checked: SourceCode = compiler(captured).check(code, mode, context)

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
                val (_, _, notices) = compiler(captured).compile(unit)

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
          val (_, classes, notices) = current.compile(sources)
          capturing.let(_.compile(sources))

          classes.each: (path, data) =>
            Filing.replace(t"$output/$path".as[Path on Linux], data)
            ()

          notices

        def context: Optional[Contexts.Context] = current.context
        def compiles: Boolean = true
        def compilations: Int = asked

    body(checker)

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
