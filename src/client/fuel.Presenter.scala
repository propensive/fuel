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
import palettes.solarizedDarkGaugePalette
import pyrocosm.{Block, Hints, Inline, Interface, Live, Manner, Panel, TerminalRenderer}
import tableStyles.thickTableStyle
import textMetrics.uniformMetric

// A presentation in a browser: its deck, compiled as `fuel show` compiles a document — fragments
// checked against the configured classpath, where there is one, or highlighted alone — in an
// interface of one panel, served until stopped.
object Presenter:
  // The port a presentation is served on unless another is said: Fuel's own, of the ports
  // the Pyrocosm tools take by default.
  val port: Int = pyrocosm.Ports.fuelPresent

  // How often a step lands when a presentation plays itself, in seconds: a stand-in for the
  // timings a presentation will read from a file.
  val interval: Double = 4.0

  // Why a presentation cannot be shown: its file, or its transcript's, cannot be read or is
  // not TEL; the transcript it is given does not cue its states, each once and in order; the alignment it
  // is to be timed by cannot be read or does not correspond to its transcript; or the aligner
  // could not be installed or run on the recording.
  enum Problem:
    case Unreadable, Incoherent, Misaligned, Unaligned

  // The transcript a presentation at `path` is given, read from `file`: with where the two do
  // not cohere. `Unset` where it is given none, and the diagnostic where the file cannot be
  // read.
  def transcript(path: Text, presentation: Presentation, file: Optional[Text])
  :   Optional[(Transcript, List[Block])] | Block =

    file.let: (file: Text) =>
      readText(file).lay[Optional[(Transcript, List[Block])] | Block](Presentation.unread(file)):
        (markdown: Text) =>
          val transcript: Transcript = Transcript.read(markdown)
          (transcript, Presentation.cohere(path, presentation, file, transcript))

  // The presentation at `path`, read and compiled, as its title and its deck, with what the
  // compile reported printed in the `manner` of the invocation's report, on the standard error;
  // or the problem, which is printed too.
  // A presentation given a transcript, the Markdown file `said`, which does not cohere with it
  // is a problem, and is not shown.
  // An `autoplay` deck is given a schedule — the times the cues of its states are spoken, from
  // `align`, a recording of the transcript read aloud (aligned by Montreal Forced Aligner,
  // which fuel installs on first use) or a forced alignment already made; or else a step every
  // `interval` seconds — and says how many steps it has.
  def prepare
    ( config:   Workspace.Config,
      path:     Text,
      autoplay: Boolean        = false,
      align:    Optional[Text] = Unset,
      said:     Optional[Text] = Unset,
      language: Optional[Text] = Unset,
      manner:   Manner         = Manner.Rich )
    (using Stdio, Environment)
  :   (Text, Block) | Problem =

    def print(blocks: List[Block]): Unit = Fuel.report(blocks, manner, TerminalRenderer())

    readText(path).lay[(Text, Block) | Problem](Problem.Unreadable): (text: Text) =>
      Presentation.read(path, text) match
        case diagnostic: Block.Diagnostic =>
          print(List(diagnostic))
          Problem.Unreadable

        case (presentation: Presentation, problems: List[Block] @unchecked) =>
          val unstyled: List[Block] = presentation.style.lay(Nil): (style: Presentation.Style) =>
            if readText(sibling(path, style.file)).present then Nil
            else List(Presentation.unstyled(path, style))

          val unscripted: List[Block] = presentation.script.lay(Nil): (script: Presentation.Script) =>
            if readText(sibling(path, script.file)).present then Nil
            else List(Presentation.unscripted(path, script))

          val unfixed: List[Block] = presentation.fixture.lay(Nil): (fixture: Presentation.Fixture) =>
            if readText(sibling(path, fixture.file)).present then Nil
            else List(Presentation.unfixed(path, fixture))

          val unseen: List[Block] = Presentation.videos(presentation).bind: (file: Text, line: Int) =>
            if onDisk(sibling(path, file)) then Nil else List(Presentation.unseen(path, line, file))

          (transcript(path, presentation, said): @unchecked) match
            case _ if !unstyled.nil || !unscripted.nil || !unseen.nil || !unfixed.nil =>
              print(problems + unstyled + unscripted + unseen + unfixed)
              Problem.Unreadable

            case unread: Block =>
              print(problems + List(unread))
              Problem.Unreadable

            case (_, faults: List[Block] @unchecked) if !faults.nil =>
              print(problems + faults)
              Problem.Incoherent

            case read =>
              val transcript: Optional[Transcript] = read match
                case (transcript: Transcript, _) => transcript
                case _                           => Unset

              val (deck, raised) = compile(config, path, presentation)
              print(problems + raised)
              val name: Text = path.cut(t"/").reverse.head.or(path)
              val title: Text = presentation.title.or(name)

              if !autoplay then (title, deck)
              else conducted(config, deck, presentation, transcript, align, language) match
                case problem: Problem => problem
                case deck: Block      => (title, deck)

  // The project's cache directory, where alignments are made and kept; `Unset` where the
  // environment names no home for one.
  private def cache(config: Workspace.Config)(using Environment): Optional[Text] =
    Fuel.projectCache(config.root).let { (cache: Path on Linux) => cache.encode }

  // A file given to `--align`: a recording, aligned to the transcript by MFA with the models of
  // the language it is in, English unless one is said (from the cache when it has been before),
  // or an alignment already made, whose language is nothing to fuel; either way, the
  // alignment's text.
  private def alignment
    ( config: Workspace.Config, transcript: Transcript, file: Text, language: Optional[Text] )
    (using Stdio, Environment)
  :   Text | Problem =

    if !onDisk(file) then
      Fuel.complain(ForcedAlignment.bolt(1), t"$file could not be read")
      Problem.Unreadable
    else if !Aligner.isAudio(file) then readText(file).or(Problem.Unreadable)
    else language.lay[Optional[Text]](Aligner.english)(Aligner.model(_)).lay[Text | Problem](unspoken(language)):
      (model: Text) => aligned(config, transcript, file, model)

  // That there is no model for the language a recording is said to be in, with those there
  // are.
  private def unspoken(language: Optional[Text])(using Stdio): Problem =
    val known: Text = Aligner.languages.map(_(0)).join(t", ")
    val wanted: Text = language.or(t"")

    Fuel.complain
      ( ForcedAlignment.bolt(9), t"there is no model to align a recording in `$wanted` with" )

    Err.println(t"fuel:   --language takes one of $known, or the name of a model of Montreal Forced Aligner's, as `english_us_arpa`")
    Problem.Unaligned

  private def aligned(config: Workspace.Config, transcript: Transcript, file: Text, model: Text)
    (using Stdio, Environment)
  :   Text | Problem =

    Aligner.home match
      case home: Aligner.Home =>
        Aligner.ensure(home, model) match
          case problem: Text =>
            val message: Text = t"Montreal Forced Aligner could not be installed: $problem"
            Fuel.complain(ForcedAlignment.bolt(2), message)
            Aligner.manual(home, model).each { (line: Text) => Err.println(t"fuel: $line") }
            Problem.Unaligned

          case _ =>
            // An alignment is made in the cache, so without one there is none.
            val nowhere: Aligner.Outcome =
              Aligner.Outcome.Failed(t"there is no cache directory to align $file in")

            val outcome: Aligner.Outcome = cache(config).lay(nowhere): (cache: Text) =>
              Aligner.align(home, file, transcript.text, cache, model)

            outcome match
              case Aligner.Outcome.Aligned(json, cached) =>
                if cached then Err.println(t"fuel: using the alignment of $file made before")
                json

              case Aligner.Outcome.Failed(message) =>
                Fuel.complain(ForcedAlignment.bolt(3), message)
                Problem.Unaligned

      case _ =>
        val message: Text = t"there is no cache directory to install Montreal Forced Aligner in"
        Fuel.complain(ForcedAlignment.bolt(4), message)
        Problem.Unaligned

  // The deck with its schedule, counted and said: its states' times in the alignment, by the
  // transcript's cues; or a step every `interval` seconds.
  private def conducted
    ( config:       Workspace.Config,
      deck:         Block,
      presentation: Presentation,
      transcript:   Optional[Transcript],
      align:        Optional[Text],
      language:     Optional[Text] )
    (using Stdio, Environment)
  :   Block | Problem =

    deck match
      case deck: Block.Deck =>
        val steps: Int = Presentation.steps(deck)
        val count: Text = steps.show

        // Each `Text | …` below is matched `@unchecked`, since the exhaustivity check does not see
        // that a `Text` case covers `Text`.
        def unsaid: Problem =
          val message: Text = t"no transcript is given with `--transcript`, which timing the presentation by an alignment needs"
          Fuel.complain(ForcedAlignment.bolt(6), message)
          Problem.Misaligned

        def timed(file: Text, transcript: Transcript): Block | Problem =
          (alignment(config, transcript, file, language): @unchecked) match
            case problem: Problem => problem
            case content: Text => (ForcedAlignment.read(content): @unchecked) match
              case problem: Text =>
                val message: Text = t"$file is not an alignment fuel can read: $problem"
                Fuel.complain(ForcedAlignment.bolt(5), message)
                Problem.Misaligned

              case words: List[ForcedAlignment.Word] @unchecked =>
                ForcedAlignment.schedule(Presentation.states(presentation), transcript, words) match
                  // Each failure is labelled with its code; a line of a difference shown
                  // beneath one, which is indented, is not.
                  case ForcedAlignment.Outcome.Failed(code, messages) =>
                    messages.each: (message: Text) =>
                      if message.starts(t" ") then Err.println(t"fuel: $message")
                      else Fuel.complain(code, message)
                    Problem.Misaligned

                  case ForcedAlignment.Outcome.Timed(schedule, comparison) =>
                    val spoken: Text = words.size.show
                    Err.println(t"fuel: autoplaying $count steps, timed by $spoken words of $file")

                    if comparison.differing > 0 then
                      val differ: Text = comparison.differing.show
                      Err.println(t"fuel: the transcript and the alignment differ in $differ words:")
                      comparison.shown.each { (hunk: Text) => Err.println(t"fuel:   $hunk") }

                    val times: Text = schedule.size.show
                    if schedule.size != steps
                    then Err.println(t"fuel: the deck has $count steps but its states give $times times")

                    Presentation.scheduled(deck, schedule)

        align match
          case file: Text =>
            transcript.lay(unsaid) { (transcript: Transcript) => timed(file, transcript) }

          case _ =>
            val decimalizer = Decimalizer(decimalPlaces = 1, exponentThreshold = Unset)
            val seconds: Text = decimalizer.decimalize(interval)
            Err.println(t"fuel: autoplaying $count steps, one every $seconds s")
            Presentation.scheduled(deck, Presentation.regular(steps, interval))

      case other =>
        other

  private def compile(config: Workspace.Config, path: Text, presentation: Presentation)
  :   (Block, List[Block]) =

    def build(checker: Checker): (Block, List[Block]) =
      // The presentation's fixture, where it names one which can be read: its path and text.
      val fixture: Optional[(Text, Text)] = presentation.fixture.let: (fixture: Presentation.Fixture) =>
        val file: Text = sibling(path, fixture.file)
        readText(file).let { (text: Text) => (file, text) }

      val scala = Blocks.scala(checker, path, config.session, fixture)
      val tables: Tables = Tables(path)
      // An image in a slide's Markdown which is an SVG file, by a path relative to the
      // presentation's, is drawn in the text as an icon; one which cannot be read is a link.
      def icon(destination: Text): Optional[Text] =
        if !destination.ends(t".svg") then Unset
        else readText(sibling(path, destination)).let(Presentation.drawing(_))

      val deck: Block = Presentation.deck(presentation, scala, Linker.none, tables, icon)
      (deck, scala.problems + tables.problems)

    val checked: Boolean = !config.classpath.nil && config.classpath.all(onDisk(_))

    if !checked then build(Checker.tokenized)
    else sheltered(Checking.session(config.classpath, config.options)(build)): _ =>
      build(Checker.tokenized)

  // The deck's interface: its title, and the deck as the one panel.
  def interface(title: Text, deck: Block): Interface =
    val content: Live[Sequence[Block]] = Live(Sequence(deck))
    val priority: Panel.Priority = Panel.Priority.Essential
    val panel: Panel = Panel(Panel.Id(t"slides"), Panel.Role.Primary, Unset, content, priority)

    // On a stage: the deck alone, filling the window and scaled to it.
    Interface(Inline.text(title), List(panel), hints = Hints(pyrocosm.hints.web.Stage))

  // A file named in a presentation, at `path`: by a path from the presentation's own
  // directory, unless it is named from the root. It may be in a directory above the
  // presentation's (`../site.css`), and is so wherever the command was run and whether or not
  // the presentation is in a project: nothing is asked but where the presentation is.
  def sibling(path: Text, file: Text): Text =
    val segments: List[Text] = path.cut(t"/")
    pyrocosm.Tool.absolute(segments.keep(segments.size - 1).join(t"/"), file).encode

  // The stylesheet the presentation at `path` names, as its text; nothing, where it names none
  // or cannot be read, which `prepare` reports.
  def styles(path: Text): Optional[Text] =
    readText(path).let: (text: Text) =>
      Presentation.read(path, text) match
        case (presentation: Presentation, _) =>
          presentation.style.let { (style: Presentation.Style) => readText(sibling(path, style.file)) }

        case _ =>
          Unset

  // The size the presentation at `path` says its slides are, where it says one.
  def size(path: Text): Optional[(Int, Int)] =
    readText(path).let: (text: Text) =>
      Presentation.read(path, text) match
        case (presentation: Presentation, _) => presentation.size
        case _                               => Unset

  // The script the presentation at `path` names, as its text, likewise.
  def scripts(path: Text): Optional[Text] =
    readText(path).let: (text: Text) =>
      Presentation.read(path, text) match
        case (presentation: Presentation, _) =>
          presentation.script.let { (script: Presentation.Script) => readText(sibling(path, script.file)) }

        case _ =>
          Unset

  // The videos the presentation at `path` shows: the path its page asks for each by, with the
  // file it is.
  def media(path: Text): List[(Text, Text)] =
    readText(path).lay(Nil): (text: Text) =>
      Presentation.read(path, text) match
        case (presentation: Presentation, _) =>
          Presentation.videos(presentation).map: (file: Text, _: Int) =>
            (t"/${Presentation.address(presentation, file)}", sibling(path, file))

        case _ =>
          Nil

  // The media type of a video, by its file's name.
  def mediaType(file: Text): Text =
    if file.ends(t".webm") then t"video/webm"
    else if file.ends(t".mp4") || file.ends(t".m4v") then t"video/mp4"
    else if file.ends(t".mov") then t"video/quicktime"
    else if file.ends(t".ogv") then t"video/ogg"
    else t"application/octet-stream"

  // A request for one of the videos, answered with its file as it then is; any other is not
  // the presentation's to answer.
  def served(media: List[(Text, Text)], target: Text): Optional[Http.Response] =
    import dysasymptotics.linearAccess
    val asked: Text = target.cut(t"?").head

    media.filter(_(0) == asked).at(Prim).let: (_: Text, file: Text) =>
      safely(file.as[Path on Linux]).let(pyrocosm.Filing.data(_)).let: (data: Data) =>
        Http.Ok
          ( List(Http.Header(t"content-type", mediaType(file)), Http.Header(t"cache-control", t"no-cache")),
            Http.Body.Fixed(data) )

  // A frontend serving the interface on the port, which `run` serves until `stop`, its pages
  // linking the presentation's own stylesheet after Pyrocosm's, and running its own script
  // after Pyrocosm's, where it has them, and its videos served at the paths its pages ask for
  // them by. It is a front-end of its own beside whatever the daemon serves
  // (`WebFrontend.transient`): the documents `fuel serve` serves stay where they are, behind
  // the machine's hub, while a presentation is shown and after it has stopped. A port of 0
  // is a free one, which `bound()` names once it is served.
  def frontend
    ( port:    Int                = 0,
      styles:  Optional[Text]     = Unset,
      scripts: Optional[Text]     = Unset,
      media:   List[(Text, Text)] = Nil )
    ( using Monitor, Probate )
  :   pyrocosm.WebFrontend =

    import webserverErrorPages.minimalErrorPage

    // The fallback reads the videos' files, and is vouched pure as the front-end itself is.
    val fallback: Http.Request -> Optional[Http.Response] =
      scala.caps.unsafe.unsafeAssumePure: (request: Http.Request) => served(media, request.target)

    pyrocosm.WebFrontend.transient(port, fallback = fallback, styles = styles, scripts = scripts)
