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

// Excluded from the umbrella: synesthesia's `ui`, which would outrank fuel's own.
import soundness.{ui as _, *}

import codepages.utf8Codepage
import dysasymptotics.{linearAccess, linearSize}
import pyrocosm.{Block, Filing, Tool}
import pyrocosm.decodables.boolean

// The project as the settings describe it: its root (the parent of the `.pyrocosm` holding
// `fuel/config.tel`, or the invocation's directory where there is none), the classpath — the
// dependencies the project's sources, and the embedded code, are compiled against — the
// directories of documents, of the project's own sources (whose API is documented) and of the
// TEL overlays which document it, the Jiku store which holds those of them that are in its
// tree, and the imports a document's references resolve through. A relative path resolves by
// where it was written, as every Pyrocosm tool's does: against the root if a configuration
// file names it, and against the invocation's directory if a flag, a property or a variable
// does (`Tool.Project`).
object Workspace:
  // A configuration's store and its sections, as the schema has them: what `store` and
  // `section` say, each member a keyword which may be written as a child or, in this order,
  // on its parent's line.
  case class Depository(path: Text, at: List[Text] = Nil)

  case class Section
    ( name:     Text,
      path:     Text,
      language: Optional[Text] = Unset,
      metadata: Optional[Text] = Unset,
      overlay:  List[Text]     = Nil,
      glossary: List[Text]     = Nil )

  case class Sections(store: Optional[Depository] = Unset, section: List[Section] = Nil)

  // The schema of the configuration, a TEL schema document among the resources, read as
  // Pyrocosm reads one.
  val schemaResource: Text = t"fuel/config.schema.tel"
  lazy val schema: stratiform.Tels = pyrocosm.Tels.schema(schemaResource)

  // What Pyrocosm reads from a tool's configuration as a block of its own, which this schema
  // does not describe: a fault within one is not Fuel's to find.
  private val foreign: List[Text] = List(t"machine", t"credential")

  // Every fault the schema finds in a configuration, with the path of what it concerns: in any
  // setting of it, and not in its sections alone.
  def faults(tel: Tel): List[pyrocosm.Tels.Fault] =
    pyrocosm.Tels.faults(tel, schema).filter: (fault: pyrocosm.Tels.Fault) =>
      !foreign.has(fault.components.head.or(t""))

  // What the schema finds wrong with a configuration, read from the text of its file: each
  // fault a diagnostic at its line of the file, with the lines around it. A text which is not
  // TEL has none, since Pyrocosm reads such a file as no configuration at all.
  def invalid(file: Text, text: Text): List[Block] =
    import parsing.trackPositions

    safely(text.read[Tel]).lay(Nil: List[Block]): (tel: Tel) =>
      pyrocosm.Tels.diagnostics(file, tel, faults(tel), source = text)
        ( explain(tel, _), code(_) )

  // The code of what is wrong with the configuration, `↯/f.27.3.<variant>`: a fault the schema
  // finds, which carries the TEL error's own code (1); a section's name which cannot be one
  // (2); a section written in what is not a language (3); an `original` or a `translation`,
  // as a section's languages were configured, beneath no `section` (8); a `document`, as a
  // section was configured (9); two sections of one name (10); and no section at all (11).
  // The fourth to the seventh were of a `translation`, and are no longer raised: a section's
  // languages are those of the Jiku store which holds it, whose own problems have the
  // store's code (`Depot`).
  private[fuel] def bolt(variant: Int): fulminate.Bolt =
    FuelBolts(FuelBolts.client, FuelBolts.sections, variant)

  // How a section's languages, and a directory of documents, were once configured at the top
  // of the file: each is a fault the schema finds, as any keyword it does not have is, and has
  // a code of its own, since what to write in its place can be said.
  private val former: List[Text] = List(t"original", t"translation")

  private def code(fault: pyrocosm.Tels.Fault): fulminate.Bolt =
    Compounds.keywords(fault) match
      case keyword :: Nil if former.has(keyword)    => bolt(8)
      case keyword :: Nil if keyword == t"document" => bolt(9)
      case _                                        => bolt(1).carrying(fault.error.bolt)

  // What a fault the schema finds means, by the path of what it concerns: in a section or the
  // store, `section`, the section's index, and the keywords and indices beneath it; and in
  // any other setting, its keyword.
  private def explain(tel: Tel, fault: pyrocosm.Tels.Fault): Text =
    val path: List[Text] = fault.components
    val top: Text = path.head.or(t"")

    if top == t"section" || top == t"store" then sectional(tel, fault.error, path)
    else general(fault.error, path)

  // What a fault means in a setting which is not a section's or the store's.
  private def general(error: Tel.Error, path: List[Text]): Text =
    import Tel.Error.Reason

    val keywords: List[Text] = path.filter: segment => safely(segment.as[Int]).absent
    val last: Text = keywords.reverse.head.or(t"")
    val parent: Text = keywords.reverse.skip(1).head.or(t"")

    error.reason match
      case Reason.UnknownKeyword =>
        if keywords.size == 1 && former.has(last) then
          t"`$last` is no longer how a section's languages are said: they are those of the " +
            t"Jiku store which holds its documents."
        else if keywords.size == 1 && last == t"document" then
          t"`document` is no longer how a directory of documents is configured: it is a " +
            t"section, as `section guide doc`."
        else if keywords.size == 1 then
          t"`$last` is not a setting of fuel's configuration."
        else
          t"`$last` is not something a `$parent` says."

      case Reason.TooManyAtoms | Reason.AtomAtNonAssignablePos =>
        t"`$last` has more values than it takes."

      case Reason.RequiredMemberAbsent =>
        if parent == t"" then t"The configuration needs a `$last`."
        else t"A `$parent` needs a `$last`."

      // TEL says where such a fault is, which is what holds the setting, and not which
      // setting it is: the configuration itself, for one of its own.
      case Reason.NonRepeatableTooMany =>
        if last == t"" then t"A setting which is said once is said more than once."
        else t"A `$last` says more than once what it says once."

      case Reason.MembersNonContiguous =>
        val within: Text = if last == t"" then t"" else t" of a `$last`"

        t"The lines of a setting$within which is repeated follow one another, with no other " +
          t"setting between them."

      case _ =>
        t"${error.message.text}."

  // What a fault the schema finds in a section means, by the path of what it concerns:
  // `section`, the section's index, and the keywords and indices beneath it.
  private def sectional(tel: Tel, error: Tel.Error, path: List[Text]): Text =
    import Tel.Error.Reason

    val keywords: List[Text] = path.filter { segment => safely(segment.as[Int]).absent }
    val last: Text = keywords.reverse.head.or(t"")
    val parent: Text = keywords.reverse.skip(1).head.or(t"")
    val index: Int = path.skip(1).head.let { text => safely(text.as[Int]) }.or(0)

    val named: Text =
      tel.fields(t"section").to[List].at(Ordinal.zerary(index)).lay(t"a `section`"):
        (node: Tel) => t"`section ${node.atomTexts.to[List].filter(_ != t"").join(t" ")}`"

    // How a store and a section are written.
    val stored: Text = t"`store .`, with `at release=1.2.0` beneath it"

    error.reason match
      case Reason.UnknownKeyword =>
        if last == t"original" || last == t"translation" || last == t"definitive" then
          t"`$last`, of $named, is no longer how a section's languages are said: they are " +
            t"those of the Jiku store which holds its documents, as $stored, and what " +
            t"`original` held — `metadata`, `overlay`, `glossary` — is beneath the section itself"
        else if last == t"fallback" then
          t"`fallback`, of $named, is no longer said: in a Jiku store a language reads " +
            t"what nobody has translated as the language above it has it"
        else if last == t"details" then
          t"`details`, of $named, is now the section's `metadata`, as `metadata section.tel`"
        else t"`$last` is not something a `$parent` says, in $named"

      case Reason.TooManyAtoms | Reason.AtomAtNonAssignablePos =>
        if last == t"section" || parent == t"" then
          t"$named is not a section's name and its directory, perhaps with its language and " +
            t"its file, as `section guide doc en section.tel`"
        else if last == t"store" then
          t"`store` is the directory a Jiku store is in, as $stored"
        else t"a `$last` of $named has more values than it takes"

      case Reason.RequiredMemberAbsent =>
        if parent == t"section" then
          t"$named is not a section's name and its directory, as `section guide doc`"
        else if parent == t"store" then
          t"`store` does not say the directory the Jiku store is in, as $stored"
        else t"a `$parent` of $named needs a `$last`"

      case Reason.NonRepeatableTooMany =>
        t"$named says `$last` more than once"

      case _ =>
        t"${error.message.text}, in $named"

  case class Config
    ( root:      Text,
      classpath: List[Text],
      documents: List[Text],
      options:   List[Text],
      session:   Boolean        = false,
      fixtures:  Optional[Text] = Unset,
      sources:   List[Text]     = Nil,
      overlays:  List[Text]     = Nil,
      imports:   List[Text]     = Nil,
      output:    Optional[Text] = Unset,
      glossaries: List[Text]    = Nil,
      checkLinks: Boolean       = false,
      sync:       List[Sync.Target] = Nil,
      badSync:    List[Text]        = Nil,
      schemas:    List[Text]        = Nil,
      // What is wrong with how the sections and the store are configured which the schema
      // cannot say, with its code; and each section's directory with the language it is
      // written in, where that is known.
      badSections:     List[(Text, fulminate.Bolt)] = Nil,
      languages:       List[(Text, Text)]           = Nil,
      // Each section, a name and its directory.
      sections:        List[(Text, Text)]           = Nil,
      // Each section's file, by the section's directory.
      sectionFiles:    List[(Text, Text)]           = Nil,
      // The Jiku store which holds the documents within its tree, in each language.
      depot:           Optional[Depot]              = Unset,
      // What a partial compile is of: the files and directories it compiles alone, as
      // `fuel compile <path>` names them; and whether it reads only some of the languages,
      // as `--language` says. A compile of everything has neither.
      only:            List[Text]                   = Nil,
      narrowed:        Boolean                      = false,
      // What the schema finds wrong with the configuration's file, each fault a diagnostic at
      // its place: a configuration with any is not valid, and no command acts on it.
      invalid:         List[Block]                  = Nil ):

    // Whether this is a compile of a part of the documentation, which checks that part and
    // leaves the output, and what is served, as the last whole compile made them.
    def partial: Boolean = !only.nil || narrowed

    // Where a file of the documentation is read from: the store, for what is in its working
    // tree, as the language the documents are written in has it, or as another does; and
    // the filesystem for everything else. A partial compile lists only its own files there.
    def library: Library = within(whole)

    def library(tongue: Text): Library =
      within(depot.lay(Library.Disk: Library)(_.library(tongue)))

    // The library with every file listed, whatever is compiled: what a link to a document
    // outside a partial compile is checked against.
    def whole: Library = depot.lay(Library.Disk: Library)(_.library())

    private def within(library: Library): Library =
      if only.nil then library else Library.Within(library, only)

    // The same configuration, read in the languages named alone, with the language the
    // documents are written in, which every other is read against.
    def speaking(chosen: List[Text]): Config = depot.lay(this): (depot: Depot) =>
      val kept: List[(Text, Text)] = depot.languages.filter: (language: (Text, Text)) =>
        depot.original == language(0) || chosen.has(language(0)) || chosen.has(language(1))

      copy(depot = depot.copy(languages = kept), narrowed = true)

    // The languages which are read: the store's, the one the documents are written in first.
    def spoken: List[Text] = depot.lay(Nil)(_.languages.map(_(0)))

    // Whether the store has a language, named as a document's tag has it (`fr-CA`) or as
    // the store's axis does (`fr/CA`).
    def speaks(language: Text): Boolean = depot.lay(false):
      _.languages.exists { (named: (Text, Text)) => named(0) == language || named(1) == language }

    // The languages the documents are translated into: the store's, but the one they are
    // written in.
    def tongues: List[Text] = depot.lay(Nil)(_.tongues)

    // A problem of a file as a language reads it, which says so.
    def attributed(block: pyrocosm.Block, tongue: Text): pyrocosm.Block =
      depot.lay(block)(_.attributed(block, tongue))

  // What completes a path being written, from `directory`: the names beneath what is written
  // so far, with `~` for the user's home. It holds the directory's name and nothing of the
  // invocation's, which a completion's source may not close over.
  def pathnames(directory: Text): Text is Discoverable =
    import systems.javaBaseSystem
    given WorkingDirectory = () => directory
    (operand, tab) => Pathname.complete(operand, tab)

  def load(directory: Text)(using Cli, Interpreter, Configurator, Environment): Config =
    // The project the directory is in, as `Tool` finds it: its root is what every path in the
    // configuration's file resolves against, and `directory` what a path given on the command
    // line does.
    val project: Tool.Project = Fuel.project(directory)

    // A list-valued setting: the first of its sources to say anything gives the whole list,
    // so a flag replaces what the configuration lists; a file has a line for each entry, and
    // the command line separates them with `:`. Its paths resolve by where it was written.
    // A path a setting takes is completed as a pathname, from the directory the command is
    // run in, as an operand which names a file is.
    val pathnames: Text is Discoverable = Workspace.pathnames(directory)

    assemble
      ( project,
        (setting: Setting of Text) => Fuel.paths(setting, project, pathnames).map(_.encode),
        (setting: Setting of Text) => Fuel.list(setting).lay(Nil: List[Text])(_.value),
        (setting: Setting of Text) => Fuel.path(setting, project, pathnames).let(_.encode),
        ui.Session().or(false),
        ui.CheckLinks().or(false),
        Depot.open(_, _) )

  // The project at or above a directory as its configuration's file alone describes it, for
  // whoever asks outside any invocation, as the MCP server does: there is no command line, so
  // no flag, property or variable has a say, and nor has the user's own configuration, which
  // says nothing of a project's documents. `Unset` where no directory at or above it has a
  // `.pyrocosm/fuel/config.tel`. Nothing is written, and nothing compiled.
  def read(directory: Text): Optional[Config] =
    val project: Tool.Project = Fuel.project(directory)

    def listed(setting: Setting of Text): List[Text] =
      Tool.listed(project.config, setting.name).or(Nil)

    def said(setting: Text): Boolean =
      Tool.listed(project.config, setting).lay(false)(_.head != t"false")

    if project.file.absent then Unset else
      assemble
        ( project,
          (setting: Setting of Text) => listed(setting).map(project.resolve(_).encode),
          (setting: Setting of Text) => listed(setting),
          (setting: Setting of Text) => listed(setting).head.let(project.resolve(_).encode),
          said(t"session"),
          said(t"checkLinks"),
          Kept.open(_, _) )

  // The Jiku store a project was last read from outside an invocation, kept for the next to
  // ask of that project: a store is read whole when it is opened, which takes seconds where
  // it holds a thousand documents in a dozen languages, and every question an agent asks
  // would otherwise open it again. One store is kept, the last asked of, and for only as long
  // as its files are as they were: by how many they are, their sizes together, and the
  // latest any was modified, which reading the store's directory says in a fraction of the
  // time. It is held softly, so that a compile which needs the heap has it.
  private object Kept:
    private type Opened = (Optional[Depot], List[Depot.Problem])

    @scala.caps.unsafe.untrackedCaptures
    private var kept: Optional[(Text, java.lang.ref.SoftReference[Opened])] = Unset

    // What says whether the store in `home` is the one which was read: nothing, where its
    // directory cannot be read, and a store which cannot be read is not kept.
    private def stamp(home: Text): Optional[Text] =
      val tally: scala.Array[Long] = scala.Array(0L, 0L, 0L)

      val counted
      :   java.util.function.BiPredicate
            [java.nio.file.Path, java.nio.file.attribute.BasicFileAttributes] =

        (path, attributes) =>
          tally(0) += 1L
          tally(1) += attributes.nn.size
          tally(2) = tally(2).max(attributes.nn.lastModifiedTime.nn.toMillis)
          false

      try
        val root: java.nio.file.Path = java.nio.file.Path.of(home.s, ".jiku").nn
        val found = java.nio.file.Files.find(root, 64, counted).nn
        try found.count() finally found.close()
        t"${tally(0).show}:${tally(1).show}:${tally(2).show}"
      catch case error: Exception => Unset

    def open(home: Text, terms: List[Text]): Opened = synchronized:
      stamp(home).lay(Depot.open(home, terms)): (stamp: Text) =>
        val key: Text = t"$home\n${terms.join(t"\n")}\n$stamp"

        val held: Optional[Opened] =
          kept.let: (held: (Text, java.lang.ref.SoftReference[Opened])) =>
            if held(0) != key then Unset else held(1).get match
              case null           => Unset
              case opened: Opened => opened

        held.or:
          val opened: Opened = Depot.open(home, terms)
          kept = if opened(0).present then (key, java.lang.ref.SoftReference(opened)) else Unset
          opened

  // The configuration of a project, each setting read as `entries` (a list of paths, each
  // resolved by where it was written), `listed` (a list as it is written) and `path` (one
  // path, resolved) read it; `session` and `checkLinks` are read last, as they were when
  // the settings were read here; and the Jiku store it names opened as `depository` opens
  // one, by the directory it is in and the values it is read at.
  private def assemble
    ( project:    Tool.Project,
      entries:    (Setting of Text) => List[Text],
      listed:     (Setting of Text) => List[Text],
      path:       (Setting of Text) => Optional[Text],
      session:    => Boolean,
      checkLinks: => Boolean,
      depository: (Text, List[Text]) => (Optional[Depot], List[Depot.Problem]) )
  :   Config =

    val root: Text = project.root.encode

    val options: List[Text] = listed(ui.ScalacOption)
    val fixtures: Optional[Text] = path(ui.Fixtures)
    val imports: List[Text] = listed(ui.Imports)
    val output: Optional[Text] = path(ui.Output)

    // A `sync` line names a target whole — `sync github owner/repo` — which a `Setting`, reading
    // a field's first atom alone, cannot; so it is read from the configuration as `Tool` reads
    // `serve` and `port`. A line which names no target is kept, to be reported.
    val syncLines: List[List[Text]] = project.config.lay(Nil: List[List[Text]]): (tel: Tel) =>
      tel.fields(t"sync").to[List].map(_.atomTexts.to[List].filter(_ != t""))

    val sync: List[Sync.Target] = syncLines.bind { words => Sync.Target.parse(words).let(List(_)).or(Nil) }
    val badSync: List[Text] = syncLines.filter(Sync.Target.parse(_).absent).map(_.join(t" "))

    // A `section` is read from the configuration whole, to the schema: its `name` and its
    // `path`, perhaps the `language` it is written in, and its `metadata`, the file which
    // says what a reader is told of the section; and beneath it what else is found in its
    // directory, each `overlay` directory and each `glossary`. Every path is within its
    // parent's: a section's in the project's, the others in the section's. Each of these is
    // a member with a keyword, which may be written as a child, or in order on its parent's
    // line. A `store` is read so too: the directory a Jiku store is in, and beneath it
    // an `at` for the value of each axis but the language's which the documents are read at:
    //
    //     store .
    //       at release=1.2.0
    //     section guide docs
    //       metadata section.tel
    //       overlay api
    //       glossary glossary.tel
    //
    // A section whose directory is within the store's tree is read from the store,
    // in each language the store has, and is written in the first of them; any other is
    // read from the filesystem, in the one language it says, or says nothing of. What is
    // wrong with the sections is kept, to be reported; where the schema finds a fault in the
    // configuration, none is read.
    def words(tel: Tel): List[Text] = tel.atomTexts.to[List].filter(_ != t"")

    def lines(tel: Tel, keyword: Text): List[List[Text]] =
      tel.fields(keyword).to[List].map(words(_))

    // A path without its `.` and `..` segments, each `..` taking the segment before it: a
    // file is named one way, whichever way the configuration reaches it, so that a file in
    // the store's tree is known to be.
    def direct(path: Text): Text =
      val segments: List[Text] =
        path.cut(t"/").fold(List[Text]()): (done: List[Text], segment: Text) =>
          if segment == t"." || (segment == t"" && !done.nil) then done
          else if segment == t".." && !done.nil && done.last != t"" then done.keep(done.size - 1)
          else done + List(segment)

      segments.join(t"/")

    def within(directory: Text, entry: Text): Text =
      if entry.starts(t"/") then direct(entry)
      else if entry == t"." || entry == t"./" then direct(directory)
      else direct(t"$directory/$entry")

    case class Group
      ( name:       Text,
        directory:  Text,
        language:   Optional[Text],
        file:       Optional[Text],
        overlays:   List[Text],
        glossaries: List[Text] )

    // Whether a name can be a section's: it is one segment of a page's address.
    def nameable(name: Text): Boolean =
      name != t"" && !name.contains(t"/") && !name.contains(t"#")

    val form: Text = t"`section guide doc`"

    // A problem's sentence with its code.
    type Problem = (Text, fulminate.Bolt)

    // What the schema finds wrong with the configuration, from the text of its file, so that
    // each fault has its line: every fault, wherever in the file, and a misspelt setting among
    // them, which would otherwise be a setting nobody reads.
    val invalid: List[Block] = project.file.lay(Nil: List[Block]): (file: Path on Linux) =>
      Filing.text(file).lay(Nil: List[Block])(Workspace.invalid(file.encode, _))

    // The configuration as the schema reads it, where it finds no fault.
    val written: Optional[Sections] =
      if !invalid.nil then Unset else project.config.let: (tel: Tel) => safely(tel.as[Sections])

    // The store, opened, with what is wrong with it.
    val opened: (Optional[Depot], List[Problem]) =
      written.let(_.store).lay((Unset, List[Problem]())):
        (store: Depository) => depository(direct(project.resolve(store.path).encode), store.at)

    val depot: Optional[Depot] = opened(0)
    val unstored: List[Problem] = opened(1)

    // A section as it is written, made the directories and files it names; and what is wrong
    // with it which the schema cannot say. A section within the store's tree is
    // written in the store's first language, whatever it says.
    def group(section: Section): (Optional[Group], List[Problem]) =
      val written: Text = t"${section.name} ${section.path}"
      val directory: Text = direct(project.resolve(section.path).encode)

      val stored: Boolean = depot.lay(false): (depot: Depot) =>
        directory == depot.root || depot.document(directory).present

      val language: Optional[Text] =
        if stored then depot.let(_.original).or(section.language) else section.language

      val misnamed: List[Text] =
        if nameable(section.name) then Nil else
          List
            ( t"`section $written` names the section `${section.name}`, and a name is one " +
                t"segment of a page's address, so it cannot hold `/` or `#`" )

      val unspoken: List[Text] = language.lay(Nil): (language: Text) =>
        if Tongue.valid(language) then Nil else
          List
            ( t"`section $written` is written in `$language`, which is not a language, as " +
                t"`en` or `en-US`" )

      val found: Optional[Group] =
        if !misnamed.nil || !unspoken.nil then Unset else
          Group
            ( section.name, directory, language, section.metadata.let(within(directory, _)),
              section.overlay.map(within(directory, _)),
              section.glossary.map(within(directory, _)) )

      val problems: List[List[Problem]] =
        List(misnamed, unspoken).indexed.map:
          (texts: List[Text], index: Ordinal) => texts.map((_, bolt(index.n0 + 2)))

      (found, problems.bind(identity(_)))

    val read: List[(Optional[Group], List[Problem])] =
      written.lay(List[(Optional[Group], List[Problem])]())(_.section.map(group(_)))

    val groups: List[Group] = read.bind(_(0).let(List(_)).or(Nil))

    // The sections: each `section` of the configuration under its name. A directory given
    // another way — the `--document` flag, a variable — has nowhere to say more, and is the
    // section named after it, read in place of the configuration's.
    val stated: List[Text] = entries(ui.Document)

    val configured: Boolean =
      stated == project.atoms(t"document").map(project.resolve(_).encode)

    def after(root: Text): Text = fuel.Compilation.name(root)

    val sections: List[(Text, Text)] =
      if !configured then stated.map(root => (after(root), root))
      else groups.map(group => (group.name, group.directory))

    // Two sections of one name would have one address.
    val shared: List[Problem] =
      sections.map(_(0)).distinct.filter(name => sections.filter(_(0) == name).size > 1)
      . map: (name: Text) =>
          (t"more than one `section` is named `$name`: each has a name of its own", bolt(10))

    val badSections: List[Problem] = read.bind(_(1)) + unstored + shared

    val languages: List[(Text, Text)] = groups.bind: (group: Group) =>
      group.language.lay(List[(Text, Text)]()): (language: Text) =>
        List((group.directory, language))

    val sectionFiles: List[(Text, Text)] = groups.bind: (group: Group) =>
      group.file.lay(List[(Text, Text)]()) { (file: Text) => List((group.directory, file)) }

    val overlays: List[Text] = (entries(ui.Overlay) + groups.bind(_.overlays)).distinct

    Config
      ( root,
        entries(ui.Classpath),
        sections.map(_(1)),
        options,
        session,
        fixtures,
        entries(ui.Source),
        overlays,
        imports,
        output,
        (entries(ui.Glossary) + groups.bind(_.glossaries)).distinct,
        checkLinks,
        sync,
        badSync,
        entries(ui.Schema),
        badSections,
        languages,
        sections,
        sectionFiles,
        depot,
        invalid = invalid )
