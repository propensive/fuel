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

// Excluded from the umbrella: `Compilation`, anthology's, which would outrank fuel's own.
import soundness.{Compilation as _, Query as _, *}

import dysasymptotics.linearSize
import pyrocosm.standardRendering.given
import pyrocosm.{Block, HtmlRenderer, Reports, TerminalRenderer, Tone}

// What the daemon tells its MCP server (`McpServer`): each tool's answer, as an `Answer` type.
// What is asked of a project's documents — its sections, a document, the lines which say a
// word, its glossary — is answered from their files as they are when it is asked, read as the
// configuration's file says and through the Jiku store where one holds them; nothing is
// compiled for it, so no fence is highlighted and no name linked unless the daemon has
// compiled that very text. What is asked of the API, and of what is wrong, is answered from
// what the daemon last compiled (`Server`), where that was this project. A question which
// cannot be answered is an `Answer.Error`, which says why. Nothing here writes anything.
object Answering:
  // How many of each thing are answered where no limit is given, and the width plain text is
  // set at.
  val documents: Int = 200
  val passages: Int = 50
  val hits: Int = 20
  val members: Int = 100
  val problems: Int = 100
  val width: Int = 100

  // The forms a document is answered in.
  val forms: List[Text] = List(t"markdown", t"text", t"html", t"outline")

  private def unanswerable(reason: Answer.Error.Reason): Nothing =
    unsafely(abort(Answer.Error(reason)))

  private def instant(millis: Long): Text = java.time.Instant.ofEpochMilli(millis).nn.toString.tt

  // The project at or above `workspace`, as its configuration's file describes it.
  private def read(workspace: Text): Workspace.Config =
    val directory: Text =
      if workspace.length > 1 && workspace.ends(t"/") then workspace.keep(workspace.length - 1)
      else workspace

    val found: Optional[Workspace.Config] =
      if !directory.starts(t"/") then Unset
      else sheltered[Optional[Workspace.Config]](Workspace.read(directory))(_ => Unset)

    found.or(unanswerable(Answer.Error.Reason.NoProject(workspace)))

  private def configuration(config: Workspace.Config): Text =
    t"${config.root}/.pyrocosm/fuel/config.tel"

  // The same, where its configuration is one Fuel acts on.
  private def project(workspace: Text): Workspace.Config =
    val config: Workspace.Config = read(workspace)

    if config.invalid.nil then config
    else unanswerable(Answer.Error.Reason.Invalid(configuration(config)))

  // The language something is read in, where it is one the documents are translated into:
  // `Unset` for the language they are written in, which is also what no `language` asks for.
  private def reading(config: Workspace.Config, language: Optional[Text]): Optional[Text] =
    language.let: (language: Text) =>
      val spoken: Optional[Text] =
        config.depot.let: (depot: Depot) =>
          depot.languages.seek: (named: (Text, Text)) =>
            named(0) == language || named(1) == language
          . let(_(0))

      val written: Boolean = config.languages.exists(_(1) == language)

      if spoken.absent && !written then unanswerable(Answer.Error.Reason.UnknownLanguage(language))
      else spoken.let { (tongue: Text) => if config.tongues.has(tongue) then tongue else Unset }

  // The configuration read in one language alone, with the one the documents are written in:
  // what is read of every language a store has — its glossaries, its sections' files — is
  // then read of those, and not of a dozen which nobody asked for.
  private def narrowed(config: Workspace.Config, tongue: Optional[Text]): Workspace.Config =
    config.speaking(tongue.lay(Nil: List[Text])(List(_)))

  private def library(config: Workspace.Config, tongue: Optional[Text]): Library =
    tongue.lay(config.library)(config.library(_))

  // The directory of a section, by its name.
  private def directory(config: Workspace.Config, section: Text): Text =
    config.sections.seek(_(0) == section).let(_(1))
    . or(unanswerable(Answer.Error.Reason.UnknownSection(section)))

  // What each section's file calls it, by the section's directory, as a language reads it.
  private def titles(config: Workspace.Config, tongue: Optional[Text]): List[(Text, Text)] =
    val (written, _, spoken) = sectionFiles(narrowed(config, tongue))
    tongue.let { (tongue: Text) => spoken.seek(_(0) == tongue).let(_(1)) }.or(written)

  // The glossary, as a language reads it.
  private def terms(config: Workspace.Config, tongue: Optional[Text]): Glossary =
    val (written, _, spoken) = glossaries(narrowed(config, tongue))
    tongue.let { (tongue: Text) => spoken.seek(_(0) == tongue).let(_(1)) }.or(written)

  // Whether the daemon's corpus and API are this project's: when it compiled them, if so.
  private def compiled(config: Workspace.Config): Optional[Text] =
    if Server.root.lay(false)(_ == config.root) then Server.compiled.let(instant(_)) else Unset

  private def apis(config: Workspace.Config, tongue: Optional[Text]): Apis =
    if compiled(config).absent then unanswerable(Answer.Error.Reason.Uncompiled(config.root))
    else Server.apis(tongue)

  // A document's Markdown, parsed: with the glossary's reference definitions after it, as a
  // compile parses it, so that `[term]` is the glossary's, unless a fence left open would
  // swallow them.
  private def parsed(text: Text, glossary: Glossary): Markdown of Layout =
    val definitions: Text = glossary.definitions

    if definitions == t"" then Parser.parse(text) else
      val extended: Markdown of Layout = Parser.parse(t"$text\n\n$definitions")

      val swallowed: Boolean = extended.children.reverse.head.lay(false): (node: Layout) =>
        node match
          case Layout.CodeBlock(_, _, content) => content.contains(definitions)
          case _                               => false

      if swallowed then Parser.parse(text) else extended

  // A document's title: its first heading, or its file's name.
  private def title(path: Text, text: Text): Text =
    Blocks.title(Blocks.of(Parser.parse(text), Nil)).or(Doc.filename(path))

  // A document as its text alone makes it, with nothing compiled: its tables set, its code
  // plain, its glossary's terms annotated, and its links those of its page.
  private def converted
    ( config: Workspace.Config, section: Text, root: Text, path: Text, markdown: Markdown of Layout,
      glossary: Glossary )
  :   List[Block] =

    val page: Blocks.Page = Blocks.Page(section, path, root, config.sections)
    val context: Blocks.Context = Blocks.Context(Linker.none, page, glossary)
    Blocks.of(markdown, List(Tables(path)), context)

  // The headings a document has at its top level, in order, each with the anchor the
  // conversion gave it and the line the Markdown has it on.
  private def outline(markdown: Markdown of Layout, blocks: List[Block]): List[Answer.Heading] =
    val lines: List[Int] = markdown.children.bind:
      case Layout.Heading(line, _, _*) => List(line.n1)
      case _                           => Nil

    def recur(blocks: List[Block], lines: List[Int]): List[Answer.Heading] = blocks match
      case Block.Heading(level, content, id) :: rest =>
        lines match
          case line :: more =>
            Answer.Heading(level, Blocks.plain(content), id.or(t""), line) :: recur(rest, more)

          case _ =>
            Nil

      case _ :: rest =>
        recur(rest, lines)

      case _ =>
        Nil

    recur(blocks, lines)

  // The headings with the anchors of those they translate, where there are as many: a link
  // to a place in a document means the same in every language (`Compilation.translated`).
  private def anchored(headings: List[Answer.Heading], original: List[Answer.Heading])
  :   List[Answer.Heading] =

    def recur(ours: List[Answer.Heading], theirs: List[Answer.Heading]): List[Answer.Heading] =
      (ours, theirs) match
        case (heading :: rest, other :: more) =>
          heading.copy(anchor = other.anchor) :: recur(rest, more)
        case _                                => Nil

    if headings.size != original.size then headings else recur(headings, original)

  // The headings of the part which begins with the `index`th, counted from zero: that heading
  // and those beneath it, as far as the next of its level or above.
  private def beneath(headings: List[Answer.Heading], index: Int): List[Answer.Heading] =
    headings.skip(index) match
      case first :: rest =>
        def recur(rest: List[Answer.Heading]): List[Answer.Heading] = rest match
          case heading :: more if heading.level > first.level => heading :: recur(more)
          case _                                              => Nil

        first :: recur(rest)

      case _ =>
        Nil

  // The blocks of the same part: from the `index`th heading at the top level as far as the
  // next of its level or above.
  private def part(blocks: List[Block], index: Int): List[Block] =
    def until(rest: List[Block], level: Int): List[Block] = rest match
      case Block.Heading(other, _, _) :: _ if other <= level => Nil
      case block :: more                                     => block :: until(more, level)
      case _                                                 => Nil

    def recur(rest: List[Block], left: Int): List[Block] = rest match
      case (heading @ Block.Heading(level, _, _)) :: more =>
        if left == 0 then heading :: until(more, level) else recur(more, left - 1)

      case _ :: more =>
        recur(more, left)

      case _ =>
        Nil

    recur(blocks, index)

  // The index of the heading a word names: by its anchor, with or without a `#`, or else by
  // its text, in any case.
  private def named(headings: List[Answer.Heading], heading: Text): Optional[Int] =
    val anchor: Text = if heading.starts(t"#") then heading.skip(1) else heading
    val sought: Text = heading.trim.lower

    def recur(rest: List[Answer.Heading], index: Int, accept: Answer.Heading => Boolean)
    :   Optional[Int] =

      rest match
        case first :: more => if accept(first) then index else recur(more, index + 1, accept)
        case _             => Unset

    recur(headings, 0, _.anchor == anchor).or(recur(headings, 0, _.title.lower == sought))

  def corpus(workspace: Text): Answer.Corpus =
    val config: Workspace.Config = project(workspace)
    val named: List[(Text, Text)] = titles(config, Unset)
    val library: Library = config.library

    val sections: List[Answer.Section] = config.sections.map: (name: Text, root: Text) =>
      Answer.Section
        ( name, named.seek(_(0) == root).let(_(1)), root, Compilation.files(root, library).size )

    val listed: Int = terms(config, Unset).terms.count(!_.unlisted)
    val when: Optional[Text] = compiled(config)

    val entities: Int =
      if when.absent then 0
      else Server.apis.all.fold(0) { (count: Int, api: Api) => count + api.entities.size }

    Answer.Corpus
      ( config.root, configuration(config), config.spoken, sections, listed, when, entities )

  def documents
    ( workspace: Text,
      section:   Text,
      within:    Optional[Text],
      limit:     Optional[Int],
      language:  Optional[Text] )
  :   Answer.Documents =

    val config: Workspace.Config = project(workspace)
    val tongue: Optional[Text] = reading(config, language)
    val root: Text = directory(config, section)
    val library: Library = this.library(config, tongue)

    // The directory the documents are kept beneath, without the `/`s around it.
    val prefix: Optional[Text] = within.let: (within: Text) =>
      within.cut(t"/").filter { (segment: Text) => segment != t"" && segment != t"." }.join(t"/")

    val files: List[Text] = Compilation.files(root, library).filter: (file: Text) =>
      prefix.lay(true): (prefix: Text) =>
        prefix == t"" || file.starts(t"$root/$prefix/") || file == t"$root/$prefix"

    val entries: List[Answer.Entry] = files.keep(limit.or(documents).max(0)).map: (file: Text) =>
      val path: Text = file.skip(root.length + 1)
      val named: Text = library.text(file).lay(Doc.filename(path))(title(path, _))
      Answer.Entry(path, named, Doc.url(section, path))

    Answer.Documents
      ( section, titles(config, tongue).seek(_(0) == root).let(_(1)), root, language, files.size,
        entries )

  def document
    ( workspace: Text,
      section:   Text,
      path:      Text,
      form:      Optional[Text],
      heading:   Optional[Text],
      language:  Optional[Text] )
  :   Answer.Document =

    val config: Workspace.Config = project(workspace)
    val tongue: Optional[Text] = reading(config, language)
    val root: Text = directory(config, section)
    val library: Library = this.library(config, tongue)
    val shape: Text = form.or(t"markdown")
    if !forms.has(shape) then unanswerable(Answer.Error.Reason.UnknownForm(shape))

    // A document is one of the section's, by its path as the section lists it: a path which
    // leads out of the section names none.
    val within: Text = if path.starts(t"/") then path.skip(1) else path
    val file: Text = t"$root/$within"
    def unknown: Nothing = unanswerable(Answer.Error.Reason.UnknownDocument(section, path))

    val text: Text =
      if !Compilation.files(root, library).has(file) then unknown
      else library.text(file).or(unknown)

    val glossary: Glossary = terms(config, tongue)
    val markdown: Markdown of Layout = parsed(text, glossary)
    val plain: List[Block] = converted(config, section, root, within, markdown, glossary)
    val own: List[Answer.Heading] = outline(markdown, plain)

    // A translation's headings keep the anchors of the text it translates.
    val headings: List[Answer.Heading] = tongue.lay(own): (tongue: Text) =>
      config.library.text(file).lay(own): (written: Text) =>
        if written == text then own else
          val theirs: Glossary = terms(config, Unset)
          val original: Markdown of Layout = parsed(written, theirs)
          val blocks: List[Block] = converted(config, section, root, within, original, theirs)
          anchored(own, outline(original, blocks))

    val index: Optional[Int] = heading.let: (heading: Text) =>
      named(headings, heading).or(unanswerable(Answer.Error.Reason.UnknownHeading(heading, path)))

    val chosen: List[Answer.Heading] = index.lay(headings)(beneath(headings, _))

    // What the daemon compiled of this very text, if it compiled this project last.
    val kept: Optional[Doc] =
      if compiled(config).absent then Unset
      else Server.corpus(tongue).let(_.doc(section, within)).let: (doc: Doc) =>
        if doc.text == text then doc else Unset

    def blocks: List[Block] =
      val whole: List[Block] = kept.lay(plain)(_.blocks)
      index.lay(whole)(part(whole, _))

    // The lines of the part, from its heading's as far as the next heading of its level or
    // above; the whole text, where no heading was asked for.
    def written: Text = chosen.head.lay(text): (first: Answer.Heading) =>
      if index.absent then text else
        val after: Optional[Answer.Heading] =
          headings.seek: (other: Answer.Heading) =>
            other.line > first.line && other.level <= first.level

        val lines: List[Text] = text.cut(t"\n").skip(first.line - 1)
        val part: List[Text] =
          after.lay(lines) { (after: Answer.Heading) => lines.keep(after.line - first.line) }

        part.join(t"\n")

    val content: Text =
      if shape == t"markdown" then written
      else if shape == t"text" then TerminalRenderer().plain(blocks, width)
      else if shape == t"html" then HtmlRenderer().blocks(blocks).show
      else t""

    val rendered: Boolean = kept.present && (shape == t"text" || shape == t"html")

    Answer.Document
      ( section, within, Blocks.title(plain).or(Doc.filename(within)), language, file,
        Doc.url(section, within), shape, index.let { _ => chosen.head.let(_.anchor) },
        content, if shape == t"outline" then chosen else Nil, rendered )

  // The text of a heading a line of Markdown is, written with `#`s.
  private def heading(line: Text): Optional[Text] =
    val trimmed: Text = line.trim

    if !trimmed.starts(t"#") then Unset else
      val rest: Text =
        val start: Optional[Ordinal] = trimmed.where { (char: Char) => char != '#' }
        start.lay(t"") { (index: Ordinal) => trimmed.skip(index.n0) }

      val level: Int = trimmed.length - rest.length
      if level > 6 || !(rest == t"" || rest.starts(t" ")) then Unset else rest.trim

  def find
    ( workspace: Text,
      text:      Text,
      section:   Optional[Text],
      limit:     Optional[Int],
      language:  Optional[Text] )
  :   Answer.Found =

    val config: Workspace.Config = project(workspace)
    val tongue: Optional[Text] = reading(config, language)
    val library: Library = this.library(config, tongue)
    val words: List[Text] = text.lower.cut(t" ").filter(_ != t"")
    if words.nil then unanswerable(Answer.Error.Reason.NoWords)
    val most: Int = limit.or(passages).max(0)

    val chosen: List[(Text, Text)] = section.lay(config.sections): (name: Text) =>
      List((name, directory(config, name)))

    // What has been found so far: how many lines, and the first of them, the latest first.
    case class Tally(count: Int, passages: List[Answer.Passage]):
      def add(passage: => Answer.Passage): Tally =
        Tally(count + 1, if count < most then passage :: passages else passages)

    def scan
      ( name: Text, path: Text, lines: List[Text], number: Int, fenced: Boolean,
        beneath: Optional[Text], tally: Tally )
    :   Tally =

      lines match
        case line :: rest =>
          val fence: Boolean = line.trim.starts(t"```") || line.trim.starts(t"~~~")
          val within: Optional[Text] =
            if fenced || fence then beneath else heading(line).or(beneath)
          val lowered: Text = line.lower

          val next: Tally =
            if !words.all(lowered.contains(_)) then tally
            else tally.add(Answer.Passage(name, path, number, within, line))

          scan(name, path, rest, number + 1, if fence then !fenced else fenced, within, next)

        case _ =>
          tally

    val files: List[(Text, Text, Text)] = chosen.bind: (name: Text, root: Text) =>
      Compilation.files(root, library).map { (file: Text) => (name, root, file) }

    val found: Tally = files.fold(Tally(0, Nil)): (tally: Tally, document: (Text, Text, Text)) =>
      val (name, root, file) = document

      library.text(file).lay(tally): (text: Text) =>
        val lowered: Text = text.lower

        if !words.all(lowered.contains(_)) then tally
        else scan(name, file.skip(root.length + 1), text.cut(t"\n"), 1, false, Unset, tally)

    Answer.Found(found.count, files.size, found.passages.reverse)

  private def term(term: Glossary.Term): Answer.Term =
    Answer.Term
      ( term.name, term.slug, term.definition, term.link, term.synonyms, term.origin, term.file,
        term.line )

  def glossary(workspace: Text, term: Optional[Text], language: Optional[Text])
  :   List[Answer.Term] =

    val config: Workspace.Config = project(workspace)
    val glossary: Glossary = terms(config, reading(config, language))

    term.lay(glossary.terms.filter(!_.unlisted).map(this.term(_))): (word: Text) =>
      val sought: Text = word.trim

      val found: List[Glossary.Term] = glossary.terms.filter: (term: Glossary.Term) =>
        term.matches(sought) || term.slug == sought

      if found.nil then unanswerable(Answer.Error.Reason.UnknownTerm(word))
      else found.map(this.term(_))

  // The keywords an entity is declared with: a type's and its companion's, each once.
  private def kind(entity: Api.Entity): Text =
    entity.declarations.map(_.kind.keyword).distinct.join(t", ")

  // A declaration as it is written, on a line; one of a format whose signatures are words, on
  // as many lines as it has.
  private def written(entity: Api.Entity, declaration: Api.Declaration, api: Api, scope: Scope)
  :   Text =

    if api.format == ScalaFormat
    then Signatures.declaration(entity.name, declaration, api, scope).map(_.text).join
    else api.format.signature(entity.name, declaration, api, scope) match
      case Block.Code(_, lines, _, _, _, _, _, _) =>
        lines.map(_.tokens.map(_.text).join).join(t"\n")
      case _                                      => entity.name

  // What an entity's documentation says of it in a line, as plain text: a reference in it is
  // resolved through the entity's own scope, so that a sigilled one reads as a name.
  private def info(entity: Api.Entity, api: Api, apis: Apis): Optional[Text] =
    entity.doc.let(_.info).let: (info: Text) =>
      val standard: List[Locator] = api.format.standard(Server.standard)
      val scope: Scope = Scope.of(entity, entity.doc.let(_.imports).or(Nil), standard)
      Blocks.plain(Blocks.inline(info, Resolver(api, scope, Unset, apis)))

  // The root an entity is at or beneath, by its key: what is before its first separator.
  private def rootOf(key: Text): Text =
    val end: Optional[Ordinal] = key.where { (char: Char) => char == '.' || char == '#' }
    end.lay(key) { (index: Ordinal) => key.keep(index.n0) }

  def packages(workspace: Text): Answer.Packages =
    val config: Workspace.Config = project(workspace)
    val apis: Apis = this.apis(config, Unset)

    val formats: List[Answer.Format] = apis.all.filter(!_.entities.nil).map: (api: Api) =>
      // For each root: how many entities are at or beneath it, how many of them are
      // documented, and how many are the project's own.
      val tallies: java.util.HashMap[Text, scala.Array[Int]] = java.util.HashMap()

      api.entities.values.to[List].each: (entity: Api.Entity) =>
        val root: Text = rootOf(entity.key)

        val tally: scala.Array[Int] = tallies.get(root) match
          case found: scala.Array[Int] =>
            found

          case _ =>
            val made: scala.Array[Int] = scala.Array(0, 0, 0)
            tallies.put(root, made)
            made

        tally(0) += 1
        if entity.doc.present then tally(1) += 1
        if entity.own then tally(2) += 1

      def tally(root: Api.Entity): scala.Array[Int] = tallies.get(root.key) match
        case found: scala.Array[Int] => found
        case _                       => scala.Array(0, 0, 0)

      val roots: List[Answer.Root] =
        api.roots.filter { (root: Api.Entity) => tally(root)(1) > 0 || tally(root)(2) > 0 }.map:
          (root: Api.Entity) =>
            val counts: scala.Array[Int] = tally(root)
            Answer.Root(root.address, kind(root), info(root, api, apis), counts(0), counts(1))

      Answer.Format
        ( api.format.id, api.entities.size, api.entities.values.count(_.own),
          api.entities.values.count(_.doc.present), roots )

    Answer.Packages(compiled(config), formats)

  def search(workspace: Text, query: Text, limit: Optional[Int], language: Optional[Text])
  :   Answer.Results =

    val config: Workspace.Config = project(workspace)
    val tongue: Optional[Text] = reading(config, language)
    val apis: Apis = this.apis(config, tongue)

    Query.read(query, apis.vocabulary) match
      case error: Query.Error =>
        val message: Text = t"${error.message.text} (at ${error.offset.show})"
        unanswerable(Answer.Error.Reason.BadQuery(message))

      case query: Query =>
        val outcome: Search.Outcome =
          apis.search(query, Server.terms(tongue), limit.or(hits).max(0))

        val scope: Scope = Scope.document(Server.imports, Server.standard)

        val found: List[Answer.Hit] = outcome.hits.map: (hit: Search.Hit) =>
          val api: Api = apis.of(hit.entity)

          Answer.Hit
            ( hit.entity.address, hit.declaration.kind.keyword,
              written(hit.entity, hit.declaration, api, scope), info(hit.entity, api, apis),
              hit.entity.url )

        Answer.Results(outcome.count, outcome.notices, outcome.terms.map(_.name), found)

  def entity(workspace: Text, address: Text, members: Optional[Int], language: Optional[Text])
  :   Answer.Entity =

    val config: Workspace.Config = project(workspace)
    val apis: Apis = this.apis(config, reading(config, language))
    val sought: Text = address.trim

    // An entity is named by its address, or by the path of its page.
    val found: Api.Entity =
      apis.entity(sought)
      . or(if sought.starts(t"/api/") then apis.locate(sought.skip(5)) else Unset)
      . or(unanswerable(Answer.Error.Reason.UnknownEntity(address)))

    val api: Api = apis.of(found)
    val scope: Scope = Scope.document(Server.imports, Server.standard)
    val prefix: Text = Api.prefix(found.format)
    val children: List[Api.Entity] = api.children(found)

    val listed: List[Answer.Member] =
      children.keep(members.or(this.members).max(0)).map: (member: Api.Entity) =>
        Answer.Member
          ( member.address, kind(member), member.declarations.map(written(member, _, api, scope)),
            info(member, api, apis) )

    val documented: Optional[Text] = found.doc.let: (entry: Api.Entry) =>
      entry.file.let: (file: Text) =>
        entry.line.lay(file) { (line: Int) => t"$file:${line.show}" }

    Answer.Entity
      ( found.address, found.name, kind(found), found.own,
        found.declarations.map(written(found, _, api, scope)), info(found, api, apis),
        found.doc.let(_.detail), documented,
        found.location.let: (location: Api.Location) =>
          t"${location.path}:${location.line.show}",
        found.url, found.parent.let { (parent: Locator) => t"$prefix${Api.key(parent)}" },
        api.forwards(found).let { (key: Text) => t"$prefix$key" },
        found.bases.map { (key: Text) => t"$prefix$key" }, found.doc.lay(Nil)(_.refer),
        found.doc.let(_.until).let(_.version), found.doc.let(_.until).let(_.replacement),
        children.size, listed )

  // A problem as an agent is told of it: a diagnostic by its parts, and anything else which
  // a compile reported as what it says.
  private def problem(block: Block): Answer.Problem = block match
    case diagnostic: Block.Diagnostic =>
      val location: Optional[Block.Location] = diagnostic.location

      Answer.Problem
        ( Reports.level(diagnostic.tone), diagnostic.code.let(_.text),
          location.let { (location: Block.Location) => location.file.or(location.path) },
          location.let(_.line), location.let(_.column), Reports.message(diagnostic) )

    case other =>
      val text: Text = TerminalRenderer().plain(List(other), width)
      Answer.Problem(t"error", Unset, Unset, Unset, Unset, text)

  def problems(workspace: Text, file: Optional[Text], limit: Optional[Int]): Answer.Problems =
    val config: Workspace.Config = read(workspace)
    val place: Text = configuration(config)

    // What is wrong with the configuration, as it is now: what its schema finds, and what is
    // wrong with its sections or its store which the schema cannot say.
    val sections: List[Block] = config.badSections.map: (reason: Text, code: fulminate.Bolt) =>
      val message: List[Block] = List(Block.paragraph(t"$reason."))
      Block.Diagnostic(Tone.Failure, Block.Location(place), message, code = code)

    val own: List[Block] = config.invalid + sections
    val when: Optional[Text] = compiled(config)
    val found: List[Block] = if when.absent then Nil else Compilation.novel(Server.problems, own)

    val all: List[Answer.Problem] =
      (own + found).map(problem(_)).filter: (problem: Answer.Problem) =>
        file.lay(true) { (file: Text) => problem.file.lay(false)(_.ends(file)) }

    val errors: Int = all.count(_.severity == t"error")

    Answer.Problems
      ( config.root, place, config.invalid.nil, when, errors, all.size - errors,
        all.keep(limit.or(problems).max(0)) )
