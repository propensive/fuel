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

import soundness.{Query as _, *}

import dysasymptotics.linearSize
import pyrocosm.{Audience, WebService}
import pyrocosm.{Block, Control, Event, Hints, Inline, Input, Interface, Live, Panel, Tone, Tool}

// The documents and the API as the web front-end `Tool` serves from the daemon: launched once,
// for as long as the daemon lives, when a config says `serve`, and stopped by `fuel quit`. It
// is served by the machine's Pyrocosm hub, at `/fuel/` on the hub's origin (8090, or another
// port while that is taken), with no port of its own: the hub asks the daemon for each page.
// A `port` in a config serves it on that port as well, from the daemon itself.
// `fuel serve` remains the interactive way to serve it, from a terminal. Every tab has a session
// of its own, since every page has a URL of its own: `/doc/<section>/<path>` for a document,
// `/api/<entity>` for an entity.
object Dashboard:
  // The search field, one for every tab, which `handle` knows its events by.
  val searchInput: Input = Input(t"search")

  // The results of a search, as a page; or what is wrong with the query.
  def searchPage
    ( text:   Text,
      apis:   Apis                   = Server.apis,
      locale: Locale[pyrocosm.Tongue.Chrome] = pyrocosm.Tongue.english,
      terms:  Glossary               = Server.terms )
  :   List[Block] =

    given Locale[pyrocosm.Tongue.Chrome] = locale
    val api: Api = apis.primary
    val scope: Scope = Scope.document(Server.imports, Server.standard)

    Query.read(text, apis.vocabulary) match
      case error: Query.Error =>
        val message: List[Block] = List(Block.paragraph(error.message.text))
        List(Block.Notice(Tone.Warning, Inline.text(Phrases.query()), message))

      case query: Query =>
        val outcome: Search.Outcome = apis.search(query, terms, ApiPages.shown)
        ApiPages.search(apis, text, outcome, Resolver(api, scope, Unset, apis), scope, locale)

  // Where the documents on `port` are found.
  def address(port: Int): Text = Fuel.address(port)

  // Served until `stop`, as every tool's web front-end is (`WebService`): every tab has a
  // session of its own, since every page has a URL of its own, and the ticker drives each a
  // few times a second for as long as the front-end runs, which is what notices a new compile.
  // For as long as it is served, the site is announced to the other tools on the machine:
  // from when a serving starts, however it comes to — a configuration's `serve` or the
  // command — until it is stopped or ends, which the front-end says once for each; and at
  // the address it is found at, which a watch of each serving keeps the announcement to.
  // The fallback is the one `WebService` has by default, said here because that default is
  // not accepted from another build since Proscala 1.13: it is inferred a type for a request
  // whose body's capture is not the one the parameter asks for.
  val web: Tool.Web =
    WebService.prepared
      ( setup    = watch,
        fallback = (_: Unit, _: Http.Request) => Unset,
        started  = (port: Int) => fuel.Help.started(port),
        stopped  = () => fuel.Help.stopped() ):

      (_: Unit, audience: Audience) =>
        val dashboard = Dashboard(audience)
        WebService.Session(dashboard.interface, dashboard.handle, () => dashboard.tick())

  // How often a serving's announcement is made what is so, for as long as it is served: the
  // site's address is not known for good when the serving starts (`Help.watch`).
  private val settling: Duration = 1.0*Second

  private def watch(using Monitor, Probate): Unit =
    val watch: Int = fuel.Help.watch()

    async:
      snooze(settling)
      while fuel.Help.watching(watch) do snooze(settling)

    ()

  // The URL of a document: its section and its path, each segment encoded.
  def docUrl(section: Text, path: Text): Text = Doc.url(section, path)

  // A page rendered when asked for — a dependency's, or one the compile did not render — with
  // its examples highlighted alone, which takes no compiler session: each is parsed in a
  // context of its own, on the thread which asks, so a reader does not wait for a compile.
  private def render(entity: Api.Entity, apis: Apis, locale: Locale[pyrocosm.Tongue.Chrome])
  :   List[Block] =

    val api: Api = apis.of(entity)
    val standard: List[Locator] = api.format.standard(Server.standard)
    val scope: Scope = Scope.of(entity, entity.doc.let(_.imports).or(Nil), standard)
    val resolver: Resolver = Resolver(api, scope, Unset, apis)

    val scala: Embedding.ScalaCode =
      Blocks.scala(Checker.tokenized, entity.key, false, Unset, resolver)

    val tables: Tables = Tables(entity.key, resolver)
    val embeddings: List[Embedding] = List(scala, Embedding.JavaCode, tables)
    ApiPages.page(api, entity, resolver, scope, embeddings, locale)

// One tab's dashboard: the navigation of every section's documents and of the API, and the
// page its URL names, in the language of its reader's the documents are in — which a reader
// who chooses another is given another dashboard for.
final class Dashboard(audience: Audience = Audience()):
  // The languages there are, and the one this tab reads: none, where there is but one.
  private val languages: List[Text] = Server.languages
  private val tongue: Optional[Text] = audience.language(languages)

  // The corpus and the APIs as that language reads them.
  private def corpus: Optional[Corpus] = Server.corpus(tongue)
  private def apis: Apis = Server.apis(tongue)

  // The locale Fuel's own words are said in, which is the one Pyrocosm's own are
  // (`Audience#locale`): the language read, where it is one the reader would have and there
  // are words for it, else the first of the reader's there are — the documents being read in
  // a language the reader did not ask for only because they are in none they did.
  private given locale: Locale[pyrocosm.Tongue.Chrome] = audience.locale(tongue)

  // Whether the pages the compile rendered say Fuel's words as this tab does: they are
  // rendered in the language the documents are written in.
  private val rendered: Boolean =
    pyrocosm.Tongue.locale(languages.head.lay(Nil)(List(_))).language == locale.language

  // What a tab is looking at: a document, by its section and path, or an entity, by its
  // address.
  private enum Target:
    case Document(section: Text, path: Text)
    case Entity(key: Text)
    case Glossary()
    case Missing(path: Text)
    case Search(query: Text)

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var selected: Optional[Target] = Unset

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var shown: Long = -1L

  val navigation: Live[Sequence[Block]] = Live(Sequence())

  // The API search, typed into the navigation panel: a code field, so that the front-end offers
  // its completions as it does Flame's; its text is coloured by the query's grammar.
  val search: Control.Field =
    Control.Field
      ( Dashboard.searchInput,
        Control.Field.Kind.Code(pyrocosm.Language.Scala),
        notification = Control.Field.Notify.Keystrokes,
        placeholder = Phrases.searchHint() )

  val content: Live[Sequence[Block]] =
    Live(Sequence(Block.paragraph(Phrases.uncompiled())))

  // The tab's searches, done apart from the websocket's messages, so that a burst of
  // keystrokes is searched for once, as its last text, rather than at every text along the way.
  // A search which fails says so in place of its results.
  private val searches: Latest[Text] = Latest: (text: Text) =>
    val page: List[Block] =
      safely(Dashboard.searchPage(text, apis, locale, Server.terms(tongue))).or:
        List(Block.Notice(Tone.Failure, Inline.text(Phrases.search()), Nil))

    display(Target.Search(text), page)

  // A page computed apart, shown only if the tab is still showing what it was computed for:
  // a search overtaken by another keystroke, or by a move to another page, is dropped. It is
  // checked and shown under the lock `show` holds, so that a move made meanwhile is never
  // overwritten by the search it left.
  private def display(target: Target, blocks: List[Block]): Unit = synchronized:
    if selected == target then content() = blocks.to[Sequence]

  val interface: Interface =
    Interface
      ( Inline.text(t"fuel"),
        List
          ( Panel
              ( Panel.Id(t"documents"),
                Panel.Role.Navigation,
                Inline.text(Phrases.documents()),
                navigation,
                Panel.Priority.Important ),
            // The search heads the main column, the full width of it, with its results beneath.
            Panel
              ( Panel.Id(t"content"),
                Panel.Role.Primary,
                Unset,
                content,
                Panel.Priority.Essential,
                controls = List(search),
                hints = Hints(pyrocosm.hints.web.Leading) ) ),
        // Every page is read under the reader's purview, which begins as the project's imports.
        purview = Scope.purview(Server.imports),
        language = tongue,
        languages = languages )

  // The target a path names: the first document for `/`, a document, an entity, or nothing.
  private def target(path: Text): Optional[Target] =
    def decode(text: Text): Text = text.urlDecode

    if path == t"/" || path == t"" then first
    else if path.starts(t"/doc/") then
      val rest: List[Text] = path.skip(5).cut(t"/")
      val within: Text = rest.skip(1).map(decode).join(t"/")
      rest.head.let: (section: Text) => Target.Document(decode(section), within)
    else if path.starts(t"/api/") then
      apis.locate(path.skip(5)).lay(Target.Missing(path)): (entity: Api.Entity) =>
        Target.Entity(entity.address)
    else if path == t"/glossary" then
      Target.Glossary()
    else
      Target.Missing(path)

  private def first: Optional[Target] =
    corpus.let: (corpus: Corpus) =>
      corpus.sections.seek(!_.docs.nil).let: (section: Corpus.Section) =>
        section.docs.head.let: (doc: Doc) => Target.Document(section.name, doc.path)

  def handle(event: Event): Unit = event match
    // The compile shown is the one there was before the page was: a later one is another, and
    // the next beat shows it, while the beat after a page is first shown has nothing to do.
    case Event.Located(path) =>
      val edition: Long = Server.edition
      selected = target(path)
      show()
      refresh()
      shown = edition

    // Every keystroke decorates the field at once, the decoration carrying the version of the
    // text it describes, and asks for a search, which a later keystroke may overtake.
    case Event.Edited(Dashboard.searchInput, text, caret, version) =>
      val completions = apis.primary.search.completions(text, caret)

      search.decoration() =
        val tokens = Query.tokens(text, apis.vocabulary)
        Control.Field.Decoration(tokens, completions, false, version = version)

      // The navigation marks the page shown, and no search is one: from one search to the next
      // it is as it was, and is not drawn again to find that out at every keystroke.
      val searching: Boolean = selected match
        case Target.Search(_) => true
        case _                => false

      selected = if text.trim == t"" then first else Target.Search(text)
      show()
      if !searching || text.trim == t"" then refresh()

    case Event.Submitted(Dashboard.searchInput, text) =>
      search.decoration() = Control.Field.Decoration()

      if text.trim != t"" then
        selected = Target.Search(text)
        show()
        refresh()

    case _ =>
      ()

  // The serving loop's beat: a new compile replaces the navigation and re-shows the selected
  // page (or the first document, where none is selected or the selected one is gone).
  def tick(): Unit =
    val edition: Long = Server.edition

    if edition != shown then
      shown = edition

      // A page which is gone gives way to the first document; one which was never there stays
      // as it is, saying so.
      val current: Boolean = selected match
        case Target.Document(section, path) => corpus.let(_.doc(section, path)).present
        case Target.Entity(key)             => apis.entity(key).present
        case Target.Glossary()              => true
        case Target.Missing(_)              => true
        case Target.Search(_)               => true
        case _                              => false

      if !current then selected = first
      show()
      refresh()

  // The navigation is sent only where it has changed (`Live#settle`).
  private def refresh(): Unit = synchronized:
    navigation.settle(navigationBlocks().to[Sequence])

  // The selected page, shown now, unless it is a search, which is shown when it is done.
  private def show(): Unit = synchronized:
    selected.let:
      case Target.Document(section, path) =>
        // The table is taken before the corpus is, so that a compile meanwhile is not given a
        // document of the last one's; a document is kept as the sequence it is shown as, so
        // that one shown again is the very content it was.
        val documents: Memo[(Text, Text, Text), Sequence[Block]] = Server.documents

        corpus.let(_.doc(section, path)).let: (doc: Doc) =>
          content() = documents((tongue.or(t""), locale.language.code, Doc.url(section, path))):
            // A document nothing translates is shown as it is written, and says so.
            val notice: List[Block] =
              if !Server.untranslated(tongue, section, path) then Nil
              else List(Block.Notice(Tone.Info, Unset, List(Block.paragraph(Phrases.untranslated()))))

            (notice + doc.blocks + doc.problems).to[Sequence]

      case Target.Entity(key) =>
        // A page the compile did not render is rendered once, for every tab which reads it
        // so; the table is taken before the APIs are, so that a compile meanwhile is not
        // given a page of the last one's.
        val demanded: Memo[(Text, Text, Text), Sequence[Block]] = Server.demanded
        val read: Apis = apis

        val page: Sequence[Block] =
          (if rendered then Server.page(tongue, key) else Unset).or:
            demanded((tongue.or(t""), locale.language.code, key)):
              read.entity(key).let(Dashboard.render(_, read, locale)).or(Nil).to[Sequence]

        // A page with no open issues is shown as it is kept.
        val issues: List[Issue] = Server.issues(key)

        content() =
          if issues.nil then page
          else ApiPages.withIssues(page.to[List], issues, locale).to[Sequence]

      case Target.Glossary() =>
        content() = Server.glossary(tongue)

      case Target.Search(text) =>
        searches(text)

      case Target.Missing(path) =>
        val message: List[Block] = List(Block.paragraph(Phrases.noPage(path)()))
        content() = Sequence(Block.Notice(Tone.Warning, Inline.text(Phrases.notFound()), message))

  // The navigation: each section's documents, by title, then the API, the current page
  // marked.
  private def navigationBlocks(): List[Block] =
    val empty: List[Block] =
      List(Block.paragraph(Phrases.noDocuments()))

    corpus.lay(empty): (corpus: Corpus) =>
      val documents: List[Block.TreeNode] =
        corpus.sections.map: (section: Corpus.Section) =>
          val children: List[Block.TreeNode] =
            section.docs.map: (doc: Doc) =>
              val current: Boolean = selected == Target.Document(section.name, doc.path)
              val url: Text = Dashboard.docUrl(section.name, doc.path)
              val destination: Inline.Destination = Inline.Destination.Local(url)
              val label: List[Inline] = Inline.text(doc.title)
              Block.TreeNode(label, Nil, Unset, Unset, Unset, destination, current)

          Block.TreeNode(Inline.text(section.shown), children, Unset, Unset, true)

      // The glossary, after the sections, when there is one.
      val glossary: List[Block.TreeNode] =
        if Server.glossary(tongue).nil then Nil else
          val current: Boolean = selected == Target.Glossary()
          val destination: Inline.Destination = Inline.Destination.Local(t"/glossary")
          val label: List[Inline] = Inline.text(Phrases.glossary())
          List(Block.TreeNode(label, Nil, Unset, Unset, Unset, destination, current))

      val current: Optional[Api.Entity] = selected match
        case Target.Entity(address) => apis.entity(address)
        case _                      => Unset

      // Each format's entities under its own heading, the current page marked in its own.
      val apiTrees: List[Block] = apis.all.bind: (api: Api) =>
        val here: Optional[Text] = current.let: (entity: Api.Entity) =>
          if entity.format == api.format.id then entity.key else Unset

        if api.entities.nil then Nil
        else
          List
            ( Block.Heading(3, Inline.text(api.format.title())), ApiPages.tree(api, here, locale) )

      List(Block.Tree(documents + glossary)) + apiTrees
