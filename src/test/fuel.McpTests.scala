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
import pyrocosm.{Block, Loopback, Tone}

// Tests for what an agent is told over MCP: each answer `Answering` makes of a project in a
// scratch directory — its sections, its documents in each form, the lines which say a word,
// its glossary — and of an API and its problems published as a compile publishes them; and the
// server itself (`McpServer`), asked as a client asks it, in JSON-RPC. Nothing is compiled.
object McpTests extends Suite(m"Fuel MCP tests"):
  private val configuration: Text = List(
    t"tel 1.0",
    t"",
    t"section guide docs",
    t"  metadata section.tel",
    t"  glossary glossary.tel",
    t"",
    t"section notes notes",
    t"").join(t"\n")

  private val glossary: Text = List(
    t"tel 1.0",
    t"",
    t"define fence",
    t"  synonym  fenced block",
    t"  definition  A block of code, between two lines of backticks.",
    t"",
    t"define preamble",
    t"  definition  The TEL at the start of a fence.",
    t"").join(t"\n")

  private val intro: Text = List(
    t"# Getting started",
    t"",
    t"Some *prose* about a [fence], with `inline code`.",
    t"",
    t"## Set up",
    t"",
    t"Install the Otter first.",
    t"",
    t"```sh",
    t"# not a heading",
    t"make run",
    t"```",
    t"",
    t"### Details",
    t"",
    t"The fine print.",
    t"",
    t"## Usage",
    t"",
    t"Run it, and feed the otter.",
    t"").join(t"\n")

  // A project in a scratch directory, with two sections, a glossary and a section's file:
  // `block` is given its root.
  private def project[result](configuration: Text)(block: Text => result): result =
    val root: Text = Tests.scratch(t"fuel-mcp")
    Tests.writeFile(t"$root/.pyrocosm/fuel/config.tel", configuration)
    Tests.writeFile(t"$root/docs/section.tel", t"title  User guide\n")
    Tests.writeFile(t"$root/docs/glossary.tel", glossary)
    Tests.writeFile(t"$root/docs/intro.md", intro)
    Tests.writeFile(t"$root/docs/deep/more.md", t"# More\n\nA line about otters.\n")
    Tests.writeFile(t"$root/notes/todo.md", t"just a line about an otter\n")
    block(root)

  // The code of the error a question is refused with, or nothing if it is answered.
  private def refused(question: => Any): Text =
    try
      question
      t""
    catch case error: Answer.Error => error.bolt.text

  private val documented: Api.Entity =
    Api.Entity
      ( Locator(t"sample"),
        t"Doc",
        true,
        template = Api.Declaration(Api.Kind.Class),
        members  = List(t"sample.Doc#title"),
        location = Api.Location(t"src/sample.scala", 7),
        doc      = Api.Entry
                     ( info   = t"one *Markdown* document, as `#Doc` keeps it",
                       detail = t"A document is **compiled**.",
                       file   = t"doc/api/sample.tel",
                       line   = 3 ) )

  private val member: Api.Entity =
    Api.Entity
      ( Locator(Locator(t"sample"), t"Doc", true),
        t"title",
        true,
        definition = Api.Declaration(Api.Kind.Def),
        doc        = Api.Entry(info = t"the first heading") )

  private val root: Api.Entity =
    Api.Entity
      ( Unset, t"sample", true, Api.Declaration(Api.Kind.Package), members = List(t"sample.Doc") )

  private val elsewhere: Api.Entity =
    Api.Entity(Unset, t"other", false, Api.Declaration(Api.Kind.Package))

  private val api: Api =
    Api
      ( Map
          ( root.key -> root, documented.key -> documented, member.key -> member,
            elsewhere.key -> elsewhere ) )

  // The project at `root` as a compile of it publishes it: its documents, the API, and one
  // problem the compile found.
  private def publish(root: Text): Unit =
    val doc: Doc = Doc.parse(t"intro.md", intro, section = t"guide")
    val corpus: Corpus = Corpus(List(Corpus.Section(t"guide", t"$root/docs", List(doc))))
    val message: List[Block] = List(Block.paragraph(t"This link leads nowhere."))
    val location: Block.Location = Block.Location(t"$root/docs/intro.md", 3, 5)
    val code: fulminate.Bolt = FuelBolts(FuelBolts.api, FuelBolts.link, 1)
    val problem: Block = Block.Diagnostic(Tone.Failure, location, message, code = code)
    Server.publish(corpus, api, root = root, problems = List(problem))

  // A request to the server, as a client would POST it, answered in-process.
  private def post(session: Optional[Text], body: Text): Optional[Http.Response] =
    val headers: List[Http.Header] =
      List
        ( Http.Header(t"content-type", t"application/json"),
          Http.Header(t"accept", t"application/json, text/event-stream") ) +
        session.lay(Nil: List[Http.Header]): id => List(Http.Header(t"mcp-session-id", id))

    val request: Http.Request =
      Http.Request
        ( Http.Post, 1.1, Loopback.loopback, t"/mcp", headers, Loopback.spring(body.in[Data]) )

    McpServer.service.answer(request)

  private def rpc(id: Int, method: Text, params: Text): Text =
    t"""{"jsonrpc":"2.0","id":$id,"method":"$method","params":$params}"""

  private def call(session: Optional[Text], id: Int, tool: Text, arguments: Text): Text =
    post(session, rpc(id, t"tools/call", t"""{"name":"$tool","arguments":$arguments}"""))
    . let(Loopback.text(_)).or(t"")

  def run(): Unit =
    suite(m"The documents"):
      test(m"a project's sections are told, each with its title and how much it has"):
        project(configuration): root =>
          Server.publish(Corpus(Nil))
          val corpus: Answer.Corpus = Answering.corpus(t"$root/docs/deep")

          ( corpus.root == root, corpus.sections.map(_.name), corpus.sections.map(_.title),
            corpus.sections.map(_.documents), corpus.sections.map(_.directory == t"$root/docs"),
            corpus.terms, corpus.languages, corpus.compiled, corpus.entities )

      . assert:
          _ == ( true, List(t"guide", t"notes"), List(t"User guide", Unset), List(2, 1),
                 List(true, false), 2, Nil, Unset, 0 )

      test(m"a section's documents are listed, each with its title and its page"):
        project(configuration): root =>
          val guide: Answer.Documents = Answering.documents(root, t"guide", Unset, Unset, Unset)
          val notes: Answer.Documents = Answering.documents(root, t"notes", Unset, Unset, Unset)

          ( guide.title, guide.count, guide.documents.map(_.path), guide.documents.map(_.title),
            guide.documents.map(_.url), notes.documents.map(_.title) )

      . assert:
          _ == ( t"User guide", 2, List(t"deep/more.md", t"intro.md"),
                 List(t"More", t"Getting started"),
                 List(t"/doc/guide/deep/more.md", t"/doc/guide/intro.md"), List(t"todo") )

      test(m"a listing is kept to a directory, and to as many as are asked for"):
        project(configuration): root =>
          val deep: Answer.Documents = Answering.documents(root, t"guide", t"/deep/", Unset, Unset)
          val one: Answer.Documents = Answering.documents(root, t"guide", Unset, 1, Unset)
          (deep.count, deep.documents.map(_.path), one.count, one.documents.map(_.path))

      . assert(_ == (1, List(t"deep/more.md"), 2, List(t"deep/more.md")))

      test(m"a document is answered as it is written, where no form is asked for"):
        project(configuration): root =>
          val read: Answer.Document =
            Answering.document(root, t"guide", t"intro.md", Unset, Unset, Unset)

          ( read.content == intro, read.form, read.title, read.url, read.file == t"$root/docs/intro.md",
            read.outline, read.compiled )

      . assert(_ == (true, t"markdown", t"Getting started", t"/doc/guide/intro.md", true, Nil, false))

      test(m"a document's outline is its headings, each with its anchor and its line"):
        project(configuration): root =>
          val read: Answer.Document =
            Answering.document(root, t"guide", t"intro.md", t"outline", Unset, Unset)

          ( read.content,
            read.outline.map { heading => (heading.level, heading.title, heading.anchor, heading.line) } )

      . assert:
          _ == ( t"",
                 List
                   ( (1, t"Getting started", t"getting-started", 1), (2, t"Set up", t"set-up", 5),
                     (3, t"Details", t"details", 14), (2, t"Usage", t"usage", 18) ) )

      test(m"the part beneath a heading is answered alone, named by its anchor or its text"):
        project(configuration): root =>
          def part(heading: Text, form: Text): Answer.Document =
            Answering.document(root, t"guide", t"intro.md", form, heading, Unset)

          val written: Answer.Document = part(t"set-up", t"markdown")
          val named: Answer.Document = part(t"SET UP", t"markdown")
          val last: Answer.Document = part(t"#usage", t"markdown")

          ( written.content.starts(t"## Set up\n"), written.content.contains(t"### Details"),
            written.content.contains(t"Usage"), written.content == named.content, written.heading,
            last.content, part(t"set-up", t"outline").outline.map(_.anchor),
            part(t"set-up", t"text").content.contains(t"Run it") )

      . assert:
          _ == ( true, true, false, true, t"set-up", t"## Usage\n\nRun it, and feed the otter.\n",
                 List(t"set-up", t"details"), false )

      test(m"a document is answered as plain text, and as the HTML of its blocks"):
        project(configuration): root =>
          def read(form: Text): Text =
            Answering.document(root, t"guide", t"intro.md", form, Unset, Unset).content

          val plain: Text = read(t"text")
          val html: Text = read(t"html")

          ( plain.contains(t"Getting started"), plain.contains(t"*prose*"), plain.contains(t"make run"),
            plain.contains(t"<"), html.contains(t"<h1"), html.contains(t"getting-started"),
            html.contains(t"make run"), html.contains(t"A block of code") )

      . assert(_ == (true, false, true, false, true, true, true, true))

      test(m"what cannot be answered of a document is refused, each with its code"):
        project(configuration): root =>
          def read(section: Text, path: Text, form: Optional[Text], heading: Optional[Text]): Any =
            Answering.document(root, section, path, form, heading, Unset)

          ( refused(read(t"manual", t"intro.md", Unset, Unset)),
            refused(read(t"guide", t"nonesuch.md", Unset, Unset)),
            refused(read(t"guide", t"../notes/todo.md", Unset, Unset)),
            refused(read(t"guide", t"section.tel", Unset, Unset)),
            refused(read(t"guide", t"intro.md", Unset, t"nonesuch")),
            refused(read(t"guide", t"intro.md", t"pdf", Unset)),
            refused(Answering.document(root, t"guide", t"intro.md", Unset, Unset, t"fr")),
            refused(Answering.documents(root, t"manual", Unset, Unset, Unset)) )

      . assert:
          _ == ( t"↯/f.27.10.3", t"↯/f.27.10.4", t"↯/f.27.10.4", t"↯/f.27.10.4", t"↯/f.27.10.5",
                 t"↯/f.27.10.6", t"↯/f.27.10.7", t"↯/f.27.10.3" )

      test(m"a directory in no project is refused, whatever is asked of it"):
        val bare: Text = Tests.scratch(t"fuel-mcp-bare")

        ( refused(Answering.corpus(bare)), refused(Answering.corpus(t"relative/path")),
          refused(Answering.glossary(bare, Unset, Unset)),
          refused(Answering.problems(bare, Unset, Unset)) )

      . assert(_ == (t"↯/f.27.10.1", t"↯/f.27.10.1", t"↯/f.27.10.1", t"↯/f.27.10.1"))

      test(m"the lines which have every word are found, in any case, beneath their headings"):
        project(configuration): root =>
          val found: Answer.Found = Answering.find(root, t"OTTER the", Unset, Unset, Unset)

          ( found.count, found.documents,
            found.passages.map { passage => (passage.section, passage.path, passage.line) },
            found.passages.map(_.heading), found.passages.map(_.text).head )

      . assert:
          _ == ( 2, 3, List((t"guide", t"intro.md", 7), (t"guide", t"intro.md", 20)),
                 List(t"Set up", t"Usage"), t"Install the Otter first." )

      test(m"a search of the prose is kept to a section, and to as many lines as are asked for"):
        project(configuration): root =>
          val notes: Answer.Found = Answering.find(root, t"otter", t"notes", Unset, Unset)
          val one: Answer.Found = Answering.find(root, t"otter", Unset, 1, Unset)
          val fenced: Answer.Found = Answering.find(root, t"make run", Unset, Unset, Unset)

          ( notes.passages.map(_.path), notes.passages.map(_.heading), one.count,
            one.passages.map(_.path), fenced.passages.map(_.heading), refused(Answering.find(root, t" ", Unset, Unset, Unset)) )

      . assert:
          _ == ( List(t"todo.md"), List(Unset), 4, List(t"deep/more.md"), List(t"Set up"),
                 t"↯/f.27.10.12" )

      test(m"the glossary's terms are told, or the one a name or a synonym names"):
        project(configuration): root =>
          val all: List[Answer.Term] = Answering.glossary(root, Unset, Unset)
          val one: List[Answer.Term] = Answering.glossary(root, t"Fenced Block", Unset)

          ( all.map(_.name), one.map(_.name), one.map(_.anchor), one.map(_.synonyms),
            one.map(_.definition), one.map(_.line), refused(Answering.glossary(root, t"monad", Unset)) )

      . assert:
          _ == ( List(t"fence", t"preamble"), List(t"fence"), List(t"fence"),
                 List(List(t"fenced block")),
                 List(t"A block of code, between two lines of backticks."), List(3),
                 t"↯/f.27.10.10" )

      test(m"a configuration with a fault is refused, and its faults are the problems"):
        project(t"tel 1.0\n\nsection guide docs\nclasspth a.jar\n"): root =>
          val problems: Answer.Problems = Answering.problems(root, Unset, Unset)

          ( refused(Answering.corpus(root)), refused(Answering.documents(root, t"guide", Unset, Unset, Unset)),
            problems.valid, problems.errors, problems.compiled,
            problems.problems.map(_.line), problems.problems.map(_.code.lay(false)(_.starts(t"↯/f.27.3.1"))),
            problems.problems.map(_.file == problems.configuration) )

      . assert:
          _ == (t"↯/f.27.10.2", t"↯/f.27.10.2", false, 1, Unset, List(4), List(true), List(true))

      test(m"nothing is written to a project by asking of it"):
        project(configuration): root =>
          val before: List[Text] = Library.Disk.files(root, t"")
          Answering.corpus(root)
          Answering.documents(root, t"guide", Unset, Unset, Unset)
          Answering.document(root, t"guide", t"intro.md", t"html", Unset, Unset)
          Answering.find(root, t"otter", Unset, Unset, Unset)
          Answering.glossary(root, Unset, Unset)
          Answering.problems(root, Unset, Unset)
          (before.size, Library.Disk.files(root, t"") == before)

      . assert(_ == (6, true))

    suite(m"What was compiled"):
      test(m"a project the daemon has not compiled has no API to ask of"):
        project(configuration): root =>
          Server.publish(Corpus(Nil), api, root = t"$root/elsewhere")

          ( refused(Answering.packages(root)), refused(Answering.search(root, t"Doc", Unset, Unset)),
            refused(Answering.entity(root, t"sample.Doc", Unset, Unset)),
            Answering.problems(root, Unset, Unset).compiled,
            Answering.problems(root, Unset, Unset).problems )

      . assert(_ == (t"↯/f.27.10.8", t"↯/f.27.10.8", t"↯/f.27.10.8", Unset, Nil))

      test(m"the packages of a compiled project are those with something of its own or documented"):
        project(configuration): root =>
          publish(root)
          val packages: Answer.Packages = Answering.packages(root)
          val corpus: Answer.Corpus = Answering.corpus(root)

          ( packages.compiled.present, corpus.compiled == packages.compiled, corpus.entities,
            packages.formats.map(_.format), packages.formats.map(_.entities),
            packages.formats.map(_.own), packages.formats.map(_.documented),
            packages.formats.bind(_.roots).map { root => (root.address, root.kind, root.entities, root.documented) } )

      . assert:
          _ == ( true, true, 4, List(t"scala"), List(4), List(3), List(2),
                 List((t"sample", t"package", 3, 2)) )

      test(m"the API is searched as `fuel search` searches it"):
        project(configuration): root =>
          publish(root)
          val results: Answer.Results = Answering.search(root, t"Doc", Unset, Unset)

          ( results.count, results.hits.map(_.address), results.hits.map(_.kind),
            results.hits.map(_.signature.contains(t"Doc")), results.hits.map(_.info),
            results.hits.map(_.url), refused(Answering.search(root, t"+List[Int", Unset, Unset)) )

      . assert:
          _ == ( 1, List(t"sample.Doc"), List(t"class"), List(true),
                 List(t"one Markdown document, as Doc keeps it"), List(t"/api/sample.Doc"),
                 t"↯/f.27.10.11" )

      test(m"an entity is told with its documentation, its places and its members"):
        project(configuration): root =>
          publish(root)
          val entity: Answer.Entity = Answering.entity(root, t"sample.Doc", Unset, Unset)
          val paged: Answer.Entity = Answering.entity(root, t"/api/sample.Doc", 0, Unset)

          ( entity.kind, entity.own, entity.info, entity.detail, entity.documented, entity.source,
            entity.url, entity.parent, entity.count, entity.members.map(_.address),
            entity.members.map(_.kind), entity.members.map(_.info), paged.address, paged.count,
            paged.members, refused(Answering.entity(root, t"sample.Nonesuch", Unset, Unset)) )

      . assert:
          _ == ( t"class", true, t"one Markdown document, as Doc keeps it",
                 t"A document is **compiled**.", t"doc/api/sample.tel:3", t"src/sample.scala:7",
                 t"/api/sample.Doc", t"sample", 1, List(t"sample.Doc#title"), List(t"def"),
                 List(t"the first heading"), t"sample.Doc", 1, Nil, t"↯/f.27.10.9" )

      test(m"the problems of the last compile are told, each with its code and its place"):
        project(configuration): root =>
          publish(root)
          val problems: Answer.Problems = Answering.problems(root, Unset, Unset)
          val none: Answer.Problems = Answering.problems(root, t"more.md", Unset)
          val capped: Answer.Problems = Answering.problems(root, t"intro.md", 0)

          ( problems.valid, problems.compiled.present, problems.errors, problems.warnings,
            problems.problems.map { problem => (problem.severity, problem.code, problem.line, problem.column) },
            problems.problems.map(_.file == t"$root/docs/intro.md"),
            problems.problems.map(_.message), none.errors, capped.errors, capped.problems )

      . assert:
          _ == ( true, true, 1, 0, List((t"error", t"↯/f.26.3.1", 3, 5)), List(true),
                 List(t"This link leads nowhere."), 0, 1, Nil )

      test(m"a document is rendered from what was compiled only while its text is the same"):
        project(configuration): root =>
          publish(root)
          def read(form: Text): Answer.Document =
            Answering.document(root, t"guide", t"intro.md", form, Unset, Unset)

          val compiled: (Boolean, Boolean) = (read(t"html").compiled, read(t"markdown").compiled)
          Tests.writeFile(t"$root/docs/intro.md", t"$intro\nAnd more.\n")
          (compiled, read(t"html").compiled, read(t"html").content.contains(t"And more."))

      . assert(_ == ((true, false), false, true))

    suite(m"The server"):
      val client: Text = t"""{"name":"test","version":"0"}"""

      val versioned: Text =
        t"""{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":$client}"""

      val opened: Optional[Http.Response] = post(Unset, rpc(1, t"initialize", versioned))

      val session: Optional[Text] =
        opened.let(_.textHeaders.seek(_.key.lower == t"mcp-session-id").let(_.value)).or(Unset)

      def listing: Text = post(session, rpc(2, t"tools/list", t"{}")).let(Loopback.text(_)).or(t"")

      test(m"a session is opened, with the server named"):
        (session.present, opened.let(Loopback.text(_)).let(_.contains(t""""fuel"""")))

      . assert(_ == (true, true))

      test(m"every tool is listed"):
        val listed: Text = listing

        List
          ( t"corpus", t"documents", t"document", t"find", t"glossary", t"packages", t"search",
            t"entity", t"problems", t"daemon", t"jobs", t"job", t"cancel" )
        . filter { tool => !listed.contains(t""""name": "$tool"""") }

      . assert(_ == Nil)

      test(m"the tools are listed in few enough words to be read whenever a client connects"):
        listing.length < 60000

      . assert(_ == true)

      test(m"a tool is called with its optional parameters left out"):
        project(configuration): root =>
          val arguments: Text = t"""{"workspace":"$root","section":"guide","path":"intro.md"}"""
          val answer: Text = call(session, 3, t"document", arguments)
          (answer.contains(t"Getting started"), answer.contains(t"isError"))

      . assert(_ == (true, false))

      test(m"a tool is called with its optional parameters given"):
        project(configuration): root =>
          val arguments: Text =
            t"""{"workspace":"$root","section":"guide","path":"intro.md","form":"outline","heading":"usage"}"""

          val answer: Text = call(session, 4, t"document", arguments)
          (answer.contains(t"usage"), answer.contains(t"set-up"), answer.contains(t"isError"))

      . assert(_ == (true, false, false))

      test(m"a tool which cannot answer says why, after its code"):
        project(configuration): root =>
          val arguments: Text = t"""{"workspace":"$root","section":"guide","path":"nonesuch.md"}"""
          val answer: Text = call(session, 5, t"document", arguments)

          ( answer.contains(t"isError"), answer.contains(t"↯/f.27.10.4"),
            answer.contains(t"the section guide has no document nonesuch.md") )

      . assert(_ == (true, true, true))

      test(m"the documentation is a resource"):
        post(session, rpc(6, t"resources/read", t"""{"uri":"fuel://docs"}"""))
        . let(Loopback.text(_)).let(_.contains(t"Fuel's MCP server"))

      . assert(_ == true)
