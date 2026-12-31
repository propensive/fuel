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

import pyrocosm.McpService

// Fuel as an MCP server: the tools an agent calls to find and read a project's documentation
// — its sections and documents, each document in the form it is wanted in, the lines which
// say a word, its glossary — and the API it documents, with what the last compile found wrong;
// and the resource describing them. Every answer is a JSON value of an `Answer` type, made by
// `Answering`.
//
// The server is a service of the daemon (`McpService`), which every Fuel daemon runs from its
// start; the machine's Pyrocosm hub answers for it, and serves its tools with every other
// tool's at the one address, `http://localhost:8090/mcp`, each under Fuel's name:
// `fuel_documents`, `fuel_search`.
//
// The endpoint is the machine's and not a project's, so every tool which reads a project
// takes a `workspace`: a directory, absolute, whose project is the one with a
// `.pyrocosm/fuel/config.tel` at or above it. What is asked of the documents is answered from
// their files, as they are now, and compiles nothing; what is asked of the API is answered
// from what the daemon last compiled, if that was this project. No tool writes anything.
//
// The server is made from Pyrocosm's (`pyrocosm.McpServer`), which every tool's is: its
// session, its version, its documentation, and the four tools every daemon answers, of what
// it is and serves (`daemon`) and of its jobs (`jobs`, `job`, `cancel`).
object McpServer extends pyrocosm.McpServer(t"fuel"):
  def description: Text =
    t"The documentation of a project, as Fuel reads it: its documents, its glossary and its API"

  def release: Text = Fuel.version

  override def daemon(): pyrocosm.McpServer.Daemon = super.daemon()
  override def jobs(): List[pyrocosm.McpServer.Job] = super.jobs()
  override def job(id: Text): List[pyrocosm.McpServer.Job] = super.job(id)
  override def cancel(id: Text): Boolean = super.cancel(id)

  @tool
  @about
    ( "The documentation of the project at or above the directory `workspace`: its sections, " +
      "each with how many documents it has, the languages they are read in, how many terms " +
      "its glossary has, and whether the daemon has compiled it. Start here" )
  def corpus(workspace: Text): Answer.Corpus = Answering.corpus(workspace)

  @tool
  @about
    ( "The documents of one section of the project at or above `workspace`, each with its " +
      "path, its title and its page, in the order of their paths. `within` keeps those " +
      "beneath that directory of the section; `limit` caps how many, 200 where it is not " +
      "given; `language` reads the titles in that language" )
  def documents
    ( workspace: Text,
      section:   Text,
      within:    Optional[Text],
      limit:     Optional[Int],
      language:  Optional[Text] )
  :   Answer.Documents =

    Answering.documents(workspace, section, within, limit, language)

  @tool
  @about
    ( "One document, by its section and its path within it, in the `form` asked for: " +
      "`markdown`, as it is written, where none is given; `text`, plain; `html`, as Fuel's " +
      "site shows it; or `outline`, its headings alone. `heading` keeps the part beneath one " +
      "heading, named by its anchor or its text; `language` reads it in that language" )
  def document
    ( workspace: Text,
      section:   Text,
      path:      Text,
      form:      Optional[Text],
      heading:   Optional[Text],
      language:  Optional[Text] )
  :   Answer.Document =

    Answering.document(workspace, section, path, form, heading, language)

  @tool
  @about
    ( "The lines of the documents of the project at or above `workspace` which have every " +
      "word of `text`, in any case, each with its document, its line and the heading it is " +
      "beneath. `section` reads one section alone; `limit` caps how many, 50 where it is not " +
      "given; `language` reads the documents in that language" )
  def find
    ( workspace: Text,
      text:      Text,
      section:   Optional[Text],
      limit:     Optional[Int],
      language:  Optional[Text] )
  :   Answer.Found =

    Answering.find(workspace, text, section, limit, language)

  @tool
  @about
    ( "The glossary of the project at or above `workspace`: every term it lists, with its " +
      "definition; or the terms `term` names, by a name, a synonym or a keyword. `language` " +
      "reads it in that language" )
  def glossary(workspace: Text, term: Optional[Text], language: Optional[Text])
  :   List[Answer.Term] =

    Answering.glossary(workspace, term, language)

  @tool
  @about
    ( "The API the daemon last compiled for the project at or above `workspace`, in brief: " +
      "for each format, how many entities it has, and each package which has an entity of " +
      "the project's own or a documented one beneath it. `entity` shows one, by its address" )
  def packages(workspace: Text): Answer.Packages = Answering.packages(workspace)

  @tool
  @about
    ( "Searches the API the daemon last compiled for the project at or above `workspace`, " +
      "as `fuel search` does: `query` is names (`Text`, `gossamer.Text`), kinds (`class`, " +
      "`def`, `given`), `+Type` for what returns a type and `-Type` for what takes one. " +
      "`limit` caps the declarations answered, 20 where it is not given; `language` reads " +
      "their documentation in that language" )
  def search
    ( workspace: Text, query: Text, limit: Optional[Int], language: Optional[Text] )
  :   Answer.Results =

    Answering.search(workspace, query, limit, language)

  @tool
  @about
    ( "One entity of the API the daemon last compiled for the project at or above " +
      "`workspace`, by its address (`gossamer.Text`, `gossamer.Text#length`): its " +
      "declarations, its documentation in a line and in full, where it is declared and " +
      "documented, its page, and its members. `members` caps how many members are answered, " +
      "100 where it is not given; `language` reads its documentation in that language" )
  def entity
    ( workspace: Text, address: Text, members: Optional[Int], language: Optional[Text] )
  :   Answer.Entity =

    Answering.entity(workspace, address, members, language)

  @tool
  @about
    ( "What is wrong with the documentation of the project at or above `workspace`: the " +
      "faults of its configuration, as it is now, and every problem the daemon's last " +
      "`fuel compile` of it found, each with its code, its file and its line. Nothing is " +
      "compiled. `file` keeps the problems of the files whose paths end with it; `limit` " +
      "caps how many, 100 where it is not given" )
  def problems(workspace: Text, file: Optional[Text], limit: Optional[Int]): Answer.Problems =
    Answering.problems(workspace, file, limit)

  @resource("fuel://docs")
  @about("How to use this server: its tools, what they answer with, and what answers them")
  def docs: Text = documentation

  // The server as the daemon serves it. Its port is a setting the service declares
  // (`ui.McpPort`), so that `--mcp-port` is read where the daemon starts as `mcp-port` in a
  // configuration is.
  val service: McpService =
    unsafely:
      McpService(McpServer, fuel.ui.McpPort.default, declared = List(fuel.ui.McpPort.setting))
