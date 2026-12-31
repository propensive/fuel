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

// The JSON an agent sees: the types the MCP server's tools answer with (`McpServer`), each
// made by `Answering` of a project's documentation as its files have it, and of what the
// daemon last compiled of it. An instant is ISO 8601 text in UTC. The texts which are
// vocabularies are Fuel's own words: a document's `form` is `markdown`, `text`, `html` or
// `outline`; a problem's `severity` is `error`, `warning` or `note`.
//
// It is `Answer` and not `Api`, as the other tools call theirs, since `Api` here is the model
// of the code a project documents.
object Answer:
  // What a tool says when it cannot answer: ↯/f.27.10, with a variant for each reason. The
  // message is the whole explanation, and says what to ask instead.
  object Error:
    object Reason:
      given communicable: Reason is Communicable =
        case NoProject(workspace) =>
          m"there is no .pyrocosm/fuel/config.tel at or above $workspace"

        case Invalid(file) =>
          m"the configuration $file has faults, which `problems` lists"

        case UnknownSection(name) =>
          m"the project has no section $name; `corpus` lists its sections"

        case UnknownDocument(section, path) =>
          m"the section $section has no document $path; `documents` lists those it has"

        case UnknownHeading(heading, path) =>
          m"$path has no heading $heading; its `outline` form lists its headings"

        case UnknownForm(form) =>
          m"$form is not a form of a document: it is `markdown`, `text`, `html` or `outline`"

        case UnknownLanguage(language) =>
          m"the documents are not read in $language; `corpus` lists their languages"

        case Uncompiled(root) =>
          m"the daemon has not compiled the documentation of $root, so it has no API of it: " +
            m"run `fuel compile` there"

        case UnknownEntity(address) =>
          m"the API has no entity $address; `search` finds one by its name"

        case UnknownTerm(term) =>
          m"the glossary has no term $term; `glossary` without a term lists them"

        case BadQuery(message) =>
          m"the query is not one a search can read: $message"

        case NoWords =>
          m"no word was given to find"

    enum Reason(val number: Int):
      case NoProject(workspace: Text)                  extends Reason(1)
      case Invalid(file: Text)                         extends Reason(2)
      case UnknownSection(name: Text)                  extends Reason(3)
      case UnknownDocument(section: Text, path: Text)  extends Reason(4)
      case UnknownHeading(heading: Text, path: Text)   extends Reason(5)
      case UnknownForm(form: Text)                     extends Reason(6)
      case UnknownLanguage(language: Text)             extends Reason(7)
      case Uncompiled(root: Text)                      extends Reason(8)
      case UnknownEntity(address: Text)                extends Reason(9)
      case UnknownTerm(term: Text)                     extends Reason(10)
      case BadQuery(message: Text)                     extends Reason(11)
      case NoWords                                     extends Reason(12)

  case class Error(reason: Error.Reason)(using Diagnostics)
  extends fulminate.Error(m"$reason"):
    override def bolt: fulminate.Bolt =
      FuelBolts(FuelBolts.client, FuelBolts.unanswerable, reason.number)

  // The descriptions too long for a line of their own, for the `@memo`s below to name.
  private[fuel] val compiledMemo: Text =
    t"when the daemon last compiled the whole of the project's documentation; absent where " +
      t"it has not, or has compiled another project since"

  private[fuel] val renderedMemo: Text =
    t"whether `content` was rendered from what the daemon last compiled of this text, its " +
      t"code highlighted and its names linked, and not from the text alone, its code plain"

  private[fuel] val contentMemo: Text =
    t"the document, or the part of it beneath `heading`, in the form asked for; empty, for " +
      t"an outline"

  private[fuel] val addressMemo: Text =
    t"the entity's address, which `entity` takes, as `gossamer.Text#length`"

  case class Section
    ( @memo(t"the section's name, which `documents` and `document` are given")
      name: Text,
      @memo(t"what a reader is told the section is called, where its file says")
      title: Optional[Text],
      @memo(t"the directory its documents are beneath")
      directory: Text,
      @memo(t"how many documents it has")
      documents: Int )

  case class Corpus
    ( @memo(t"the project's root, which has `.pyrocosm` in it")
      root: Text,
      @memo(t"the configuration which was read")
      configuration: Text,
      @memo(t"the languages the documents are read in, the one they are written in first; " +
          t"none, where they are in no Jiku store, and so in one language")
      languages: List[Text],
      @memo(t"each section of the documents")
      sections: List[Section],
      @memo(t"how many terms the glossary lists")
      terms: Int,
      @memo(compiledMemo)
      compiled: Optional[Text],
      @memo(t"how many entities the compiled API has, of every format; 0 where there is none")
      entities: Int )

  case class Entry
    ( @memo(t"the document's path within its section, which `document` is given")
      path: Text,
      @memo(t"the document's title: its first heading, or its file's name where it has none")
      title: Text,
      @memo(t"the path of the document's page on Fuel's site")
      url: Text )

  case class Documents
    ( @memo(t"the section's name")
      section: Text,
      @memo(t"what a reader is told the section is called, where its file says")
      title: Optional[Text],
      @memo(t"the directory the documents are beneath")
      directory: Text,
      @memo(t"the language the titles are read in, where one was asked for")
      language: Optional[Text],
      @memo(t"how many documents the section has, beneath `within` where that was given")
      count: Int,
      @memo(t"the documents, in the order of their paths, as many as `limit` allows")
      documents: List[Entry] )

  case class Heading
    ( @memo(t"the heading's level, from 1")
      level: Int,
      @memo(t"the heading's text")
      title: Text,
      @memo(t"the heading's anchor on its page, which `document` takes as `heading`")
      anchor: Text,
      @memo(t"the line of the document the heading is on, from 1")
      line: Int )

  case class Document
    ( @memo(t"the document's section")
      section: Text,
      @memo(t"the document's path within its section")
      path: Text,
      @memo(t"the document's title")
      title: Text,
      @memo(t"the language it is read in, where one was asked for")
      language: Optional[Text],
      @memo(t"the file the document is written in")
      file: Text,
      @memo(t"the path of the document's page on Fuel's site")
      url: Text,
      @memo(t"the form `content` is in: `markdown`, `text`, `html` or `outline`")
      form: Text,
      @memo(t"the anchor of the heading whose part this is, where one was asked for")
      heading: Optional[Text],
      @memo(contentMemo)
      content: Text,
      @memo(t"the headings of the document, or of the part, for the form `outline`")
      outline: List[Heading],
      @memo(renderedMemo)
      compiled: Boolean )

  case class Passage
    ( @memo(t"the section of the document the line is in")
      section: Text,
      @memo(t"the document's path within its section")
      path: Text,
      @memo(t"the line's number in the document, from 1")
      line: Int,
      @memo(t"the heading the line is beneath, as it is written; absent before the first")
      heading: Optional[Text],
      @memo(t"the line, as it is written")
      text: Text )

  case class Found
    ( @memo(t"how many lines have every word")
      count: Int,
      @memo(t"how many documents were read")
      documents: Int,
      @memo(t"the lines, in the order of their sections and documents, as many as `limit` allows")
      passages: List[Passage] )

  case class Term
    ( @memo(t"the term")
      name: Text,
      @memo(t"the term's anchor on the glossary's page, `/glossary`")
      anchor: Text,
      @memo(t"the term's definition, in Markdown")
      definition: Text,
      @memo(t"where the term is explained in full: a path on Fuel's site, or a URL")
      link: Optional[Text],
      @memo(t"other names for the term")
      synonyms: List[Text],
      @memo(t"the term this one translates, as the glossary which defines it names it")
      origin: Optional[Text],
      @memo(t"the file which defines the term")
      file: Text,
      @memo(t"the line of the file its entry is on, from 1")
      line: Int )

  case class Member
    ( @memo(addressMemo)
      address: Text,
      @memo(t"the keywords it is declared with, as `class, object` for a type and its companion")
      kind: Text,
      @memo(t"each of its declarations, as it is written, without its body")
      signatures: List[Text],
      @memo(t"what its documentation says of it in a line, as plain text")
      info: Optional[Text] )

  case class Root
    ( @memo(addressMemo)
      address: Text,
      @memo(t"the keywords it is declared with, which for a package is `package`")
      kind: Text,
      @memo(t"what its documentation says of it in a line, as plain text")
      info: Optional[Text],
      @memo(t"how many entities are at or beneath it")
      entities: Int,
      @memo(t"how many of them an overlay documents")
      documented: Int )

  case class Format
    ( @memo(t"the format the entities are declared in: `scala`, or `tels` for TEL schemas")
      format: Text,
      @memo(t"how many entities it has, the dependencies' among them")
      entities: Int,
      @memo(t"how many of them are of the project's own sources")
      own: Int,
      @memo(t"how many of them an overlay documents")
      documented: Int,
      @memo(t"each root, a package or a schema, with an entity of the project's own or a " +
          t"documented one at or beneath it")
      roots: List[Root] )

  case class Packages
    ( @memo(compiledMemo)
      compiled: Optional[Text],
      @memo(t"the API of each format the project documents")
      formats: List[Format] )

  case class Results
    ( @memo(t"how many declarations the query finds")
      count: Int,
      @memo(t"what there is to say of the query: a word it did not know, a type nothing is called")
      notices: List[Text],
      @memo(t"the glossary's terms a name of the query names, which `glossary` defines")
      terms: List[Text],
      @memo(t"the declarations found, the nearest first, as many as `limit` allows; an entity " +
          t"declared more than once is here once for each")
      hits: List[Hit] )

  case class Hit
    ( @memo(addressMemo)
      address: Text,
      @memo(t"the keyword the declaration is declared with")
      kind: Text,
      @memo(t"the declaration, as it is written, without its body")
      signature: Text,
      @memo(t"what its documentation says of it in a line, as plain text")
      info: Optional[Text],
      @memo(t"the path of its page on Fuel's site")
      url: Text )

  case class Entity
    ( @memo(addressMemo)
      address: Text,
      @memo(t"its name")
      name: Text,
      @memo(t"the keywords it is declared with, as `class, object` for a type and its companion")
      kind: Text,
      @memo(t"whether it is of the project's own sources, and not a dependency's")
      own: Boolean,
      @memo(t"each of its declarations, as it is written, without its body: a type's, its " +
          t"companion's, and each overload's")
      signatures: List[Text],
      @memo(t"what its documentation says of it in a line, as plain text")
      info: Optional[Text],
      @memo(t"its documentation in full, in Markdown, as the overlay which documents it writes it")
      detail: Optional[Text],
      @memo(t"the overlay which documents it, as `file:line`")
      documented: Optional[Text],
      @memo(t"where it is declared, as `file:line`, for an entity of the project's own sources")
      source: Optional[Text],
      @memo(t"the path of its page on Fuel's site")
      url: Text,
      @memo(t"the address of what it is a member of; absent for a root")
      parent: Optional[Text],
      @memo(t"the address of what it forwards to, where it is an export")
      forwards: Optional[Text],
      @memo(t"the addresses of the classes and traits a type extends, the nearest first")
      bases: List[Text],
      @memo(t"the entities its documentation refers a reader to")
      refer: List[Text],
      @memo(t"the version it was removed in, where its documentation says it was")
      until: Optional[Text],
      @memo(t"what replaces it, where its documentation says")
      replacement: Optional[Text],
      @memo(t"how many members it has, its parameters among them")
      count: Int,
      @memo(t"its members, in the order they are declared, as many as `members` allows")
      members: List[Member] )

  case class Problem
    ( @memo(t"`error`, `warning` or `note`")
      severity: Text,
      @memo(t"the problem's bolt code, where it has one")
      code: Optional[Text],
      @memo(t"the file the problem is in")
      file: Optional[Text],
      @memo(t"the line of the file, from 1")
      line: Optional[Int],
      @memo(t"the column of the line, from 1")
      column: Optional[Int],
      @memo(t"what is wrong, in a line")
      message: Text )

  case class Problems
    ( @memo(t"the project's root")
      root: Text,
      @memo(t"the configuration which was read")
      configuration: Text,
      @memo(t"whether the configuration is one Fuel acts on: its schema finds no fault in it")
      valid: Boolean,
      @memo(compiledMemo)
      compiled: Optional[Text],
      @memo(t"how many of the problems are errors, of those in `file` where one was given")
      errors: Int,
      @memo(t"how many are warnings or notes")
      warnings: Int,
      @memo(t"the problems, the configuration's first, as many as `limit` allows")
      problems: List[Problem] )
