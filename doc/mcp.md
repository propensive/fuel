# Fuel's MCP server

Fuel's daemon is a [Model Context Protocol](https://modelcontextprotocol.io/) server, through
which an agent finds and reads a project's documentation as Fuel reads it: its sections and
their documents, each document in the form it is wanted in, the lines which say a word, the
glossary, the API the documents are about, and what the last compile found wrong. It answers
in JSON, and it writes nothing: no tool changes a file of the project, or compiles anything.

## Connecting

There is nothing to configure. Every Fuel daemon serves its tools from its start, and the
machine's Pyrocosm hub serves them at one address with those of every other Pyrocosm tool
whose daemon is running, each under its tool's name: Fuel's `documents` is `fuel_documents`,
and Fume's `runs` is `fume_runs`.

```sh
claude mcp add --transport http pyrocosm http://localhost:8090/mcp
```

Any client which speaks MCP's streamable HTTP transport connects the same way. The address is
the hub's, which is `http://localhost:8090` unless that port was taken when the hub started.

Things to know:

- The daemon starts with the first `fuel` command, and the hub with the first daemon. A
  client which connects before then finds nothing there, and one which listed the tools
  before Fuel's daemon started lists them again to see Fuel's.
- `mcp-port` in a configuration, or `--mcp-port` on the command which starts the daemon,
  gives the server a port of its own as well, where it serves Fuel's tools alone, under their
  own names: `mcp-port 8061` serves it at `http://localhost:8061/mcp`.
- `fuel quit` stops the server with the daemon.

## Tools

A parameter with a `?` after it may be left out. A `workspace` is a directory, absolute, and
names the project whose `.pyrocosm/fuel/config.tel` is at or above it, as the directory a
`fuel` command is run in does. The server is the machine's, and not a project's, so every tool
which reads a project is given one.

```tabular
column  Tool
column  Parameters
column  Answers with
row  `corpus`     `workspace`                                                    the project's sections, each with its title and how many documents it has; its languages; how many terms its glossary lists; and when the daemon compiled it
row  `documents`  `workspace`, `section`, `within?`, `limit?`, `language?`       the documents of one section, each with its path, its title and its page; those beneath the directory `within`; 200, where `limit` is not given
row  `document`   `workspace`, `section`, `path`, `form?`, `heading?`, `language?`  one document, in the form asked for, or the part of it beneath one heading
row  `find`       `workspace`, `text`, `section?`, `limit?`, `language?`         the lines of the documents which have every word of `text`, each with its document, its line and the heading it is beneath; 50, where `limit` is not given
row  `glossary`   `workspace`, `term?`, `language?`                              every term the glossary lists, with its definition; or the terms `term` names
row  `packages`   `workspace`                                                    the compiled API in brief: for each format, how many entities it has, and each package with something of the project's own, or something documented, beneath it
row  `search`     `workspace`, `query`, `limit?`, `language?`                    the declarations of the compiled API a query finds, as `fuel search` finds them; 20, where `limit` is not given
row  `entity`     `workspace`, `address`, `members?`, `language?`                one entity of the compiled API: its declarations, its documentation, where it is declared and documented, its page, and its members; 100 of them, where `members` is not given
row  `problems`   `workspace`, `file?`, `limit?`                                 the faults of the configuration, and every problem the last compile found, each with its code, its file and its line; 100, where `limit` is not given
row  `daemon`
  cell
  cell  the daemon: its version, its pid, its machine, and the services it runs, each with its port
row  `jobs`
  cell
  cell  the jobs the daemon is carrying out and has lately carried out, the newest first
row  `job`        `id`                                                           the job of an id, as `jobs` lists it; none, where there is no such job
row  `cancel`     `id`                                                           calls off a job which is running; `true` if it was
```

The last four tools, and what they answer with, are the same in every Pyrocosm tool's server.

A tool which cannot answer fails with a message which says why, after its code:
`↯/f.27.10.4 the section guide has no document nonesuch.md; documents lists those it has`.

```tabular
column  Code
column  What happened
row  `↯/f.27.10.1`   there is no `.pyrocosm/fuel/config.tel` at or above the workspace
row  `↯/f.27.10.2`   the configuration has faults, which `problems` lists
row  `↯/f.27.10.3`   the project has no section of that name
row  `↯/f.27.10.4`   the section has no document at that path
row  `↯/f.27.10.5`   the document has no such heading
row  `↯/f.27.10.6`   the form is not `markdown`, `text`, `html` or `outline`
row  `↯/f.27.10.7`   the documents are not read in that language
row  `↯/f.27.10.8`   the daemon has not compiled the project, so it has no API of it
row  `↯/f.27.10.9`   the API has no entity at that address
row  `↯/f.27.10.10`  the glossary has no such term
row  `↯/f.27.10.11`  the query is not one a search can read
row  `↯/f.27.10.12`  no word was given to find
```

There is one resource, `fuel://docs`, which is this page. A document is not a resource of its
own: a resource has one address, and a document is named by its project too, so it is asked
for with `document`.

## What is answered from what

The tools are of two kinds, and it matters which is asked.

`corpus`, `documents`, `document`, `find` and `glossary` read the project's files as they are
when they are asked: the configuration says which directories are sections and which files
are glossaries, and the documents are read from those, or from the Jiku store where the
configuration names one. Nothing need have been compiled, and an edit is seen at once — but
for a document held in a store, which is read as the store has it, as a compile reads it, so
that an edit is seen once `jiku tag` has stored it.

`packages`, `search`, `entity` and `problems` answer from what the daemon last compiled, since
an API is read from compiled code and a problem is found by compiling. The daemon holds one
project's compile, the last whole one any `fuel compile` on the machine made; asked of any
other project, the first three are refused with `↯/f.27.10.8`, and `problems` answers with
the faults of the configuration alone, its `compiled` absent. An agent which needs them runs
`fuel compile` in the project, as its user would, and asks again: the server starts no
compile itself. A `compiled` in an answer is when that compile was published.

Only the project's configuration file is read. A setting given to a command another way — a
flag, a `fuel.*` property, a `FUEL_*` variable — has no say here, since there is no command.

## Reading a document

`documents` lists a section, and `document` reads one of what it lists, by the section's name
and the document's path within it:

```json
{ "workspace": "/home/will/plays", "section": "guide", "path": "acts/first.md", "form": "text" }
```

```tabular
column  Form
column  What `content` is
row  `markdown`  the document as it is written, which is what is answered where no form is given
row  `text`      the document as plain text, set at a width of 100: its markup gone, its tables drawn, its code as it is
row  `html`      the HTML of the document's blocks, as Fuel's site shows them, without the page around them; a link to another document, the API or the glossary is a path on that site
row  `outline`   nothing: the answer's `outline` has the document's headings instead, each with its level, its anchor and its line
```

`heading` keeps the part of the document beneath one heading: the heading itself and
everything as far as the next heading of its level or above. It is named by its anchor, as
`outline` gives it and as a link to the heading writes it (`set-up`, or `#set-up`), or by its
text, in any case. So a long document is read by asking for its outline, and then for the
parts which matter.

Where the daemon has compiled the project, and the document's text is still what was
compiled, `text` and `html` are rendered from the compile: the code is highlighted as it was
checked, and each name of the API is a link to its page. The answer's `compiled` says so.
Otherwise the text is rendered alone, which compiles nothing: its code is plain, and no name
is linked, though a term of the glossary is still annotated with its definition and a table
is still a table.

`language` reads a document as one of the project's languages has it, where a Jiku store
holds the documents in more than one; `corpus` lists them, the one the documents are written
in first. A document nobody has translated is read as it was written. The headings of a
translation keep the anchors of the text it translates, so a `heading` means the same part
in every language.

## Finding a line

`find` reads every document of the project, or of one `section`, for the lines which have
every word of `text`, wherever on the line each is and in whichever case:

```json
{ "workspace": "/home/will/plays", "text": "ghost battlements", "limit": 10 }
```

Each line is answered as it is written, with its document, its number and the heading it is
beneath, which `document` takes as `heading` to read what surrounds it. `count` is how many
lines there are, of which `passages` has the first `limit`. It is a search of the Markdown
and no index of it: a word is found within a longer one, a phrase is found only where its
words share a line, and a line of code in a fence is found as any other is.

## The API

`search` takes a query as `fuel search` and the site's search field do: names (`Text`, or
`gossamer.Text`), kinds and modifiers (`class`, `def`, `given`, `inline`), `+Type` for what
returns a type and `-Type` for what takes one. Each declaration found is answered with its
entity's address, its signature on a line, and what its documentation says of it in a line.
Where a name of the query is a term of the glossary as well, `terms` names it, and `glossary`
defines it.

An address names an entity wherever one is asked for: its qualified name, with a member after
`#` where its parent is a type and after `.` where it is a term or a package, as
`gossamer.Text#length`. An entity of a format other than Scala's has the format before it, as
`tels/presentation.Slide`. `entity` takes the path of an entity's page too, as `search` and
the site give it (`/api/gossamer.Text~length`).

`entity` answers with every declaration of the name — a type's, its companion's, each
overload's — with its `info`, the line an overlay says of it, as plain text, and its `detail`,
the overlay's Markdown as it is written; `documented` and `source` are where the overlay and
the declaration are, each as `file:line`. Its `members` are each answered as a search's hit
is, so a type is read member by member: a package of thousands is answered a hundred at a
time unless `members` asks for more, and `count` says how many there are.

`packages` is where to begin with an API nobody has described: each root which has something
of the project's own beneath it, or something an overlay documents, with how much.

## Things to know

- A path in an answer which begins with `/doc/`, `/api/` or `/glossary` is a page of Fuel's
  site, which is served only while `fuel serve` serves it, at `/fuel/` on the hub's origin or
  on a port of its own.
- `document` reads only what `documents` lists: a path which leads out of its section, or
  names a file which is no document, is refused as a document the section has not got.
- A document's title is its first heading, or its file's name where it has none.
- `glossary` with no `term` leaves out a term its glossary marks `unlisted`, as the
  glossary's page does; such a term is still answered when it is named.
- `problems` does not say what is wrong with the documents as they are now, but what the last
  compile found: a problem which has since been put right is listed until the project is
  compiled again.
- An answer is as large as what was asked for. A whole section, a long document and a
  package's members are each kept in bounds by `within` and `limit`, `heading`, and
  `members`; a glossary of a hundred terms is tens of thousands of characters whole, and one
  term of it is a few hundred.
- A Jiku store is read whole when it is first asked of, which takes seconds for a large one,
  and is kept while nothing in it changes, so the questions after the first are answered in
  a fraction of a second.
