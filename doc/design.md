# Fuel: design and roadmap

Fuel is the documentation tool of the Pyrocosm family (Fever, Fury, Flame, Flare, Fume). It
takes Markdown with embedded code, and later API documentation written in TEL with embedded
Markdown, and renders them — through Pyrocosm's one semantic model — to a live web page, a
static site, the terminal, or as fragments another tool can embed. Embedded code is highlighted,
compiled against a configured classpath so that it is known to be valid, and, where a block
describes a sequence of fragments, animated step by step.

Fuel is a rewrite of Amok (`~/work/amok`, renamed Fluence in its last commit, `~/work/fluence`
being a byte-identical checkout). Amok was built on Soundness 0.61 and nothing of it was written
for Pyrocosm; about half of its sources are no longer compiled by its own build. Fuel reuses its
designs — the frame-animation algorithm, the TEL preamble on code blocks, the API docs overlay
format, the TASTy walker — and none of its layering.

## Principles

1. **Fuel renders to Pyrocosm `Block`s, never to HTML.** A document becomes `List[Block]`; the
   web page, the terminal view, the static site and the serialised fragment are all Pyrocosm
   renderings of the same value. Amok wrote honeycomb, CSS and JavaScript of its own, and that
   is where it rotted. What Pyrocosm cannot yet express (animated code, a documentation site's
   navigation) is added to Pyrocosm, not worked around in Fuel.
2. **Layers, each useful alone.** Plain code is highlighted; code with a TEL preamble is
   enriched (notes, compile-checking, frames); Markdown embeds code of either kind; API docs
   embed Markdown in a type/term hierarchy. Each layer is a function of the one below, and each
   is a `Block`-valued thing a tool can ask for on its own.
3. **Compiled means checked.** A code fragment under a classpath is typechecked, and the result
   is part of the rendering (a `Block.Note` on an error, or a failed compile), not a side
   channel. Documentation that drifts from its API fails to compile, as the API does.
4. **The configuration is the compile step's input.** A `.pyrocosm/fuel/config.tel` names the
   classpath and the directories of documents, in the style every Pyrocosm tool shares; `fuel
   compile` needs no arguments.
5. **Error reporting is Pyrocosm's job.** Fuel reports a failure in one line and moves on. The
   positions, causes and presentation of failures are to be addressed in Pyrocosm, which Fuel
   will then inherit.

## The layers

```
                 ┌──────────────────────────────────────────────────────────────┐
  API docs (M5)  │  TEL hierarchy of types and terms, each entry holding Markdown │
                 └───────────────────────────────┬──────────────────────────────┘
                 ┌───────────────────────────────▼──────────────────────────────┐
  Markdown (M1)  │  punctuation `Markdown of Layout` → List[Block]              │
                 │  every fenced block dispatched by its info string             │
                 └──────────────┬─────────────────────────────┬─────────────────┘
                 ┌──────────────▼──────────────┐ ┌────────────▼─────────────────┐
  Code (M1, M2)  │  plain fence: harlequin     │ │ TEL preamble `##` code:      │
                 │  tokens → Block.Code        │ │ notes, context, compile,     │
                 │                             │ │ frames → Block.Code(+frames) │
                 └─────────────────────────────┘ └──────────────────────────────┘
```

Every layer's output is `List[Block]`, which Pyrocosm renders. Serialised, it is the TEL (or
BinTEL) wire form Pyrocosm's model already carries, which is what an MCP server, Flame, or a
static-site batch step consumes.

## What Amok has, and where it goes

Amok's sources were surveyed file by file (Soundness-version drift aside, the designs are
sound). Their disposition:

| Amok | What it is | Fuel |
|---|---|---|
| `web/FluenceRenderer.scala:33-80` | Frame animation: highlight each frame, align lines across frames with `dissonance.evolve`, then tokens within aligned lines; emit tokens with presence sets | **Keep the algorithm** (M3). Its output becomes frames on `Block.Code`, rendered by Pyrocosm; the radio-button CSS trick (`res/fluence/code.css`) becomes the web renderer's concern. |
| `web/Preamble.scala`, `Frame`, `Highlight`, `Selection`, `Range`, `Note` | The TEL schema of a ```` ```fluence ```` block: `syntax`, `context term\|type`, `highlight`/`error`/`caution`/`param <start..end> <caption>`, repeated `frame` | **Keep the schema** (M2/M3), renamed `fuel`. `Note` is already in Pyrocosm as `Block.Note(line, start, end, style, caption)` with the same four styles; `Selection.findIn` becomes the way a note's range is located. |
| `web/Transformation.scala`, `Replacement.scala` | Frames derived by editing a base frame (`replace`, `before`, `after`) | Modelled, never used. Drop; revisit if snapshots prove verbose. |
| `cli/app.scala` (unbuilt) | `check`: collect fenced `scala`/`fluence` blocks, join, compile with anthology `Scalac`, map notices back to fragments; `Fragment(id, language, errors: Fail\|Ignore\|Highlight\|Show, follows)` | **Keep the design** (M2): `errors` policy and `follows` chaining are the right vocabulary. Compile through a warm `Scalac.Session`, and harlequin's `typecheckedScala` depth gives per-token types for free. |
| `tool/Model.scala`, `Declaration.scala`, `Node.scala`, `Member.scala`, `Modifier.scala` | TASTy walker (`TastyInspector`), `Definition`/`Template` enums, `Model` of nodes with a `Lexicon` for fuzzy search, `overlay(flux)` merging TEL docs onto nodes | **Keep** (M5). `stenography.Typename` is now `Designator`; check `degustation.Inspection` as the newer walker pattern. |
| `tool/Flux.scala`, `example/*.tel` | The API-docs overlay format: `domain`, `base`, nested `entry .term` / `entry #Type` with `info`, `detail` (Markdown), `until <version> <name>`, `hidden`, `refer` | **Keep** (M5). This *is* "API documentation written in TEL with embedded Markdown"; its loader was removed in commit `9db21a8` and `Model.overlay` is unwired. |
| `tool/Criteria.scala` + tests | Search mini-language (`!pkg :Type .term ?given ~ext +Ret -Param`) | Keep (M5), as the dashboard's search field. Its 17 tests are the only tests Amok has. |
| `tool/fluence.scala` (`syntaxIsRenderable`, `memberIsRenderable`), `JvmFolio.scala`, `Page.scala`, `Server.scala`, `Mountpoint.scala`, `Folio.scala` | HTML rendering of signatures, the `<details>` nav tree, iframe layout, import elision cookie, HTTP routing | Replace: signatures become `Inline.Code` of stenography syntax; the tree is `Block.Tree` in a `Navigation` panel; routing is `WebFrontend`. The *import elision* idea (names qualified only beyond Predef, scala, java.lang, parents and the reader's own imports) is worth keeping as a document-level setting. |
| `tool/FluenceDoc.scala`, `runner/Fluence.scala`, `presentation.tel`, `scalaio.tel` | Presentations: a TEL header up to `##`, Markdown body split on `---`, served with long-poll reload, `navigate.js` | Out of scope until the Markdown layer is done; then a presentation is a `Markdown.sections` interface with one panel per slide (M7, if wanted). The two decks are the richest corpus of `frame` animations and make good M3 fixtures (`presentation.tel` uses the older `version` keyword). |
| `res/fluence/*.css`, `*.js`, icons | Presentation | Drop. Pyrocosm owns the stylesheet and the one script. Entity icons (`ti-def.svg` and friends) may return as `hints.web.Icon`. |
| `core/`, `model/` (unbuilt) | An older TASTy walker and path model | Drop. |

Soundness has since absorbed some of it: harlequin's `md` module (`CommonFormattable`, still
wrapping output in `Div.amok`), `Block.Note` in Pyrocosm ("fluence's annotated samples"), and the
```` ```amok ```` fixtures in `punctuation/res/bench`. Pyrocosm's design doc lists Fluence as its
M7 ("Fluence pages as blocks with the API tree as navigation"); Fuel is that work.

## What Pyrocosm and Soundness already provide

- `punctuation.Parser.parse(text): Markdown of Layout` — a complete CommonMark parser.
  `Layout.CodeBlock(line, info: List[Text], content)` carries the fence's info string split on
  spaces; the language is `info.prim` by convention. No GFM tables, no frontmatter, and raw
  HTML is emitted as a comment. `Markdown#sections` splits on thematic breaks.
- `pyrocosm.Presentable`: `(Markdown of Layout) is Presentable in Block`
  (`pyrocosm.Presentable.scala:145`) converts node for node, with code blocks as unhighlighted
  `Block.Code`. Fuel's conversion is this with a hook for code blocks (below); it should be
  offered upstream as Pyrocosm's M8 "Markdown renderer" once it has settled in Fuel.
- `pyrocosm-compiler`: `SourceCode#modelLines` and `sourceCodePresentable` turn harlequin's
  tokens into `Block.Code`. `harlequin.Scala.highlight(text, context)` tokenises with dotc's
  scanner; `Scala.Context.{Top, Term, Type}` wraps a fragment so an expression or a type
  highlights alone. `highlighting.typecheckedScala`/`sessionScala` add per-token types and
  `Diagnostic`s given a `Scalac`/`LocalClasspath`.
- `anthology.Scalac[3.10](options).on(classpath).session { sources.compile() }` — a warm
  compiler session over in-memory sources, with `Notice`s carrying spans.
- `dissonance.evolve(versions, similar): Evolution[element]` — element identity across many
  versions, which the frame animation is built on. Unchanged since Amok.
- `stratiform`: `text.read[Tel].as[Preamble]` decodes a TEL preamble into a case class with
  no `derives` clause; derivation sites must sit in a module compiled without capture checking
  (every Pyrocosm tool keeps one: fume's `relay`/`api`, flare's `records`).
- `pyrocosm.Tool` (`pyrocosm-cli`): the daemon, standard subcommands, config cascade and
  `Tool.Web`; `WebFrontend(port, fallback)`; `TerminalFrontend`; `Block`, `Inline`, `Panel`,
  `Interface`, `Live`.
- Missing, and needed by later milestones: an animated code block in the model (M3); a
  renderer that writes an `Interface` as static HTML files (M6); a TASTy-to-API model (M5);
  languages beyond Scala and Java in harlequin (M6).

## Configuration

`.pyrocosm/fuel/config.tel`, found by walking up from the working directory, under the rules
every Pyrocosm tool shares: a setting's camelCase name is a kebab-case keyword, a bare keyword
is `true`, a repeated keyword's atoms join with `:`. `~/.config/fuel/config.tel` supplies a
user's defaults.

```
tel 1.0

# The classpath embedded code is highlighted and compiled against; one entry per line,
# resolved against the project root.
classpath out/soundness/core/assembly.dest/out.jar
classpath lib/extras.jar

# The directories of Markdown documents `fuel compile` reads, recursively (`*.md`), each
# becoming a section of the site named by its last segment.
document doc
document doc/modules

# Serve the dashboard from the daemon's start, behind the machine's Pyrocosm hub at
# http://localhost:8090/fuel/; `port` would serve it on a port of its own as well.
serve
```

Later keywords, as the layers arrive: `api <jar>` (M5, the jars whose API is documented and
whose TEL overlays are read), `imports <package>` (names elided in signatures), `output <dir>`
(M6, the static site). Each is a `Setting`, so flags, `fuel.*` properties and `FUEL_*`
variables reach it too — except `sync github owner/repo`, which names its target in two atoms
and is read whole from the configuration, as Pyrocosm reads `serve` and `port`.

## Roadmap

- **M0 Scaffold** (done). The repository in the shape of fever (the smallest tool): `build.mill` on
  the fume template with `FUEL_RELEASE_VERSION`, modules `core` (published as `fuel-core`,
  capture-checked), `client` (`fuel-client`: the `Tool`, subcommands, dashboard), `launcher`
  (`fuel.fuel`), `test`; `Makefile`, `AGENTS.md`, `.github/readme.md`, `ci.yml`, `release.yml`,
  `etc/{refs,tools,release,shared,github-ref,xek.tsv,header.txt}`, `/.dockerignore`,
  `.pyrocosm/{fume,flare}/config.tel`, `mill`. Pins: soundness 0.72.0, pyrocosm 0.7.1. Port
  8060. `fuel about` works. Off-repo: add `propensive/fuel` to `pyrocosm/etc/downstream` and
  `github/settings/repos.tsv`; generate `etc/keys/release.pub` with `bin/release-key`.
- **Issues attached to the API** (done, first cut): `fuel sync github owner/repo`, or `sync
  github owner/repo` in the configuration, attaches a tracker; an issue whose body says
  `affects `pkg.Name`` is shown on that entity's page (numbers after the title, titles at the
  foot) while it is open. The state (ETag, `since`, open issues) is kept in the project cache;
  the daemon polls every ten minutes while serving, with `since` and `If-None-Match`, so a poll
  with nothing new is a free 304. Other targets may follow `github`. Left for later: detaching
  by command, backoff on a rate limit, a timeout on the fetch.
- **Languages and releases** (done: read from a Jiku store). Fuel first kept translations
  itself, each a file which held the text it translated in `- ` lines and its translation in
  `+ ` lines, inside the prose of a TEL file too, with a command to write and update them.
  That is now [Jiku](https://github.com/propensive/jiku)'s, which does it for any
  line-based document, along a release as well as a language, and Fuel only reads a store
  (`Depot`, over `jiku-reader`): a `store` in the configuration, the documents within its
  tree read at one point for each value of its axis of languages, every file plain text in
  every language. The store is read as if it were that tree (`Library`), so the code which
  reads a file by its path does not know which holds it. The tree is the store's live tree,
  where it has one — the committed directory the documents are written in, which `jiku
  tag` stores — and its working tree otherwise; and since neither is read itself, the live
  tree's edits which are not yet stored are counted and said (`Depot#unstored`), not compiled. Each language's text
  is held to what a file of its kind must be, and a problem it shares with the text it was
  written in is said once (`Compilation.novel`); how far a translation is done is Jiku's
  count. The dashboard serves each language (Pyrocosm's `Audience`): a document as the
  language reads it, an entity's page as its overlay does, Fuel's own words as a `Polyglot`
  each (`Phrases`) in English, French and German. A glossary in another language keys each
  entry by the original term, a `term` beneath it being the language's own
  (`GlossaryTranslations`), and `Glossary.Term.origin` ties one to the other, so that the
  anchor is the original term's in every language, a translated document may name a term in
  either language, and the page is sorted by the language's collation (cosmopolite's
  `Collatable`). A section is configured whole (`Workspace`): `section guide docs`, with its
  `metadata`, each `overlay` and each `glossary` beneath it, every path within its parent's.
  The name is the address's; what a reader is told of the section — its title — is among its
  documents, in the section's file (`SectionFile`, to the schema `section`), so that it is
  translated as they are (`Corpus.Section.title`).
  Left for later: reading more than one release at once, and a choice of release in the
  dashboard; the store read from a git commit rather than the filesystem; another language's
  pages in the output directory and compiled rather than rendered when asked for; hyphenation
  by language; and translating presentations and schema descriptions.
- **M1 Markdown with embedded code, compiled and viewed** (done, first cut). This document's
  second half. Found while building it:
  - A chain of `Optional#let` calls with `_` lambdas (`file.parent.let(_.parent).let(_.parent)`
    inside an outer `let`) crashes the fork compiler (`TypeOps.orDominator` assertion) with no
    position; explicitly typed lambdas, one per line, compile. Bisecting a crash needs
    `./mill clean fuel.client` before each attempt: Zinc's incremental state after a crash gives
    false negatives.
  - `flare check` over the whole repository exits silently (status 0 or 2 with nothing printed)
    while each file or directory checks fine on its own; `make check` is run per directory
    until that is understood.
  - `fuel show` (the terminal rendering) slipped to M4, as the plan allowed.
  - Nothing is written to `$XDG_STATE_HOME`: a `fuel quit` forgets the corpus, and the next
    `fuel compile` rebuilds it in well under a second for this repository.
- **M2 The code-block preamble, and compile-checking** (done, first cut). A fenced block whose
  info string is `scala fuel` has a TEL preamble, a `##` line, and code. `Preamble(syntax,
  context, highlight, error, caution, param, errors, follows)` decoded by stratiform in a new
  non-capture-checked `fuel-records` module; notes located by `Selection.findIn` and attached
  as `Block.Note`s. Every Scala fragment in a document — plain fences included — is compiled
  in one warm `Scalac.Session` on the configured classpath, `follows` chaining fragments and
  `errors fail|ignore|highlight|show` deciding what a diagnostic means; a diagnostic becomes an
  `Erroneous` note, and `fuel compile` exits non-zero when a fragment that should compile does
  not. `fuel watch` recompiles on change (surveillance) and the dashboard follows.
  Found while building it:
  - The preamble is walked by hand from `Tel` (`fields`, `primaryAtom`, `atomTexts`), as flare
    reads its configuration, so no unchecked `records` module was needed after all.
  - Fragments are typechecked through harlequin's `highlighting.sessionScala` in one
    `Scalac[3.9].on(classpath).session`: a highlight at typechecked depth is a compile, and
    yields typed tokens and offset-span diagnostics together. `follows` prefixes the followed
    fragments' text and shifts the spans back, by harlequin's term/type wrapper too.
  - `errors` has three values, not Amok's four: `fail`, `show` (errors expected: their absence
    is the problem) and `ignore`.
  - Without a `classpath` nothing is compiled, since not even the standard library would be on
    it; fuel's own fixture compiles against its launcher assembly with the fork's flags as
    `scalac-option`s. A `soundness` shorthand for those flags is worth adding.
  - Not yet: `fuel watch`; a warning as a `Caution` note is shown but never a problem.
  - **Diagnostics** (Pyrocosm M6d, pinned as a snapshot of `cf9a815` until released): every
    problem is a `Block.Diagnostic` at its place in the Markdown file — a fragment's compiler
    error (location from the fence's line, which punctuation's `Layout.CodeBlock` carries, so
    the note the design doc thought Fuel would need upstream was not needed), a preamble that
    is not TEL (`Block.Diagnostic.of(telError)` shifted to the file), an unreadable file, a
    failed session. `fuel compile` prints them through `TerminalRenderer.blocks`; in a document
    a diagnostic of several lines follows its fragment (one of a single line is its note's
    caption, and either way a problem of the document), and every fence's `Block.Code` is
    numbered from the file (`start`). A note is one `Block.Note`, across lines or a caret, with its caption as
    phrasing; harlequin's offset-mode spans are placed by Fuel's own `Notes.of`, since
    `Block.Note.of` declines them.
  - **Bolt codes**: every diagnostic carries a code (`Block.Diagnostic#code`), and every error
    type overrides `bolt`: `↯/f.25` to `↯/f.28`, fuel's core, API, client and launcher, after
    Pyrocosm's own subdivisions (`FuelBolts`). An error is a kind of thing checked (a glossary,
    a table, a link, a fence's run…), and each distinct message a variant of it; a problem
    found in a TEL error carries that error's code (`↯/f.25.4.1/s.…`), and a compiler's message
    the code Proscala begins it with, where it has one. A failure printed other than as a
    diagnostic follows its code's label. The record is `bolt.tel` in propensive/pyrocosm.
  - All compiler use (tokenizing included) runs on one dedicated thread with a large stack, in
    `Checking.exclusive`: dotc pins a context base to the thread of its first run, so a later
    run from another thread fails with `RecursionOverflow` and no frames. The daemon serves each
    invocation on its own connection thread, so without this the first compile after a highlight
    would fail.
  - **Upstream bug found** (harlequin, with the fork; reported as propensive/soundness#2284
    and propensive/proscala#19): highlighting
    `val sum: Int = 1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12` at *tokenized* depth
    throws `dotty.tools.dotc.core.RecursionOverflow`, in-process or in the daemon. The fork's
    `TreeAccumulator.foldOver` throws it when `ContextBase.recursiveDepth` reaches
    `recursiveOperations.length`, an array `ContextBase.initialize` sizes from `-Xmax-fuel`
    (default 550) — but harlequin tokenizes on `Contexts.ContextBase().initialCtx.fresh`
    (`harlequin.SourceCode.scala:44`), never initialised, whose array keeps its 10-slot field
    default, so any expression nested ten deep overflows its parse-tree fold. It is not a stack
    overflow (the JVM's exception log shows none) and not the daemon (every probe — classloaders,
    settings state, thread stacks — came back ordinary). Until harlequin initialises that base,
    the fixture keeps its expressions shallow, and `fuel compile` reports a session or
    highlighting failure in a line and shows what it can.
- **M3 Animation** (done, first cut). Repeated `frame`s in the preamble, and Amok's alignment — highlight each
  frame, `dissonance.evolve` lines by similarity, then tokens within aligned lines — kept as
  it is; its *output* and its *rendering* change, so that the front end does the animating
  with a little JavaScript, which is simpler than Amok's CSS and leaves room to change the
  behaviour and to schedule it later.

  Amok's rendering laid out the union of every frame's tokens in every line, gave each an
  inline `width: Nch`, and used a ladder of `.sN:checked ~ … :not(.vN)` selectors (capped at
  fifty-one frames, driven by radio inputs) to collapse what the chosen frame lacked. So a
  token could never move between lines, a line could not be inserted smoothly, and there was
  no notion of time.

  **Model (Pyrocosm).** Animation is data about identity and placement, never geometry:
  `Block.Code` gains `animation: Optional[Animation]`, where `Animation(atoms, frames,
  placements, autoplay, loop)`; an `Atom(id, text, accent, role)` is a token with a stable
  identity across frames; a `Frame(index, label, hold)`; a `Placement(frame, line, atom)`, flat
  because a repeated TEL field cannot nest. `lines` remains the first frame, so a renderer
  that knows nothing of animation (the terminal, a static page, a fragment shown in Flame)
  shows a correct block.

  **Server (Fuel).** Alignment yields atoms with ids and a placement per frame instead of
  presence classes. A token `evolve` sees as the same atom on another line in the next frame
  is placed on that line, which is the cross-line move for free. Each frame compiles on its
  own under M2.

  **Browser (`pyrocosm.js`, generic).** `HtmlRenderer` emits frame 0 as ordinary `pyro-line`
  and `pyro-token` spans carrying `data-atom`, the animation as JSON in a `<script
  type="application/json">` within the block, and controls (`pyro-frames`: previous, next, a
  counter, play). A step is FLIP: record each atom's rect, rebuild the lines of the target
  frame reusing the same nodes keyed by atom id, record the new rects, apply the inverted
  transform, transition to identity; entering atoms fade in, leaving ones fade and collapse
  their width. Geometry is measured, not predicted, so an inserted line, a reflowed line and a
  move across lines all just work, and the behaviour lives in one function. Arrow keys when
  focused, space to play, `prefers-reduced-motion` jumps. No inline `style`, no selector
  ladder, no frame cap; without the script a page shows frame 0, which Pyrocosm's pages
  already assume. `Frame.hold` and `autoplay` time one block; a document-level timeline (one
  clock driving several blocks by `block#frame`, which a presentation needs) is a later
  `Interface`-level addition nothing here precludes.

  **Plan.** (1) A Pyrocosm PR: the model and its TEL codecs, the renderer's output, the FLIP
  behaviour in `pyrocosm.js`, one animated block in the gallery, the terminal showing frame 0
  (stepping is M4's); pinned here as a snapshot. (2) Fuel: `frame` in the preamble,
  `Alignment` (evolve to atoms and placements) with tests for an inserted line, a token moved
  across lines and a rename, each frame compiled. (3) Fixtures from `scalaio.tel`'s sixteen
  blocks (`presentation.tel` uses the older `version` keyword).

  Done as planned, with the alignment in Pyrocosm (`Block.Animation.of`) rather than here, so
  the gallery animates too and any tool can; pinned as a snapshot of Pyrocosm's `animation`
  branch. Fuel reads `frame`s, `autoplay` and `loop`, compiles each frame on its own (a failing
  frame is a problem naming it), and emits one `Block.Code` whose lines are the first frame.

  Then the `frame` became a compound with children, since a TEL compound with a source atom
  can have none: `code` (required; a frame without it is a problem at its line, found by
  counting the preamble's `frame` lines, as a TEL node does not know its own, and dropped),
  `label` (Markdown phrasing, through `Blocks.inline`), `hold`, `at` (a time on the page's one
  clock, which Pyrocosm's script drives), `language` (a Java frame is highlighted by harlequin
  alone; a later `follows` gets the last Scala frame's code), and marks of its own; the
  preamble's marks apply in every frame they match, and every mark's selection may be refined
  by `line` and `occurrence` children. `Selection` is the one object that reads and finds a
  range, so that other ways of naming one can be tried there alone. Each frame goes to
  `Animation.of` as a `Slide.Detail`, and Pyrocosm derives the transition into each slide. Not yet: `scalaio.tel` as fixtures (its decks need the
  presentation layer, M7).
- **M4 Terminal and fragments** (`show` done; `blocks` removed; the MCP server done). `fuel
  show <file>` sets one document in the
  terminal through `TerminalRenderer(justify = true)`: paragraphs justified and hyphenated at
  the terminal's width, code highlighted, an animated block as its slides in sequence under
  `step n of m` markers (the renderer's own addition, since a terminal cannot step), problems
  after — compiled as `compile` compiles, so the page shows what the dashboard would. An
  interactive view through `TerminalFrontend` (navigation of headings) can follow. An MCP
  server (synesthesia, as fume's; `McpServer`, described in `doc/mcp.md`) answers `corpus`,
  `documents`, `document`, `find` and `glossary` from the project's files as they are, with
  nothing compiled, and `packages`, `search`, `entity` and `problems` from what the daemon
  last compiled; it starts no compile, and offers no document as a resource.
  `fuel blocks <file>` once wrote a document's blocks as a stream of TEL documents, and the
  dashboard served the same at `/blocks/<section>/<document>`; both are gone, since `fuel
  compile` writes every document and API page as BinTEL into the configured `output`
  directory (see *Output* below), which is how another tool reads what Fuel rendered.
- **M5 API documentation** (done, first cut; search is not). The model (`Api`, in a new
  `fuel-api` module) is every package, type and term of the project *and its dependencies*,
  keyed by its fully-qualified name, a type and its companion one entity and one page at
  `/api/<name>` (`.` after a term, `~` after a type), with signatures as `stenography.Syntax`
  rendered to linked tokens (`Signatures`); TEL overlays in Amok's format (`Overlay`), merged
  with failures and cautions both ways; references in prose and typed tokens in fences resolved
  through a `Scope` (`Resolver`, behind the `Linker` hook in `fuel-core`); pages and the
  navigation tree (`ApiPages`); the dashboard on per-tab sessions answering `Event.Located`.
  Pyrocosm gained `Destination.Local`, linked tokens, anchored headings and rows, and a page at
  any path (propensive/pyrocosm#73). Found while building it:
  - The project's own sources are compiled in the warm session (`Checker.build`), saved
    beneath `$XDG_CACHE_HOME/fuel/<project>/classes`, and read by the TASTy inspector; a
    dependency jar is walked through the *session's symbol table* instead (`Inspection.classpath`,
    a `QuotesImpl` over the session's context with a `QuotesCache`), since the inspector's full
    unpickling of a whole jar trips over a tree it cannot read (an `owner discrepancy` in
    zephyrine's) and one such file loses the jar. The walk must come *before* the session
    compiles anything: under the project's options, a walk after a compile reads next to
    nothing. A jar's model is kept by the daemon per version of the jar.
  - TEL does not take children after a source atom, so an entry with children carries its
    Markdown as a `detail` child; a leaf entry's may follow it. `entry #Name` is fine: the
    sigil needs a space after it.
  - Overloads are kept (one entity, every signature); an exported type is an `alias` whose
    page is its target's; a member which overrides is documented by what it overrides.
  - Not yet: `Criteria` search; a dependency's own overlays; `fuel watch`.
  - **Overlays checked; parameters** (a third cut). An overlay's format is checked as it is
    read, since it is read as an untyped `Tel` which would drop a misspelt keyword silently:
    an unknown keyword, one given twice which is given once, an info or detail given both
    inline and as a child, a duplicate entry, a nameless one, and an `info` over 140
    characters as it reads are failures at their lines (each compound's line found by walking
    the compounds and the file's lines together). Overloads are one page by design, and so
    are a type and its companion. A type's declaration has its *kind* too
    (`Declaration.typeKind`, not its `kind`, which is the keyword it is declared with): what
    gigantism's `Kind` writes for the type unapplied — `*` for a type which has values,
    `[+A] =>> *` for `List` — read as the model is walked and kept as syntax, since a `Kind`
    is the compiler's and does not outlive its session, and so that a type which a bound
    names is a link, as in a signature; a type's page says it on a line beneath the
    signature. A parameter is an entity (`Kind.Param`, `Kind.TypeParam`),
    a member of the type form of what it parameterises (`quux.foo#bar`, `quux.Box#T`), so an
    overlay documents it as any member, `` `#bar` `` on `foo`'s page resolves to it, and
    `/api/quux.foo#bar` is a row's anchor; only the project's own are recorded, documenting
    one is optional, and a member of the same name keeps the entity. A survey over the
    launcher's classpath (every dependency's parameters, `Inspection.everyParameter`) found
    2131 meetings: 2111 a constructor parameter and its own field (`val`, `var`, a `using`
    parameter's given) — one thing, rightly one entity; 2 a constructor parameter and a method
    of its name (`guillotine.Job#process`); and 9 a lowercase type parameter and a method of
    its name (`contingency.Attempt#success`, `gossamer.Dictionary#value`), Soundness's
    convention for type parameters, which leaves one entity holding a `type` and a `def`, its
    row showing both. Open: whether a type parameter which meets a member needs a key of its
    own.
  - **Links** (a second cut). A reference in prose may say its kind: `` `#Name` `` is a type
    and `` `.name` `` a term, resolved as an unsigilled name is and shown without the sigil
    in the accent of its kind; one nothing resolves is shown as written and is a failure
    (a caution when there is no API to resolve against). A sigil is read only before a name
    as code writes one, so `` `.pyrocosm/fuel/config.tel` `` is code. A name a fence defines
    at its top level (`val foo`, `class Foo`; the session's regex, with the keyword) is in
    the document's namespace from then on, latest first, ahead of the API: a reference to it
    leads to the fence, whose `Block.Code` carries its `id` (the preamble's, else
    `fragment-n`) as an anchor. Every link is recorded as it is made (`Linkage`, with its
    paragraph's line, since phrasing has none; kept with the prose in the output) and checked once every document is converted
    (`Links.check`): a relative link is rewritten to the document's page and must name a
    document in the section and an anchor on it (headings are anchored by GitHub's slug,
    numbered when repeated); `/api/…` must name an entity and a member; `/glossary#…` a
    term; a URL is fetched only under `check-links`. A **glossary** is TEL files named by a
    repeatable `glossary` setting (`define <term>` with `link` and a Markdown `definition`),
    combined, a term defined twice a failure; `[term]` in prose becomes a CommonMark
    reference link because the glossary's reference definitions are appended to the text
    before it is parsed (so the author's own definition wins, labels match in any case, and
    `[terms][term]` inflects), and is rendered as Pyrocosm's `Inline.Annotated` — the
    content linked to the term's `link` or its entry on the `/glossary` page, the note its
    definition's first paragraph. A fence left open would swallow the appended definitions,
    so it is a failure. Pyrocosm gained `Inline.Annotated` and `Block.Code.id` for this.
    Deferred: a reader's own imports (Amok's cookie) deciding how a signature qualifies a
    name, which is `Scope.has` in `Signatures` and nowhere else.
  - **Extensions and givens** (a fourth cut). A type's page lists the extension methods
    which apply to it and the givens of and for it, found in one pass over the merged model
    (`Applicables.decorate`, in `model()` after the overlays), since an extension in one jar
    extends a type in another. The inspector records what matching needs as `Api.Shape` — a
    named type by its key with its arguments, a type parameter with its bound, or `Other` —
    on each declaration: an extension's `receiver` and `requires` (its `using` parameters, a
    context bound among them, and for one declared in a trait an instance of the trait), a
    given's `provides`, an alias's `aliasOf`, and a type's `bases`. No alias is seen through
    in the walker, since a symbol met through the session's symbol table does not report
    `Opaque` (vacuous's `Optional` dealiased to a union); the pass expands aliases and export
    forwarders from the model instead. The modularity form `T is Typeclass` is the refinement
    `Typeclass { type Self = T }`, read as `Typeclass[T]`; a given with a body is a value and
    an object of one name (its `Self` member says what it is for), and the two are one
    declaration. Matching is a small unifier: a requirement's parameter binds to what a given
    names there (or to the bound of the given's parameter), a given's own requirements are
    checked in turn to a depth of 3, and a parameter left standing for a given's parameter is
    bound by what *that* given's requirements bind it to — so `[value: Textualizable] =>
    value is Showable` makes `show` apply to each `Textualizable`. A type class with no given
    anywhere is taken as provided some other way (`ClassTag`, a context function's `Tactic`),
    so a requirement of it is satisfied, unattributed. The result is `Api.Applicable` on each
    entity (tier, distance, reach, the given `via`, the `importFrom`), which the page cache key
    sees through `entity.toString`. Found on the way: the jar walk loaded a `.tasty` entry as a
    class alone, so a package object's carrier (`gossamer_core$package`) and every companion
    object were missing from a dependency's model — most of Soundness's extensions and givens;
    both are walked now (66k entities for the launcher jar, decorated in 2.5s), looked up
    without stubs (`staticRef(…, generateStubs = false)`, since `requiredModule` leaves a stub
    the session later meets as a bad symbolic reference). The fuller walk through the compile's
    own session left its next build writing no classfiles at all (and its fragments
    misbehaving), so each jar is walked in a session of its own, once per version of the jar;
    and a jar's copies of the packages the sources declare (a launcher assembly carrying the
    project itself) are skipped, since the sources shadow them — which also ends the
    ambiguity of `show` and `compile` in this document. Deferred: an
    extension within a class reached through an instance of the class in scope (not a given);
    refinements other than `Self` (prepositional's `Operand`, `Result`) as constraints;
    stenography's few failures on companions' types (under 0.1%, shown from their parts).
- **Output** (done, first cut). `fuel compile` writes its output, when an `output` directory is
  configured, as BinTEL records under the schema derived from each record's type (`Output`):
  each fence's output with what it left to its session, each document's prose with a sentinel
  per fence, each document as compiled, each API page; `objects/<blake3>.fuel`, content-addressed
  so that names never collide (two `document` directories ending alike, `Foo` and `foo` on a
  case-insensitive filesystem, symbolic names), and `index.fuel`, the manifest, written last. A
  document's prose and each of its fences is compiled only when the Blake3 key of its inputs is
  not kept (`Cache`, `Store`): a fence's key is chained from the one before it in a session,
  since a fragment sees what came before it, and leaves out the fence's line, so its output is
  shifted (`Relocation`) and prose can change around it. A kept fence's effect on the session
  is replayed from what was kept, its unit entered into the warm session only when a later
  fence must be compiled after it. Found while building it:
  - Pyrocosm's model could not be written as BinTEL: stratiform names a derived definition by
    its type's simple name, so `Inline.Code` and `Block.Code` collided, and types a sum-typed
    member as a `Reference` to a select, which is E217 (propensive/soundness#2319). Pyrocosm
    renamed `Inline.Code` and `Inline.Figure` to `Snippet` and `Numeral`, declared the schema of
    every hand-coded type, and types its sums at a member position as the specification does
    (propensive/pyrocosm#76).
  - Records are derived where Pyrocosm's package-level codecs are in scope (`Output.Fragment`
    and its siblings), not at each use, since a derivation at a call site outside that scope
    cannot derive the model.
  - The classpath is hashed by its bytes (a jar once per size and modification time, in the
    daemon); a hash of its API, by a LIRA analysis of its TASTy, is to replace it, so that a
    change which leaves the API as it was compiles nothing.
  - A fence's key has all of its content, so a fence whose label a translation changes is not
    kept under the key the language it was written in gave it, and nor, the key being chained,
    is any fence after it: in Soundness's Polish, 619 of 3,867 fences were. So the session
    itself keeps what the compiler says of each unit it checks or enters, by the unit's text
    and the units it names (`Checking`): a document read in a second language, whose code is
    the first's, is not compiled. A unit so answered is entered into the compiler only when
    a later compile names it and the compiler holds another of its name.
  - dotc numbers a session's runs in sixteen bits and wraps: after 65,535, every symbol loaded
    before fails with `denotation … invalid in run`. A session's compiler is replaced before
    that (`Checking.runs`), the project's sources built into the new one, and units entered
    again as they are named.
  - Not yet: the project's own sources are compiled on every compile, since the warm session
    needs their symbols; skipping that when they are unchanged means loading the saved classes
    into the session instead.
- **M6 Outputs and languages.** A static site: Pyrocosm's `HtmlRenderer` and `PyrocosmPage`
  written to files, one page per document, with the stylesheet and no socket (a Pyrocosm
  feature: `WebFrontend` has the pieces, a batch writer does not exist). Languages beyond Scala
  and Java: TEL schemas as a hierarchy (records, fields, scalars — the first non-JVM API),
  Java through harlequin as now, other fences highlighted by a pluggable tokenizer or shown
  plain. Pyrocosm's `Language` is open, so nothing in the model changes.
  - **Formats** (done, first cut; TEL schemas). What is Scala's own about the API is behind a
    `Format` (`ScalaFormat`: `Icons`, `Signatures`, the hierarchy, extensions and givens), and
    `Api.Kind` is open. There is an `Api` for each format (`Apis`), so that each keeps its own
    keys, lattice and search, and an entity has an *address* among them all — its key after
    its format's `id` and a `/`, Scala's being its key alone — as its page is at
    `/api/<id>/<path>`: no Scala path holds a `/`, so only `<id>/…` is another format's, and
    `/api/tels` is still a package. An entity is named by a `Locator`, not by stenography's
    `Designator`, which names what the JVM has and whose top-level name has one form: a
    locator's has two, so a schema's definitions are `schema.Record` and its document's fields
    `schema#field`. A format whose signatures are words keeps them as `Api.Signature`.
    `TelsFormat` reads a schema named by a `schema` setting, held first to the schema of
    schemas (`Tels.Axiom.tels`, each fault at its place) and then to `Tels.Validation`, whose
    faults have no place and are reported at the file. A `description` documents what no
    overlay does. Found on the way: the presentation schema's records were not contiguous (a
    `select` stood between them), which reading a schema as `Tels` alone does not notice.
    A member's glyph says how often it may be said, as a grammar does — a small `?`
    (optional), `+` (repeatable) or `*` (both) at its top right — and a small key at its top
    left that it is the key. Not yet: glyphs of a schema's own; layers; the built-in types as entities; a "used by" table; a sigil
    before a kebab-case name (`` `.some-field` ``), which `Linker.kind` does not read;
    schemas derived from Scala types; a schema for the overlay format itself; and a project
    with no classpath, whose schemas are not read, since the API is built with the session.
- **M7 Presentations** (first cut). `fuel present <file>` shows a TEL document of `slide`s, each
  holding Markdown or a block of code, as a Pyrocosm `Block.Deck` (propensive/pyrocosm#80) in a
  browser: one slide at a time, stepped by the keys. Consecutive slides of code in one language
  are one animated block, made by the embedding a fence with `frame`s goes through, so the
  animation is M3's; the deck steps through its frames before moving on. `--autoplay` plays
  the deck to a schedule: a time for each step — an animation's frame or a change of slide —
  at which it lands, each step started as long before as it takes, so a slide's fade (0.4 s
  out, 0.4 s dark, 0.4 s in) and an animation's step both end on their time. The schedule is
  a stand-in for now, a step every four seconds; its source, a file of timings beside the
  presentation, comes later, as do bullets appearing one by one (which would be steps too),
  and reloading a presentation as its file changes. `--alignment <file>` takes the schedule
  from a forced alignment (Montreal Forced Aligner's TextGrid, JSON or CSV) of a reading of the
  transcript: each state after the first — a slide, or a frame of its animation — lands when
  the first word of its cue is spoken (`ForcedAlignment`), every such state needing an id and
  the transcript and the alignment having to agree (a Myers diff of their words, one in ten differing at most, shown
  as a word diff when they do not). Given a recording instead, fuel runs MFA itself
  (`Aligner`): MFA exists only as conda-forge packages, so fuel fetches micromamba (a static
  executable) into `~/.cache/fuel/mfa`, makes an environment with MFA 3.4 there and downloads
  the English models, once; alignments are cached by a digest of recording and transcript. The
  format has a TEL schema, `presentation`
  (`src/core/resources/fuel/presentation.schema.tel`): a slide's `syntax <language>` holds its
  code (the
  keyword `code` being its code beneath a preamble, as a frame's). What is said is apart from
  the slides, and from the presentation: a transcript is a Markdown file given with it
  (`--transcript`, so that there may be one for each language; `Transcript`), in which
  the words which bring a state are a link to the `id` of its slide or frame, `[words](@id)`.
  The transcript must cue every state with an id, once and in order (`Presentation.cohere`),
  and a presentation is not shown with a transcript which does not.
  `fuel record` makes a video of a presentation timed by a recording (`Recorder`): the deck is
  served as `present` serves it, and opened in Chrome's headless shell (`Browser`, a pinned
  Chrome for Testing release fetched into `~/.cache/fuel/chrome`, driven over the DevTools
  protocol), each frame taken as a screenshot and piped as PNG to ffmpeg (the aligner
  environment's), which encodes VP9 with the recording as Opus, in WebM. The frames are
  stepped, not filmed: a script injected before the page's own replaces its timers, its
  animation frames and `performance.now` with a clock which moves only when told, and pauses
  each animation the page starts (`document.getAnimations()`), setting its time from that
  clock; so the conductor's schedule, a slide's fade and an animation's step are all drawn at
  the frame's exact instant, and two recordings are the same frames. Chrome's own virtual time
  was tried first and is not used: timers follow it, but an animation follows it only under
  begin-frame control, which Chrome does not have on macOS, where a fade ran on the real clock
  and a screenshot taken during one could hang. Because the clock stands at zero until the
  first frame, the conductor's first instant is the video's, and Pyrocosm's deck needed no
  way to be held and started.

### Decisions

- Blocks, not HTML; what the model lacks is added to Pyrocosm (principle 1).
- The compile step lives in the daemon: `fuel compile` leaves a `Corpus` in memory that `fuel
  serve`, `fuel show` and the dashboard read, as fume's runs and flare's findings do. Writing
  the corpus to `$XDG_STATE_HOME/fuel/` as TEL is deferred until something needs it to survive
  a `fuel quit`.
- The code-block hook is a typeclass in `fuel-core`, not a Pyrocosm change, until M3 forces
  one. Amok's `Formattable` (punctuation's `(info, content) => Optional[Html]`) is the model,
  with `List[Block]` as the result.
- One flat package, `fuel`; files named `fuel.Type.scala` and `fuel_topic.scala`; `import
  soundness.*` with `pyrocosm.Tool` imported by name; capture checking on, separation checking
  off (as flame, flare, fever and pyrocosm; the web module threads handlers it rejects).
- Fluence (`~/work/fluence`) stays as it is, as the reference checkout; nothing is built from it.

### Open questions, to settle as they arrive

- The fence label for an enriched block: ```` ```fuel ```` (Amok's style, language in the
  preamble's `syntax`) or ```` ```scala fuel ```` (language first, so a renderer that knows
  nothing of Fuel still highlights it). The second degrades better; M2 decides.
- Whether `##` as the preamble separator survives TEL's treatment of `#` as a comment leader;
  fever's script headers use the same separator, so there is precedent.
- GFM tables: punctuation is CommonMark only, and documentation wants tables. Either a
  punctuation extension or a `fuel` fence holding a TEL table.

## M1: Markdown with embedded code, compiled and viewed

The deliverable: `fuel compile` reads the configured directories of Markdown, turns every
document into Pyrocosm blocks with its Scala and Java fences highlighted, and reports what it
compiled; `fuel serve` (or a bare `serve` in config) shows the corpus on the Pyrocosm web
interface, a navigation tree of documents beside the chosen document. Nothing is compiled by
scalac yet (M2), and no fence has a preamble yet (M2); but the classpath is already configured
and read, so M2 adds a compiler session without touching the configuration or the model.

### Modules and files

```
src/code/      fuel-code (published; capture-checked): the `Embedding` of fenced code alone,
               split from `fuel-core` so that a build which is not a tool's can depend on it
src/core/      fuel-core (published; capture-checked)
  fuel_core.scala          package-level givens and the `Embedding` typeclass
  fuel.Document.scala      Document(path, title, blocks)
  fuel.Corpus.scala        Corpus(sections: List[Section]); Section(name, documents); lookup
  fuel.Markdown.scala      Markdown of Layout → List[Block], dispatching fences by info string
  fuel.Embedding.scala     Embedding: (info: List[Text], content: Text) => Optional[List[Block]]
                           instances: scala, java (harlequin → Block.Code), plain fallback
  fuel.Compilation.scala   Compilation.compile(config): Corpus — read directories, parse, convert

src/client/    fuel-client (published)
  fuel_client.scala        val Fuel: Tool; object ui (Compile, Serve, Show; Settings
                           classpath, document, port); object Client (run, dispatch)
  fuel.Workspace.scala     the Settings read into (classpath: List[Path], documents: List[Path])
  fuel.Dashboard.scala     the Tool.Web: Interface of a Navigation panel (Block.Tree of
                           sections and documents, each node carrying an Action) and a Primary
                           panel (the chosen document's blocks); handle(Pressed) swaps the
                           document; the daemon-held Corpus is its source
  fuel.Server.scala        the daemon's state: @volatile corpus: Optional[Corpus], replaced
                           by each compile; Live cells the dashboard watches

src/launcher/
  fuel_launcher.scala      object fuel: main = externalize(Client.run())

src/test/
  fuel_test.scala          Suite: a document with a heading, prose, a scala fence and a plain
                           fence converts to the expected blocks; a corpus from a temp
                           directory tree has the expected sections and titles
  fuel_test_main.scala     @main runTests
```

### Steps

1. **M0 scaffold** as above, from fever's shape and fume's templates; `make run` gives `fuel
   about`. Commit.
2. **`Embedding` and the Markdown conversion.** Copy Pyrocosm's `layout`/`prose` conversion
   (`pyrocosm.Presentable.scala:149-186`) into `fuel.Markdown`, replacing the `CodeBlock` case
   with a fold over the `Embedding` instances in scope, falling back to a plain `Block.Code`
   under `Language(info.prim)`. Instances for Scala and Java call `Scala.highlight` /
   `Java.highlight` at tokenized depth and use `pyrocosm-compiler`'s `modelLines`. Keep both
   emphasis strengths (`Inline.Emphasis` and `Inline.Strong` both exist). Test against a
   fixture document.
3. **`Document` and `Corpus`.** A document's identity is its path relative to the `document`
   directory it was found under; its title is the first level-one heading, else the file's
   name. A section is one `document` directory. `Compilation.compile` walks each directory
   (galilei glob `**/*.md`), reads, parses (`punctuation.Parser.parse`) and converts; a file
   that fails to read or parse is skipped with one line to the console.
4. **Settings and `fuel compile`.** `classpath` and `document` as repeated `Setting[Text]`s,
   split on `:` and resolved against the project root (as flame does), `port` defaulting to
   8060. `fuel compile` builds the corpus, stores it in `Server`, and prints one line per
   section: its name and document count. The classpath is read and validated to exist, and
   otherwise unused until M2.
5. **`Dashboard` and `fuel serve`.** `Tool.Web` on the flare pattern: a `WebFrontend(port)`
   running one shared `Interface`. The navigation panel's `Block.Tree` has a root per section
   and a node per document, each with an `Action`; `handle(Event.Pressed(action))` sets the
   primary panel's `Live[List[Block]]` to that document's blocks. A compile while serving
   rebuilds the tree and re-shows the same document if it still exists. `fuel serve` starts it
   in the daemon, in the background, until `fuel serve stop`; a bare `serve` in config runs it
   from the daemon's start (`Tool` does both, given the `web` field).
6. **`fuel show <file>`** (cheap, and proves principle 1): convert one file and run a
   one-panel `Interface` on `TerminalFrontend`. Can slip to M4 if the terminal frontend needs
   anything Fuel does not have.
7. **Readme and fixture.** `.github/readme.md` in fume's shape (what it is, usage, configuration
   files, building); Fuel's own `doc/` as the fixture corpus, so `fuel compile` in this
   repository shows this document.

### Done when

`fuel compile` in a project with a `.pyrocosm/fuel/config.tel` naming `doc` reports its
documents; `fuel serve` at `http://localhost:8060/` lists them in the side panel, shows the
chosen one with its Scala fences highlighted in Pyrocosm's code styling, and the masthead shows
Fuel alongside any other running tool; `make test` passes under the pinned fume; CI is green.
