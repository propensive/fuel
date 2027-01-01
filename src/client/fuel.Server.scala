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

import filesystemBackends.javaBaseFilesystem
import instantiables.epochMillisecondsInstantiable
import pyrocosm.{Block, Digests}
import systems.javaBaseSystem

// The daemon's state: the corpus and the API model the latest `fuel compile` produced, from
// whichever shell, the pages it rendered for the project's own documented entities (whose
// examples it compiled; any other page is rendered when asked for, highlighted alone), the
// imports a document resolves through, and an edition the dashboard watches so that it
// rebuilds only when a compile has happened. The models of dependency jars are kept by path
// and modification time, since a jar seldom changes between compiles.
object Server:
  // The corpus, the API and the glossary — its page and its terms — as a language they are
  // translated into reads them.
  case class Reading
    ( corpus:   Corpus,
      apis:     Apis,
      glossary: Sequence[Block] = Sequence(),
      terms:    Glossary        = Glossary.none )

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var corpus0: Optional[Corpus] = Unset

  // The languages the documents are in, the one they are written in first; and what each
  // other reads.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var languages0: List[Text] = Nil

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var readings0: Map[Text, Reading] = Map()

  // The project the corpus is of, by its root; what its compile found wrong with it; and when
  // it was compiled, in milliseconds of the epoch: what the MCP server says of a project is of
  // the one the daemon compiled last, and of no other.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var root0: Optional[Text] = Unset

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var problems0: List[Block] = Nil

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var compiled0: Optional[Long] = Unset

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var api0: Api = Api.empty

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var formats0: List[Api] = Nil

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var pages0: Map[Text, Sequence[Block]] = Map()

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var imports0: List[Text] = Nil

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var standard0: List[Locator] = Scope.standard

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var glossary0: Sequence[Block] = Sequence()

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var terms0: Glossary = Glossary.none

  // The attached trackers' states, and their open issues by the key of each entity they affect:
  // published apart from the corpus, since issues change on their own, and kept across
  // compiles, which re-index them against the new API.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var syncs0: List[Sync.State] = Nil

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var issues0: Map[Text, List[Issue]] = Map()

  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var notices0: List[Text] = Nil

  def syncs: List[Sync.State] = syncs0
  def issues(key: Text): List[Issue] = issues0.at(key).or(Nil)

  // What the refresher could not do, for the next `fuel sync` to say; said once.
  def notice(text: Text): Unit = notices0 = notices0 + List(text)
  def notices(): List[Text] = notices0.tap { _ => notices0 = Nil }

  def publishIssues(states: List[Sync.State], index: Map[Text, List[Issue]]): Unit =
    syncs0 = states
    issues0 = index
    edition0.since(_ + 1L)

  private val edition0: Atomic.Long = Atomic.Long(0L)
  private val jars: Memo[(Text, Long), Api] = Memo()

  def publish
    ( corpus:   Corpus,
      api:      Api                        = Api.empty,
      pages:    Map[Text, Sequence[Block]] = Map(),
      imports:  List[Text]                 = Nil,
      glossary: Sequence[Block]            = Sequence(),
      standard: List[Locator]           = Scope.standard,
      terms:    Glossary                   = Glossary.none,
      formats:  List[Api]                  = Nil,
      languages: List[Text]                = Nil,
      readings:  Map[Text, Reading]    = Map(),
      root:      Optional[Text]            = Unset,
      problems:  List[Block]               = Nil )
  :   Unit =

    root0 = root
    problems0 = problems
    compiled0 = root.let { _ => java.lang.System.currentTimeMillis }
    languages0 = languages
    readings0 = readings
    terms0 = terms
    corpus0 = corpus
    api0 = api
    formats0 = formats
    pages0 = pages
    imports0 = imports
    glossary0 = glossary
    standard0 = standard
    demanded0 = Memo()
    documents0 = Memo()
    edition0.since(_ + 1L)

    // What the first reader of each language would otherwise wait for is built now, apart, on
    // a virtual thread, which belongs to no invocation and does not keep the daemon alive: the
    // navigation of every API, which every page is shown beside, first; then the search index,
    // rather than at the first keystroke; then, for each language, what its pages are
    // rendered from; and the search of every format's API, in every language, since a search
    // asks them all. A reader who asks for one meanwhile waits for it here.
    val read: List[Apis] = readings.values.to[List].map(_.apis)

    // Its thread is the machine's, then, and nobody's to account for.
    scala.caps.unsafe.unsafeDiscardUses:
      parasite.Supervisor.Virtual.fork(() => Unset):
        val all: List[Api] = (api :: formats) + read.bind(_.all)
        all.each(_.navigation)
        api.search

        all.each: (api: Api) =>
          api.lattice
          api.byName
          api.exporters
          api.unimported

        all.each(_.search)

    ()

  // Lets go of what the last compile published for the languages the documents are translated
  // into: the corpus and the API as each reads them, and everything rendered from those since.
  // It is most of what a compile publishes — an API for every language — and a compile of
  // everything is about to make it all again; kept until then, the daemon would hold two of
  // each at once, which is more than the heap a single compile fits in. Until the compile
  // publishes, every language reads the documents as they were written.
  def withdraw(): Unit =
    readings0 = Map()
    demanded0 = Memo()
    documents0 = Memo()
    edition0.since(_ + 1L)
    ()

  // How many languages have a reading of their own published.
  def readings: Int = readings0.size

  def corpus: Optional[Corpus] = corpus0
  def languages: List[Text] = languages0

  // The root of the project which was compiled last, where the compile said; every problem
  // that compile found; and when it was published.
  def root: Optional[Text] = root0
  def problems: List[Block] = problems0
  def compiled: Optional[Long] = compiled0

  private def reading(tongue: Optional[Text]): Optional[Reading] =
    tongue.let: (tongue: Text) =>
      readings0.at(tongue)

  // The corpus and the APIs as a language reads them: as they are written, for the language
  // they are written in, or one nothing is translated into.
  def corpus(tongue: Optional[Text]): Optional[Corpus] = reading(tongue).let(_.corpus).or(corpus0)
  def apis(tongue: Optional[Text]): Apis = reading(tongue).let(_.apis).or(apis)

  // Whether a language reads a document as it is written, having no translation of it.
  def untranslated(tongue: Optional[Text], section: Text, path: Text): Boolean =
    reading(tongue).lay(false): (reading: Reading) =>
      val written: Optional[Doc] = corpus0.let(_.doc(section, path))
      val read: Optional[Doc] = reading.corpus.doc(section, path)
      written.lay(false) { (written: Doc) => read.lay(false)(_ eq written) }

  // An entity's page as the compile rendered it, if a language reads it so: the language the
  // API is documented in, or one which says nothing else of the entity.
  def page(tongue: Optional[Text], key: Text): Optional[Sequence[Block]] =
    reading(tongue).lay(page(key)): (reading: Reading) =>
      val same: Boolean =
        reading.apis.entity(key).let(_.doc) == apis.entity(key).let(_.doc)

      if same then page(key) else Unset
  def api: Api = api0

  // The APIs of every format, Scala's first: a page and an entity's issues are kept by the
  // entity's address among them.
  def apis: Apis = Apis(api0 :: formats0)
  def imports: List[Text] = imports0
  def standard: List[Locator] = standard0
  def glossary: Sequence[Block] = glossary0
  def terms: Glossary = terms0

  // The glossary as a language reads it.
  def glossary(tongue: Optional[Text]): Sequence[Block] =
    reading(tongue).let(_.glossary).or(glossary0)
  def terms(tongue: Optional[Text]): Glossary = reading(tongue).let(_.terms).or(terms0)
  def edition: Long = edition0()

  def page(key: Text): Optional[Sequence[Block]] = pages0.at(key)

  // The pages rendered when a reader asked for them, which the compile did not render — a
  // dependency's, or any in a language whose words are not the compile's — each kept by the
  // language it is read in, the language of Fuel's words on it and its entity's address, until
  // the next compile, which begins with none.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var demanded0: Memo[(Text, Text, Text), Sequence[Block]] = Memo()

  def demanded: Memo[(Text, Text, Text), Sequence[Block]] = demanded0

  // The documents as they are shown — a notice that one is not translated, its blocks and its
  // problems, as one sequence — each kept by the language it is read in, its section and its
  // path until the next compile, so that a document shown again is the content it was.
  @scala.caps.unsafe.untrackedCaptures
  @volatile
  private var documents0: Memo[(Text, Text, Text), Sequence[Block]] = Memo()

  def documents: Memo[(Text, Text, Text), Sequence[Block]] = documents0

  private val hashes: Memo[(Text, Text), Text] = Memo()

  // A classpath entry's hash, computed once per size and modification time of the entry.
  def hash(entry: Text): Text =
    val path: Path on Linux = unsafely(entry.as[Path on Linux])

    def tree: Text = Digests.tree(path)

    Digests.stamp(path).lay(tree) { (stamp: Digests.Stamp) => hashes((entry, stamp.text))(tree) }

  // A jar's model, walked once per version of the jar. The model of a version the jar no
  // longer is, is let go: a jar which is built again and again while the daemon runs (a
  // project's own, between one compile of its documentation and the next) would otherwise
  // leave a whole API in the heap each time, until there is no heap left.
  def jar(path: Text, shadowed: List[Text] = Nil)(walk: => Api): Api =
    val modified: Long = unsafely(path.as[Path on Linux].modified[Long]())
    val name: Text = t"$path ${shadowed.join(t",")}"
    jars.forget { (key: (Text, Long)) => key(0) == name && key(1) != modified }
    jars((name, modified))(walk)

  // How many models are kept: one for each jar as it now is, and the JDK's.
  def models: Int = jars.size

  // The JDK's model, walked once per runtime, which does not change while the daemon runs.
  def jdk(walk: => Api): Api =
    val version: Text = summon[System](t"java.runtime.version").or(t"")
    jars((t"jdk $version", 0L))(walk)

// A table of values, each computed once for its key: the first to ask for a key computes its
// value, while any other asking for it meanwhile waits for that one value rather than computing
// another, and values of different keys are computed independently. A computation which fails
// keeps nothing, so the next to ask computes it afresh. Each key's cell is a lazy value, which
// gives exactly this, installed in the table under its lock, which is let go before the value is
// computed; once it has its value, it lets go of its computation, and of everything that holds.
// The table is written in place: a `Map` would be copied whole for each new key.
final class Memo[key: Discernible, value]():
  private final class Cell(compute: () -> value):
    @scala.caps.unsafe.untrackedCaptures
    private var work: () -> value = compute

    lazy val value: value =
      val result: value = work()
      work = () => result
      result

  private val cells: Registry.Shared[key, Cell] = Registry.Shared()

  def apply(key: key)(compute: => value): value =
    // Vouched pure: the computation is run at most once, by this call or one concurrent with it,
    // before either returns, and the cell lets go of it then.
    val fresh: Cell = new Cell(scala.caps.unsafe.unsafeAssumePure(() => compute))

    val cell: Cell = cells(_.establish(key)(fresh))
    cell.value

  // Lets go of the value of every key `stale` says, so that nothing here keeps it from being
  // collected; a key asked for again is computed again.
  def forget(stale: key -> Boolean): Unit =
    cells: registry =>
      registry.keys.to[List].filter(stale(_)).each(registry.remove(_))

  // How many keys have a value, or are having one computed.
  def size: Int = cells(_.size)
