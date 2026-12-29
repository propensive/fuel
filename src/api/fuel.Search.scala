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

import pyrocosm.Control
import dysasymptotics.linearSize
import soundness.collationComparable
import soundness.collations.codepointCollation
import soundness.sortingAlgorithms.timsort

// A search of an `Api`, built once for it (`Api.search`): every declaration is an entry, and
// every criterion of a query is a set of entries which the index has, or makes from what it
// has, so that a query costs what it finds and not what there is to look through.
//
// - A type: each entry has the id in the `Lattice` of the type it returns and of each type it
//   accepts, and the entries are posted by those ids, so that `+T` is the union of the postings
//   of every type beneath `T`, and `-T` of every type above it.
// - A name: every simple name and keyword is a term, kept with the others of its length. A
//   name finds the terms the fewest edits from it, of two or fewer, whatever their case; only
//   those whose length is within two of its own are looked at, and most of those are passed
//   over by the letters they have. A backticked name is looked up exactly.
// - A kind, a form or a modifier: the entries of each are a set made with the index.
// - A package: the entities are also kept in the order of their keys as a query writes them,
//   in which what is within a package is a range.
//
// The sets are intersected, and the hits read from what is left in order: those named exactly
// first, then the project's own before its dependencies', then by key — and no further than a
// `limit`, while `count` says how many there are. A word being typed is completed from the
// names in order, where those which begin with it are a range too.
//
// Type arguments are compared structurally, variance aside, where the heads coincide
// (`+List[Int]` against a `List[Int]`); where the hit's type is a strict subtype of the query's
// (`Doc` against `+Shape[Int]`), its direct parents are consulted (`Doc extends Shape[Int]`),
// and no further. A `-T[…]` against a strict supertype matches by head alone.
object Search:
  case class Hit(entity: Api.Entity, declaration: Api.Declaration, exact: Boolean)
  // The declarations found, what could be said of the query, and the glossary's terms a name
  // of the query names.
  // `count` is how many declarations were found, of which `hits` are the first asked for.
  case class Outcome
    ( hits: List[Hit], count: Int, notices: List[Text], terms: List[Glossary.Term] = Nil )

  // The names of the universal types, which have no entity, and the keys they stand for.
  private val universal: Map[Text, Text] =
    Map
      ( t"Any" -> Lattice.any, t"Matchable" -> Lattice.matchable, t"AnyRef" -> Lattice.anyRef,
        t"Object" -> Lattice.obj, t"AnyVal" -> Lattice.anyVal, t"Nothing" -> Lattice.nothing,
        t"Null" -> Lattice.nul )

  private case class Entry
    ( entity:      Api.Entity,
      declaration: Api.Declaration,
      result:      Optional[Api.Shape],   // expanded
      resultHead:  Int,                   // -1 for none
      params:      List[Api.Shape],
      paramHeads:  List[Int] )

  // The most meanings a written type's arguments are tried in, and the most completions offered.
  private val alternatives: Int = 64
  private val completed: Int = 20

  def build(api: Api): Search = new Search(api, api.lattice)

  // The entries a criterion admits, by their indices: a set of bits, which never changes, so
  // that two criteria are met, or one and not another, a word of bits at a time.
  private final class Marks(val bits: Bitset):
    def marked(index: Int): Boolean = bits.has(index.z)
    def count: Int = bits.size

    // These marks with another's; those which another has; and those which it has not.
    def also(other: Marks): Marks = Marks(bits + other.bits)
    def among(other: Marks): Marks = Marks(bits.intersect(other.bits))
    def besides(other: Marks): Marks = Marks(bits.except(other.bits))

    // The indices marked, in order.
    def indices: Iterator[Ordinal]^ = Bitset.traversable.traverse(bits)

  private object Marks:
    val none: Marks = Marks(Bitset.empty)

    // Every index below a size.
    def all(size: Int): Marks = Marking().tap(_.span(0, size)).marks()

  // Marks as they are made: the indices and the runs of indices to be marked, kept as they are
  // met, and set together when the marks are asked for, since a set of bits is filled in one
  // block and is fixed thereafter. One is one thread's.
  private final class Marking():
    @scala.caps.unsafe.untrackedCaptures
    private var singles: List[Int] = Nil

    @scala.caps.unsafe.untrackedCaptures
    private var runs: List[(Int, Int)] = Nil

    def mark(index: Int): Unit = singles = index :: singles
    def span(from: Int, until: Int): Unit = if from < until then runs = (from, until) :: runs

    // Every index a head is posted with, marked.
    def post(postings: Postings, head: Int): Unit =
      val until: Int = postings.until(head)

      def recur(at: Int): Unit = if at < until then
        mark(postings.indices.readUnchecked(at))
        recur(at + 1)

      recur(postings.from(head))

    def marks(): Marks =
      val singles: List[Int] = this.singles
      val runs: List[(Int, Int)] = this.runs

      val bits: Bitset = Bitset.build: bits =>
        def run(at: Int, until: Int): Unit = if at < until then
          bits.add(at.z)
          run(at + 1, until)

        singles.each { (index: Int) => bits.add(index.z) }
        runs.each { (from: Int, until: Int) => run(from, until) }

      Marks(bits)

  // The indices of the entries, in order, by a head they have: those of a head are the
  // `indices` from the head's place in `starts` to the next's.
  private final class Postings(starts: Array[Int], val indices: Array[Int]):
    def from(head: Int): Int = starts.readUnchecked(head)
    def until(head: Int): Int = starts.readUnchecked(head + 1)

  // An entity's key as a query writes it, with the entity's place among those searched.
  private final class Reach(val path: String, val ordinal: Int)

  // A name or a keyword in upper case, which is how one is compared with another whatever its
  // case; the letters it has, as bits, which two names a few edits apart mostly share; and the
  // places of the entities it is the name or a keyword of.
  private final class Term(val folded: String, val signature: Long, val ordinals: Array[Int])

  private def sign(text: String): Long =
    def recur(at: Int, bits: Long): Long =
      if at >= text.length then bits else recur(at + 1, bits | (1L << (text.charAt(at) & 63)))

    recur(0, 0L)

  private def ints(list: java.util.ArrayList[Integer]): Array[Int] =
    val array = Array.allocate[Int](list.size)

    def recur(at: Int): Unit = if at < list.size then
      array(at) = list.get(at).nn.intValue
      recur(at + 1)

    recur(0)
    Array.freeze(array)

  private def texts(list: java.util.ArrayList[String]): Array[Text] =
    val array = Array.allocate[Text](list.size)

    def recur(at: Int): Unit = if at < list.size then
      array(at) = list.get(at).nn.tt
      recur(at + 1)

    recur(0)
    Array.freeze(array)

  // The first place in a sorted array of a text which is not before another.
  private def place(sorted: Array[Text], text: Text): Int =
    def recur(low: Int, high: Int): Int =
      if low >= high then low
      else
        val middle: Int = (low + high) >>> 1
        if sorted.readUnchecked(middle).s.compareTo(text.s) < 0 then recur(middle + 1, high)
        else recur(low, middle)

    recur(0, sorted.length)

  // Names to complete a stem from: in order, and in the order of their lower case, each with
  // its place in the first. Those which begin with a stem as it is written are together in the
  // first order, and those which begin with it in any case are together in the second.
  private final class Roll(sorted: Array[Text], lowered: Array[Text], ranks: Array[Int]):
    // The first `most` names which begin with a stem: those which begin with it as it is
    // written, in order, before those which begin with it in another case, in order.
    def complete(stem: Text, most: Int): List[Text] =
      def written(at: Int, room: Int, found: List[Text]): List[Text] =
        if room <= 0 || at >= sorted.length || !sorted.readUnchecked(at).starts(stem) then found
        else written(at + 1, room - 1, sorted.readUnchecked(at) :: found)

      val exact: List[Text] = written(place(sorted, stem), most, Nil).reverse
      val room: Int = most - exact.size
      val lower: Text = stem.lower

      def others(at: Int, found: List[Int]): List[Int] =
        if at >= lowered.length || !lowered.readUnchecked(at).starts(lower) then found
        else
          val rank: Int = ranks.readUnchecked(at)
          val written: Boolean = sorted.readUnchecked(rank).starts(stem)
          others(at + 1, if written then found else rank :: found)

      if room <= 0 then exact
      else exact + others(place(lowered, lower), Nil).sort.keep(room).map(sorted.readUnchecked(_))

  private final class Fold(val lower: String, val rank: Int)

  private def roll(names: List[Text]): Roll =
    val list: java.util.ArrayList[String] = java.util.ArrayList(names.size)
    names.each: name =>
      list.add(name.s)

    list.sort(null)
    val sorted: Array[Text] = texts(list)
    val folds: java.util.ArrayList[Fold] = java.util.ArrayList(sorted.length)

    def fold(rank: Int): Unit = if rank < sorted.length then
      folds.add(Fold(sorted.readUnchecked(rank).lower.s, rank))
      fold(rank + 1)

    fold(0)

    val byLower: java.util.Comparator[Fold] = (left, right) =>
      val order: Int = left.nn.lower.compareTo(right.nn.lower)
      if order != 0 then order else left.nn.rank - right.nn.rank

    folds.sort(byLower)
    val lowers: java.util.ArrayList[String] = java.util.ArrayList(sorted.length)
    val ranks: java.util.ArrayList[Integer] = java.util.ArrayList(sorted.length)

    def spread(at: Int): Unit = if at < folds.size then
      lowers.add(folds.get(at).nn.lower)
      ranks.add(Integer.valueOf(folds.get(at).nn.rank))
      spread(at + 1)

    spread(0)
    Roll(sorted, texts(lowers), ints(ranks))

// The entries are read with `readUnchecked`, by an index below their count, which is where every
// posting comes from.
final class Search private (api: Api, lattice: Lattice):
  import Search.*

  private def headId(shape: Api.Shape): Int = Lattice.head(shape).let(lattice.id(_)).or(-1)

  // Whether an entity is a type, or declares one; whether it is a package or an object.
  private def isType(e: Api.Entity): Boolean =
    e.template.present || e.declarations.exists(_.kind.isType)

  private def container(e: Api.Entity): Boolean =
    e.isPackage || e.definition.let(_.kind == Api.Kind.Object).or(false)

  // The entities a name has, by the API's index of names.
  private def ofName(name: Text): List[Api.Entity] = api.byName.at(name).or(Nil)

  // The entities searched, in the order of their keys, and their declarations, each an entry:
  // an entity's are those from its place in `firsts` to the next's.
  private val indexed: Array[Api.Entity] =
    api.entities.values.filter { e => !e.hidden && !e.isParameter }.order(_.key).to[Array]

  private val entries: Array[Entry] =
    indexed.to[List].bind: entity =>
      entity.declarations.map: declaration =>
        val provided: Optional[Api.Shape] =
          if declaration.kind == Api.Kind.Given then declaration.provides else Unset

        val returns: Optional[Api.Shape] = declaration.returns.or(provided)
        val result: Optional[Api.Shape] = returns.let(api.expand(_))
        val params: List[Api.Shape] = declaration.accepts.map(api.expand(_))
        Entry(entity, declaration, result, result.let(headId(_)).or(-1), params, params.map(headId))

    . to[Array]

  private val firsts: Array[Int] =
    val array = Array.allocate[Int](indexed.length + 1)

    def recur(ordinal: Int, first: Int): Unit =
      array(ordinal) = first

      if ordinal < indexed.length
      then recur(ordinal + 1, first + indexed.readUnchecked(ordinal).declarations.size)

    recur(0, 0)
    Array.freeze(array)

  // Every entry of the entities at some places, marked.
  private def spread(marks: Marking, ordinals: Array[Int]): Unit =
    def recur(at: Int): Unit = if at < ordinals.length then
      val ordinal: Int = ordinals.readUnchecked(at)
      marks.span(firsts.readUnchecked(ordinal), firsts.readUnchecked(ordinal + 1))
      recur(at + 1)

    recur(0)

  private def entry(index: Int): Entry = entries.readUnchecked(index)

  // The entries posted by each head they have: counted, so that each head's have a place, and
  // then put there.
  //
  // An array still being filled is read through `raw` in the methods within this one: what
  // `readUnchecked` takes, a read-only array, is a capability of the method which reads, and an
  // array made outside it cannot flow into one.
  private def postings(heads: Entry => List[Int]): Postings =
    val starts = Array.allocate[Int](lattice.size + 1)

    def count(index: Int): Unit = if index < entries.length then
      def tally(heads: List[Int]): Unit = heads match
        case head :: more =>
          if head >= 0 then starts(head + 1) = starts.raw(head + 1) + 1
          tally(more)

        case Nil =>
          ()

      tally(heads(entry(index)).distinct)
      count(index + 1)

    count(0)

    def accumulate(id: Int): Unit = if id < lattice.size then
      starts(id + 1) = starts.raw(id + 1) + starts.raw(id)
      accumulate(id + 1)

    accumulate(0)

    val next = Array.allocate[Int](lattice.size + 1)
    val indices = Array.allocate[Int](starts.raw(lattice.size))

    def copy(id: Int): Unit = if id <= lattice.size then
      next(id) = starts.raw(id)
      copy(id + 1)

    copy(0)

    def put(index: Int): Unit = if index < entries.length then
      def place(heads: List[Int]): Unit = heads match
        case head :: more =>
          if head >= 0 then
            indices(next.raw(head)) = index
            next(head) = next.raw(head) + 1

          place(more)

        case Nil =>
          ()

      place(heads(entry(index)).distinct)
      put(index + 1)

    put(0)
    Postings(Array.freeze(starts), Array.freeze(indices))

  private val byResult: Postings = postings: entry =>
    if entry.resultHead < 0 then Nil else List(entry.resultHead)

  private val byParam: Postings = postings(_.paramHeads)

  // The entries of the project's own, those which declare a type, and those of each kind and
  // of each modifier: every criterion which is not a name or a type is one of these, or a few
  // of them together, so that none is asked of an entry at a time.
  private val
    ( owned:    Marks,
      types:    Marks,
      kinds:    java.util.HashMap[Api.Kind, Marks],
      modified: java.util.HashMap[Text, Marks] ) =

    val owned: Marking = Marking()
    val types: Marking = Marking()
    val kinds: java.util.HashMap[Api.Kind, Marking] = java.util.HashMap()
    val modified: java.util.HashMap[Text, Marking] = java.util.HashMap()

    def marking[key](index: java.util.HashMap[key, Marking], key: key): Marking =
      val found: Marking | Null = index.get(key)
      if found == null then Marking().tap(index.put(key, _)) else found

    def settled[key](index: java.util.HashMap[key, Marking]): java.util.HashMap[key, Marks] =
      val marks: java.util.HashMap[key, Marks] = java.util.HashMap()
      index.forEach { (key, marking) => marks.put(key, marking.nn.marks()) }
      marks

    def recur(index: Int): Unit = if index < entries.length then
      val entry: Entry = this.entry(index)
      if entry.entity.own then owned.mark(index)
      if entry.declaration.kind.isType then types.mark(index)
      marking(kinds, entry.declaration.kind).mark(index)
      entry.declaration.modifiers.each(marking(modified, _).mark(index))
      recur(index + 1)

    recur(0)
    (owned.marks(), types.marks(), settled(kinds), settled(modified))

  private def marked[key](index: java.util.HashMap[key, Marks], key: key): Optional[Marks] =
    val found: Marks | Null = index.get(key)
    if found == null then Unset else found

  // The entities, in the order of their keys with every `#` a `.`, which is how a package or
  // an object is written in a query, each with its place among those searched: what is within
  // a package is a range of `paths`.
  private val (paths: Array[Text], pathOrdinals: Array[Int]) =
    val keyed: java.util.ArrayList[Reach] = java.util.ArrayList(indexed.length)

    def fill(ordinal: Int): Unit = if ordinal < indexed.length then
      keyed.add(Reach(indexed.readUnchecked(ordinal).key.s.replace('#', '.').nn, ordinal))
      fill(ordinal + 1)

    fill(0)
    val byPath: java.util.Comparator[Reach] = (left, right) => left.nn.path.compareTo(right.nn.path)
    keyed.sort(byPath)
    val paths: java.util.ArrayList[String] = java.util.ArrayList(keyed.size)
    val ordinals: java.util.ArrayList[Integer] = java.util.ArrayList(keyed.size)

    def spread(at: Int): Unit = if at < keyed.size then
      paths.add(keyed.get(at).nn.path)
      ordinals.add(Integer.valueOf(keyed.get(at).nn.ordinal))
      spread(at + 1)

    spread(0)
    (texts(paths), ints(ordinals))

  // The entries of a package or an object, as a query writes it, and of all within it: those
  // of that path, and those of every path which goes on from it after a `.` — which are all
  // the paths before one which would go on after a `/`, the character after `.`.
  private def within(pkg: Text): Marks =
    val marks: Marking = Marking()

    def span(from: Int, until: Int): Unit = if from < until then
      val ordinal: Int = pathOrdinals.readUnchecked(from)
      marks.span(firsts.readUnchecked(ordinal), firsts.readUnchecked(ordinal + 1))
      span(from + 1, until)

    def alike(at: Int): Int =
      if at < paths.length && paths.readUnchecked(at) == pkg then alike(at + 1) else at

    val first: Int = place(paths, pkg)
    span(first, alike(first))
    span(place(paths, t"$pkg."), place(paths, t"$pkg/"))
    marks.marks()

  // The places of the entities of each name, and of those with each keyword, which is in lower
  // case: a name is one whether or not an entity of it is searched, since a name which is a
  // hidden entity's alone is found, and finds nothing.
  private val names: java.util.HashMap[Text, Array[Int]] = java.util.HashMap()
  private val keywords: java.util.HashMap[Text, Array[Int]] = java.util.HashMap()

  // Every name and every keyword, the shortest first, so that those whose lengths are near a
  // word's are together: `lengths` has the place of the first of each length or longer.
  // `signatures` are the terms' own, apart, since most are passed over by theirs alone.
  private val (terms: Array[Term], signatures: Array[Long], lengths: Array[Int]) =
    type Places = java.util.ArrayList[Integer]
    val named: java.util.HashMap[Text, Places] = java.util.HashMap()
    val keyed: java.util.HashMap[Text, Places] = java.util.HashMap()

    def places(index: java.util.HashMap[Text, Places], key: Text): Places =
      val found: Places | Null = index.get(key)
      if found == null then java.util.ArrayList[Integer]().tap(index.put(key, _)) else found

    def words(entity: Api.Entity): List[Text] = entity.doc.lay(Nil)(_.keywords.map(_.lower))

    api.entities.values.each: entity =>
      places(named, entity.name)
      words(entity).each(places(keyed, _))

    def post(ordinal: Int): Unit = if ordinal < indexed.length then
      val entity: Api.Entity = indexed.readUnchecked(ordinal)
      places(named, entity.name).add(Integer.valueOf(ordinal))
      words(entity).each(places(keyed, _).add(Integer.valueOf(ordinal)))
      post(ordinal + 1)

    post(0)

    val all: java.util.ArrayList[Term] = java.util.ArrayList(named.size + keyed.size)

    named.forEach: (name, places) =>
      val ordinals: Array[Int] = ints(places.nn)
      names.put(name.nn, ordinals)
      val folded: String = name.nn.upper.s
      all.add(new Term(folded, sign(folded), ordinals))

    keyed.forEach: (keyword, places) =>
      val ordinals: Array[Int] = ints(places.nn)
      keywords.put(keyword.nn, ordinals)
      val folded: String = keyword.nn.upper.s
      all.add(new Term(folded, sign(folded), ordinals))

    val byLength: java.util.Comparator[Term] = (left, right) =>
      left.nn.folded.length - right.nn.folded.length

    all.sort(byLength)
    val longest: Int = if all.isEmpty then 0 else all.get(all.size - 1).nn.folded.length
    val terms = Array.allocate[Term](all.size)
    val signatures = Array.allocate[Long](all.size)
    val lengths = Array.allocate[Int](longest + 2)

    // Each term is put in its place, and is the first of every length from the one before's,
    // exclusive, to its own.
    def fill(at: Int, length: Int): Unit =
      if at >= all.size then
        if length < longest + 2 then
          lengths(length) = at
          fill(at, length + 1)
      else
        val term: Term = all.get(at).nn

        if length <= term.folded.length then
          lengths(length) = at
          fill(at, length + 1)
        else
          terms(at) = term
          signatures(at) = term.signature
          fill(at + 1, length)

    fill(0, 0)
    (Array.freeze(terms), Array.freeze(signatures), Array.freeze(lengths))

  // The place of the first term of a length or longer.
  private def from(length: Int): Int =
    if length <= 0 then 0
    else if length >= lengths.length then terms.length
    else lengths.readUnchecked(length)

  private def ordinals(index: java.util.HashMap[Text, Array[Int]], key: Text)
  :   Optional[Array[Int]] =

    val found: Array[Int] | Null = index.get(key)
    if found == null then Unset else found

  // The entries a name finds, and whether it names them exactly. A backticked name finds the
  // entities of the name, and those with it as a keyword. Any other finds the entities whose
  // name or keyword is the fewest edits from it, whatever its case, of two or fewer: every term
  // whose length is within two of the name's is looked at once, most passed over by the letters
  // they have, and the rest measured against the least distance found so far.
  private def named(name: Query.Name): (Marks, Boolean) =
    if name.exact then
      val marks: Marking = Marking()
      ordinals(names, name.text).let(spread(marks, _))
      ordinals(keywords, name.text.lower).let(spread(marks, _))
      (marks.marks(), true)
    else
      val sought: String = name.text.upper.s
      val signature: Long = sign(sought)
      // The one row every term is measured in: it is written to, so its type is left to be
      // inferred, as each array filled here is before it is frozen.
      val row = Array.allocate[Int](sought.length + 3)

      // How many edits make one text another, or more than `bound` where it is more:
      // Levenshtein's distance, a row at a time in the one `row`, given up at a row which is
      // beyond the bound throughout, as every row after it would be.
      def distance(left: String, right: String, bound: Int): Int =
        val width: Int = right.length

        def first(column: Int): Unit = if column <= width then
          row(column) = column
          first(column + 1)

        first(0)

        def cells(line: Int, column: Int, diagonal: Int, least: Int): Int =
          if column > width then least
          else
            val above: Int = row.raw(column)
            val cost: Int = if left.charAt(line - 1) == right.charAt(column - 1) then 0 else 1
            val cell: Int = (diagonal + cost).min(above + 1).min(row.raw(column - 1) + 1)
            row(column) = cell
            cells(line, column + 1, above, least.min(cell))

        def lines(line: Int): Int =
          if line > left.length then row.raw(width)
          else
            val diagonal: Int = row.raw(0)
            row(0) = line
            if cells(line, 1, diagonal, line) > bound then bound + 1 else lines(line + 1)

        lines(1)

      val same: Marking = Marking()
      val near: Marking = Marking()
      val far: Marking = Marking()

      def nearest(edits: Int): Marking =
        if edits == 0 then same else if edits == 1 then near else far

      def scan(at: Int, until: Int, best: Int): Int =
        if at >= until then best
        else
          val bound: Int = best.min(2)

          if java.lang.Long.bitCount(signatures.readUnchecked(at)^signature) > 2*bound
          then scan(at + 1, until, best)
          else
            val term: Term = terms.readUnchecked(at)
            val edits: Int = distance(sought, term.folded, bound)

            if edits > bound then scan(at + 1, until, best)
            else
              spread(nearest(edits), term.ordinals)
              scan(at + 1, until, edits)

      val best: Int = scan(from(sought.length - 2), from(sought.length + 3), 3)
      (if best > 2 then Marks.none else nearest(best).marks(), best == 0)

  // The last segment of a dotted name.
  private def leaf(key: Text): Text = key.cut(t".").last

  // The keys a written type name may mean: a universal type's, a qualified key as written (its
  // `#`s written as `.`), or every type entity of the simple name, aliases among them.
  private def keysOf(name: Text): List[Text] = universal.at(name).lay(typesNamed(name))(List(_))

  // The keys a written type name which is no universal type's may mean.
  private def typesNamed(name: Text): List[Text] =
    val simple: Text = leaf(name)
    val dotted: Boolean = name.contains('.')

    val entities: List[Text] =
      ofName(simple).filter(isType).map(_.key).filter: key =>
        !dotted || key.s.replace('#', '.').nn.tt == name

    val java: List[Text] =
      Lattice.javaKeys.filter: key => key == name || (!dotted && leaf(key) == simple)

    val primitive: List[Text] =
      Lattice.primitives.filter: key =>
        key == name || (!dotted && key == t"scala.$simple")

    (entities + java + primitive).distinct

  // Every shape a written type may mean, expanded: each key its name may be, with each
  // combination of what its arguments may be — a simple name is ambiguous across packages, and
  // so is each argument — to a bound which keeps a query's work small.
  private def shapesOf(query: Query.TypeQuery): List[Api.Shape] =
    val keys: List[Text] = keysOf(query.name)

    val combinations: List[List[Api.Shape]] =
      query.args.fold[List[List[Api.Shape]]](List(Nil)): (combinations, arg) =>
        val found: List[Api.Shape] = shapesOf(arg)
        val options: List[Api.Shape] = if found.nil then List(Api.Shape.Other) else found

        combinations.bind { prefix => options.map { option => prefix + List(option) } }
        . keep(Search.alternatives)

    val shapes: List[Api.Shape] = keys.bind: key =>
      combinations.map: args => api.expand(Api.Shape.Named(key, args))

    shapes.distinct

  private def resolve(query: Query.TypeQuery): List[(Int, Api.Shape)] =
    shapesOf(query).bind: shape =>
      val head: Int = headId(shape)
      if head < 0 then Nil else List((head, shape))

  // Whether two expanded shapes agree, argument by argument, variance aside.
  private def same(left: Api.Shape, right: Api.Shape): Boolean = (left, right) match
    case (Api.Shape.Named(k1, as1), Api.Shape.Named(k2, as2)) =>
      k1 == k2 && as1.size == as2.size && as1.zip(as2).all(same(_, _))

    case _ => false

  // Whether a strict subtype of a query's type, which has arguments, is that type by what its
  // own direct parents say, and no further.
  private def inherits(key: Text, query: Api.Shape): Boolean = query match
    case Api.Shape.Named(queryKey, _) =>
      val parents: List[Api.Shape] =
        api(key).let(_.template).let(_.parentShapes).or(Nil).map(api.expand(_))

      parents.exists:
        case parent@Api.Shape.Named(key, _) => key == queryKey && same(parent, query)
        case _                              => false

    case _ =>
      false

  // Every simple name, for completion by its beginning; every name a type has; and every name
  // a package or an object has.
  private val named: Roll = roll(api.byName.keys.to[List])

  private val typed: Roll =
    val named: List[Text] = api.byName.keys.to[List].filter(ofName(_).exists(isType))
    roll((named + universal.keys.to[List] + Lattice.primitives.map(_.skip(6))).distinct)

  private val containing: Roll =
    roll(api.byName.keys.to[List].filter(ofName(_).exists(container)))

  // What may complete the word before the caret: after `+` or `-`, or within the type there, a
  // type's name; after `/`, a package's or an object's; elsewhere a name or a keyword.
  def completions(text: Text, caret: Int): List[Control.Field.Completion] =
    val at: Int = caret.min(text.length).max(0)
    def char(index: Int): Optional[Char] = text.at(index.z)

    def wordly(index: Int): Boolean =
      char(index).let { (char: Char) => char.isLetterOrDigit || char == '_' }.or(false)

    def begin(index: Int): Int = if index > 0 && wordly(index - 1) then begin(index - 1) else index
    val start: Int = begin(at)
    val stem: Text = text.segment(start.z till at.z)

    if stem == t"" then Nil else
      // The sigil which governs the word: the nearest `+`, `-` or `/` before it, unless a space
      // at depth zero has ended its term.
      def governing(index: Int, depth: Int): Optional[Char] = char(index).let:
        case ']' | ')' | '}'     => governing(index - 1, depth + 1)
        case '[' | '(' | '{'     => governing(index - 1, (depth - 1).max(0))
        case c if c.isWhitespace => if depth > 0 then governing(index - 1, depth) else Unset
        case '+' | '-' | '/'     => char(index)
        case _                   => governing(index - 1, depth)

      val sigil: Optional[Char] = governing(start - 1, 0)
      sigil match
        case '+' | '-' =>
          typed.complete(stem, Search.completed).map: name =>
            val entity: Optional[Api.Entity] = ofName(name).seek(_.template.present)
            val key: Text = entity.let(_.key).or(universal.at(name).or(t"scala.$name"))
            Control.Field.Completion(name, t"type", key)

        case '/' =>
          containing.complete(stem, Search.completed).map: name =>
            val key: Text = ofName(name).seek(container).let(_.key).or(name)
            Control.Field.Completion(name, t"package", key)

        case _ =>
          val keywords: List[Control.Field.Completion] =
            Query.Keyword.all.keys.to[List].filter(_.lower.starts(stem.lower)).sort.map: word =>
              Control.Field.Completion(word, t"keyword", t"")

          val entities: List[Control.Field.Completion] =
            named.complete(stem, Search.completed).map: name =>
              val first: Optional[Api.Entity] = ofName(name).head
              val kind: Text = first.let(_.declarations.head).let(_.kind.keyword).or(t"")
              Control.Field.Completion(name, kind, first.let(_.key).or(t""))

          keywords + entities

  // The declarations a query finds, or the first `limit` of them, with how many there are.
  def apply(query: Query, glossary: Glossary = Glossary.none, limit: Optional[Int] = Unset)
  :   Outcome =

    // The glossary's terms any name of the query names, once each.
    val terms: List[Glossary.Term] =
      query.names.bind { name => glossary.search(name.text) }.distinct

    // The entries each name admits, and which of them it names exactly.
    val byName: List[(Marks, Boolean)] = query.names.map(named(_))

    val exact: Marks = byName.fold(Marks.none): (exact: Marks, named: (Marks, Boolean)) =>
      if named(1) then exact.also(named(0)) else exact

    def bare(shape: Api.Shape): Boolean = shape match
      case Api.Shape.Named(_, Nil) => true
      case _                       => false

    // The entries of a posting which a test admits, marked.
    def sift(marks: Marking, postings: Postings, head: Int)(admits: Entry => Boolean): Unit =
      val until: Int = postings.until(head)

      def recur(at: Int): Unit = if at < until then
        val index: Int = postings.indices.readUnchecked(at)
        if admits(entry(index)) then marks.mark(index)
        recur(at + 1)

      recur(postings.from(head))

    // A type without arguments admits everything posted beneath it. With them, a result of the
    // type itself is compared with it, and one of a strict subtype is admitted by what the
    // subtype's parents say, which is the same for everything posted under the subtype.
    val results: List[(Marks, List[(Int, Api.Shape)])] = query.results.map: typeQuery =>
      val resolved: List[(Int, Api.Shape)] = resolve(typeQuery)
      val marks: Marking = Marking()

      resolved.each: (head, shape) =>
        lattice.eachBeneath(head): sub =>
          if bare(shape) then marks.post(byResult, sub)
          else if sub == head then sift(marks, byResult, sub)(_.result.lay(false)(same(_, shape)))
          else if byResult.from(sub) < byResult.until(sub) && inherits(lattice.key(sub), shape) then
            sift(marks, byResult, sub): entry =>
              entry.result.or(Api.Shape.Other) match
                case Api.Shape.Named(_, _) => true
                case _                     => false

      (marks.marks(), resolved)

    // A parameter of a strict supertype matches by its head alone, which whatever is posted
    // under the supertype has; one of the type itself is compared with it, where it has
    // arguments.
    val parameters: List[(Marks, List[(Int, Api.Shape)])] = query.parameters.map: typeQuery =>
      val resolved: List[(Int, Api.Shape)] = resolve(typeQuery)
      val marks: Marking = Marking()

      resolved.each: (head, shape) =>
        lattice.eachAbove(head): sup =>
          if bare(shape) || sup != head then marks.post(byParam, sup)
          else sift(marks, byParam, sup): entry =>
            entry.paramHeads.zip(entry.params).exists: (param, shape0) =>
              param == sup && same(shape0, shape)

      (marks.marks(), resolved)

    val unknown: List[Text] =
      (query.results.zip(results) + query.parameters.zip(parameters)).bind:
        case (typeQuery, (_, Nil)) => List(t"There is no type called `${typeQuery.name}`.")
        case _                     => Nil

    val notices: List[Text] = query.warnings + unknown

    // The entries which satisfy every criterion, or every entry where there is none.
    val criteria: List[Marks] = byName.map(_(0)) + results.map(_(0)) + parameters.map(_(0))

    val met: Marks = criteria match
      case first :: more => more.fold(first)(_.among(_))
      case _             => Marks.all(entries.length)

    val kinded: Marks =
      if query.kinds.nil then met else
        val any: Marks = query.kinds.to[List].fold(Marks.none): (any: Marks, kind: Api.Kind) =>
          marked(kinds, kind).lay(any)(any.also(_))

        met.among(any)

    val formed: Marks = query.form.lay(kinded): wanted =>
      if wanted == Query.Form.Type then kinded.among(types) else kinded.besides(types)

    val qualified: Marks = query.modifiers.to[List].fold(formed): (marks: Marks, modifier: Text) =>
      marks.among(marked(modified, modifier).or(Marks.none))

    val candidates: Marks = query.packages.fold(qualified): (marks: Marks, pkg: Text) =>
      marks.among(within(pkg))

    // Exactly-named hits first, then the project's own before its dependencies', then by key,
    // which is the order of the entries: each of the four is a set of its own, read in order
    // for as long as there is room.
    val exacts: Marks = candidates.among(exact)
    val others: Marks = candidates.besides(exact)

    val ranked: List[Marks] =
      List(exacts.among(owned), exacts.besides(owned), others.among(owned), others.besides(owned))

    def gather(marks: Marks, room: Int, found: List[Hit]): (Int, List[Hit]) =
      if room <= 0 then (room, found) else
        marks.indices.keep(room).fold((room, found)): (state: (Int, List[Hit]), at: Ordinal) =>
          val entry: Entry = this.entry(at.n0)
          val hit: Hit = Hit(entry.entity, entry.declaration, exact.marked(at.n0))
          (state(0) - 1, hit :: state(1))

    val (_, hits) =
      ranked.fold((limit.or(Int.MaxValue), List[Hit]())): (state, marks) =>
        gather(marks, state(0), state(1))

    Outcome(hits.reverse, candidates.count, notices, terms)
