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
import collations.codepointCollation
import dysasymptotics.linearSize
import filesystemBackends.javaBaseFilesystem
import probates.cancelProbate
import pyrocosm.Filing
import soundness.collationComparable
import sortingAlgorithms.timsort

// What the API documentation is attached to: a tracker whose issues the pages show, attached by
// `fuel sync github owner/repo` or a `sync github owner/repo` line of the configuration, and
// synced from then on. What a sync has learned of a target — the ETag and the time of the last
// change it saw, by which the next poll asks only for what changed, and the open issues — is
// kept in the project's state, so that a daemon started afresh shows the issues at once and
// asks the tracker only for what is new.
object Sync:
  enum Target derives Discernible:
    case Github(owner: Text, repository: Text)

    // As the configuration and the command write it.
    def text: Text = this match
      case Github(owner, repository) => t"github $owner/$repository"

    // As a file is named for it.
    def slug: Text = this match
      case Github(owner, repository) => t"github-$owner-$repository"

  object Target:
    // The words of a `sync` line or command: the kind, then what it names.
    def parse(words: List[Text]): Optional[Target] = words match
      case List(kind, name) if kind == t"github" => name.cut(t"/") match
        case List(owner, repository) if owner != t"" && repository != t"" =>
          Github(owner, repository)

        case _ => Unset

      case _ => Unset

  // What a sync of one target has learned, persisted whole after every successful fetch:
  // `since` is the latest change the tracker reported, written as it wrote it; `issues` are
  // the open ones alone, since a closure drops an issue as it arrives.
  case class State
    ( target: Text,
      etag:   Optional[Text] = Unset,
      since:  Optional[Text] = Unset,
      issues: List[Issue]    = Nil )

  object State:
    def encode(state: State): Text = state.tel.show
    def decode(text: Text): Optional[State] = safely(text.read[Tel].as[State])

  // The project's sync directory: within what Fuel keeps for the project which cannot be made
  // again (`Fuel.projectState`), since a target attached by `fuel sync github` is attached by
  // its state being there, and nothing else says that it is. It is not in the repository.
  // `Unset` where the environment names no home for it: nothing is kept then, and each sync
  // begins from nothing.
  def directory(root: Text)(using Environment): Optional[Text] =
    Fuel.projectState(root).let: (state: Path on Linux) =>
      val directory: Text = t"${state.encode}/sync"
      adopt(former(root), directory)
      directory

  // Where the states were kept before they were the project's state: within its cache, and,
  // where there was no cache directory, in a `.fuel` directory of the repository.
  private def former(root: Text)(using Environment): List[Text] =
    val cached: List[Text] = Fuel.projectCache(root).lay(Nil: List[Text]):
      (cache: Path on Linux) => List(t"${cache.encode}/sync")

    cached + List(t"$root/.fuel/sync")

  // The states a directory keeps, each a file.
  private def kept(directory: Text): List[Text] =
    safely(directory.as[Path on Linux].children.to[List].map(_.encode)).or(Nil)
    . filter(_.ends(t".tel"))

  // The states of the first of the `former` directories which has any, copied into a sync
  // directory which has none: what was attached before the directory moved is attached still.
  // Once it has a state of its own, the former ones are never read again.
  private[fuel] def adopt(former: List[Text], directory: Text): Unit =
    if kept(directory).nil then
      former.map(kept(_)).filter(!_.nil).head.let: (files: List[Text]) =>
        files.each: (file: Text) =>
          val name: Text = file.cut(t"/").reverse.head.or(file)

          safely(file.as[Path on Linux]).let(Filing.text(_)).let: (text: Text) =>
            safely(t"$directory/$name".as[Path on Linux]).let(Filing.replace(_, text))

  def file(directory: Optional[Text], target: Target): Optional[Text] =
    directory.let: (directory: Text) => t"$directory/${target.slug}.tel"

  def load(file: Optional[Text]): Optional[State] =
    file.let { (file: Text) => safely(file.as[Path on Linux]) }.let(Filing.text(_))
    . let(State.decode(_))

  // Kept whole, its directory made if there is none; a state which cannot be kept, or which
  // there is nowhere to keep, is fetched again by the next poll.
  def save(file: Optional[Text], state: State): Unit =
    val path: Optional[Path on Linux] = file.let: (file: Text) => safely(file.as[Path on Linux])
    path.let(Filing.replace(_, State.encode(state)))
    ()

  // The targets attached: the configuration's, and those synced before, whose state is kept.
  def targets(configured: List[Target], directory: Optional[Text]): List[Target] =
    val files: List[Text] = directory.lay(Nil: List[Text])(kept(_))

    val attached: List[Target] = files.bind: (file: Text) =>
      load(file).let(_.target).let { text => Target.parse(text.cut(t" ")) }.lay(Nil)(List(_))

    (configured + attached).distinct

  // The state after a fetch: each issue fetched replaces the one of its number, or is dropped
  // when it is closed; `since` moves to the latest change seen (the tracker's timestamps are
  // ISO 8601 in UTC, so the latest is the greatest as text), and the ETag is the response's.
  def merge(state: State, fetched: List[Issue], etag: Optional[Text]): State =
    val numbers: Set[Int] = fetched.map(_.number).to[Set]
    val kept: List[Issue] = state.issues.filter { issue => !numbers.has(issue.number) }
    val all: List[Issue] = kept + fetched.filter(_.open)
    val issues: List[Issue] = all.order(_.number)
    val seen: List[Text] = state.since.lay(Nil)(List(_)) + fetched.map(_.updated)
    val latest: Optional[Text] = seen.maximize(identity(_))
    State(state.target, etag.or(state.etag), latest, issues)

  // What a poll of a target found: the state after it, how many issues it fetched (none when
  // the tracker said nothing changed), and what went wrong, if it failed, in which case the
  // state is as it was.
  case class Fetched(state: State, changed: Optional[Int], failure: Optional[Text])

  // A target polled from its kept state (or from nothing), what changed merged and kept.
  def fetch(target: Target, directory: Optional[Text], token: Optional[Text]): Fetched =
    val path: Optional[Text] = file(directory, target)
    val before: State = load(path).or(State(target.text))

    GitHubIssues.poll(target, token, before) match
      case GitHubIssues.Outcome.Unchanged               => Fetched(before, Unset, Unset)
      case GitHubIssues.Outcome.Failed(message)         => Fetched(before, Unset, message)
      case GitHubIssues.Outcome.Changed(issues, etag)   =>
        Fetched(merge(before, issues, etag).tap { merged => save(path, merged) }, issues.size, Unset)

  // The issues of every attached target, indexed against the API served, published to the
  // pages.
  def publish(states: List[State]): List[(Int, Text)] =
    val scope: Scope = Scope.document(Server.imports, Server.standard)
    val (index, unresolved) = Issue.index(states.bind(_.issues), Server.apis, scope)
    Server.publishIssues(states, index)
    unresolved

  // One poll of every attached target, from the state the daemon holds: what changed is merged,
  // kept and published; a poll which fails leaves the last good state, with its failure noted.
  def refresh(directory: Optional[Text], token: Optional[Text]): Unit =
    val polled: List[State] = Server.syncs.map: (state: State) =>
      Target.parse(state.target.cut(t" ")).lay(state): (target: Target) =>
        GitHubIssues.poll(target, token, state) match
          case GitHubIssues.Outcome.Unchanged =>
            state

          case GitHubIssues.Outcome.Changed(issues, etag) =>
            merge(state, issues, etag).tap { merged => save(file(directory, target), merged) }

          case GitHubIssues.Outcome.Failed(message) =>
            Server.notice(t"the issues of ${target.text} could not be fetched: $message")
            state

    if polled != Server.syncs then publish(polled)

  val interval = 10*Minute

  private val watching: Atomic.Bool = Atomic.Bool(false)

  // The daemon's refresher, started once: every ten minutes, while the dashboard is served, the
  // attached targets are polled, which asks the tracker only for what changed since the last
  // time, and costs nothing of its rate limit when nothing has.
  def watch(directory: Optional[Text], token: Optional[Text])(using Monitor): Unit =
    if watching.replace(false, true) then
      async:
        while true do
          if pyrocosm.Tool.services.exists { (name, _) => name == t"fuel/serve" } then refresh(directory, token)
          snooze(interval)
