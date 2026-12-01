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

import dysasymptotics.linearSize
import codepages.utf8Codepage
import filesystemBackends.javaBaseFilesystem
import httpBackends.javaNetHttp
import internetAccess.online
import logging.silentLogging
import pyrocosm.Filing
import systems.javaBaseSystem

// The browser a presentation is recorded in, installed and driven by fuel: Chrome's headless
// shell, a build of Chrome with no window, published for each platform by Chrome for Testing
// as an archive of one executable and its data. It is kept under `$XDG_CACHE_HOME/fuel/chrome`
// by its version, fetched on first use, once; and it is driven over the DevTools protocol, a
// WebSocket of JSON messages, each command answered by the message with its number.
object Browser:
  // The Chrome for Testing release fuel fetches, pinned so that a recording is reproducible:
  // the same page, drawn by the same browser, is the same frames.
  val version: Text = t"158.0.8127.88"

  // Chrome for Testing's name for the running JVM's platform, as its archives are named;
  // `Unset` where it publishes none.
  def platform(os: Text, arch: Text): Optional[Text] =
    val arm: Boolean = arch.lower == t"aarch64" || arch.lower == t"arm64"
    val intel: Boolean = arch.lower == t"x86_64" || arch.lower == t"amd64"

    if !arm && !intel then Unset
    else if os.lower.contains(t"mac") || os.lower.contains(t"darwin")
    then (if arm then t"mac-arm64" else t"mac-x64")
    else if os.lower.contains(t"linux") then (if arm then t"linux-arm64" else t"linux64")
    else Unset

  def platform: Optional[Text] =
    def property(name: Text): Text = summon[System](name).or(t"")
    platform(property(t"os.name"), property(t"os.arch"))

  def archiveUrl(platform: Text): Text =
    t"https://storage.googleapis.com/chrome-for-testing-public/$version/$platform/chrome-headless-shell-$platform.zip"

  // Where the browser is kept: a directory for each version, so that a new pin is a new
  // download and never a mixture of two.
  case class Home(path: Text):
    def directory: Text = t"$path/$version"
    def binary: Text = t"$directory/chrome-headless-shell"

  def home(using Environment): Optional[Home] =
    Fuel.cacheDirectory.let { (directory: Path on Linux) => Home(t"${directory.encode}/chrome") }

  // The browser's command, as its arguments, so that it can be read and tested: listening for
  // DevTools on a port of its own choosing, which it says on its standard error; with a
  // profile of its own, which is thrown away; drawing one device pixel to a CSS pixel, so
  // that a frame is the size asked for on a display of any density.
  def launchCommand(binary: Text, profile: Text, width: Int, height: Int): List[Text] =
    List
      ( binary, t"--remote-debugging-port=0", t"--user-data-dir=$profile",
        t"--window-size=${width.show},${height.show}", t"--force-device-scale-factor=1",
        t"--hide-scrollbars", t"--no-first-run", t"--disable-extensions", t"about:blank" )

  private def place(path: Text): Optional[Path on Linux] = safely(path.as[Path on Linux])

  // The files of an archive, each with its path less its first directory, which is the
  // archive's own name; a directory, or a path which would climb out of where it is unpacked,
  // is not among them. Read with the JDK's `java.util.zip`.
  def entries(archive: Data): List[(Text, Data)] =
    safely:
      val bytes: scala.Array[Byte] = archive.asInstanceOf[scala.Array[Byte]]
      val stream = java.util.zip.ZipInputStream(java.io.ByteArrayInputStream(bytes))
      val found = scala.collection.mutable.ListBuffer[(Text, Data)]()
      var entry: java.util.zip.ZipEntry | Null = stream.getNextEntry()

      while entry != null do
        val name: Text = entry.nn.getName.nn.tt
        val inner: Text = name.cut(t"/").skip(1).join(t"/")
        val climbing: Boolean = name.cut(t"/").has(t"..") || name.starts(t"/")

        if !entry.nn.isDirectory && !climbing && inner != t"" then
          found += ((inner, stream.readAllBytes().nn.asInstanceOf[Data]))

        entry = stream.getNextEntry()

      found.to(List)

    . or(Nil)

  // The manual way, said when fuel cannot do it.
  def manual(home: Home): List[Text] =
    List
      ( t"To install the browser by hand, unpack the chrome-headless-shell archive of",
        t"  https://googlechromelabs.github.io/chrome-for-testing/",
        t"into ${home.directory}, or name any Chrome or Chromium with the `recordBrowser` setting" )

  // The browser, installed where it is not: its archive fetched and unpacked, the executable
  // made one. `Unset` when it is ready; else what went wrong.
  def ensure(home: Home)(using Stdio): Optional[Text] =
    if onDisk(home.binary) then Unset else platform match
      case platform: Text =>
        Out.println(t"fuel: fetching Chrome's headless shell $version for $platform (once; about 100 MB)")
        val url: Text = archiveUrl(platform)

        safely(url.as[HttpUrl].fetch().receive[Data]).lay(t"$url could not be downloaded"):
          (archive: Data) =>
            val files: List[(Text, Data)] = entries(archive)

            val written: Boolean = !files.nil && files.all: (name: Text, data: Data) =>
              place(t"${home.directory}/$name").lay(false)(Filing.replace(_, data))

            val runnable: Boolean = place(home.binary).lay(false): (path: Path on Linux) =>
              safely(path.executable() = true).present

            if written && runnable then Unset else t"${home.directory} could not be written"

      case _ =>
        t"Chrome for Testing has no headless shell for this platform"

  // A browser running, and the DevTools session of its one page. Each command is a message
  // with a number, answered by the message which begins with that number, as Chrome writes
  // its answers; what arrives between is an event, which nothing here waits for. A screenshot
  // is megabytes of one message, which is why an answer is read as text and not as JSON: the
  // little which is wanted of it is found by where it is.
  // The JDK's `ProcessBuilder` and `java.net.http.WebSocket` are used, and here alone:
  // Soundness has a WebSocket server, and no client.
  class Session
    ( process: java.lang.Process,
      socket:  java.net.http.WebSocket,
      inbox:   java.util.concurrent.LinkedBlockingQueue[String],
      page:    Text ):

    private var counter: Int = 0

    // The answer to a command, as its text; `Unset` if none comes within the time, or the
    // browser has gone.
    def call(method: Text, parameters: Text = t"{}", seconds: Int = 60): Optional[Text] =
      counter += 1
      val id: Int = counter
      val target: Text = if page == t"" then t"" else t""","sessionId":"$page""""
      val message: Text = t"""{"id":${id.show},"method":"$method","params":$parameters$target}"""
      val prefix: String = t"""{"id":${id.show},""".s
      val deadline: Long = java.lang.System.currentTimeMillis + seconds*1000L

      def await(): Optional[Text] =
        val wait: Long = deadline - java.lang.System.currentTimeMillis

        if wait <= 0 || !process.isAlive then Unset
        else inbox.poll(wait.min(500L), java.util.concurrent.TimeUnit.MILLISECONDS) match
          case null                                   => await()
          case text: String if text.startsWith(prefix) => text.tt
          case _                                      => await()

      safely(socket.sendText(message.s, true).nn.join()).let(_ => await())

    // The value of an expression in the page, which is a string; a promise is awaited.
    def evaluate(expression: Text, seconds: Int = 60): Optional[Text] =
      val parameters: Text =
        t"""{"expression":${Session.quoted(expression)},"awaitPromise":true,"returnByValue":true}"""

      call(t"Runtime.evaluate", parameters, seconds).let(Session.value(_))

    // What the page shows, as a PNG.
    def screenshot(): Optional[Data] =
      call(t"Page.captureScreenshot", t"""{"format":"png"}""").let(Session.field(_, t"data")).let:
        (encoded: Text) =>
          safely(java.util.Base64.getDecoder.nn.decode(encoded.s).nn.asInstanceOf[Data])

    def attached(session: Text): Session = Session(process, socket, inbox, session)

    def close(): Unit =
      safely(socket.abort())
      safely(process.destroy())
      safely(process.waitFor(5, java.util.concurrent.TimeUnit.SECONDS))
      safely(if process.isAlive then process.destroyForcibly())

  object Session:
    // A string as JSON writes it.
    def quoted(text: Text): Text =
      val escaped: Text = text.s.flatMap:
        case '"'              => "\\\""
        case '\\'             => "\\\\"
        case '\n'             => "\\n"
        case '\r'             => "\\r"
        case '\t'             => "\\t"
        case char if char < ' ' => String.format("\\u%04x", Int.box(char.toInt)).nn
        case char             => char.toString

      . tt

      t"\"$escaped\""

    // A field of an answer whose value is a string with nothing to escape, as an identifier
    // or Base64 is: what is between its quotes.
    def field(answer: Text, name: Text): Optional[Text] =
      val key: String = t"\"$name\":\"".s
      val start: Int = answer.s.indexOf(key)

      if start < 0 then Unset else
        val from: Int = start + key.length
        val end: Int = answer.s.indexOf('"', from)
        if end < 0 then Unset else answer.s.substring(from, end).nn.tt

    // The value an evaluation answers with, `result.result.value`, which is a string's text;
    // `Unset` for an evaluation which threw, or whose value is not a string.
    def value(answer: Text): Optional[Text] =
      safely:
        val json: Json = answer.read[Json]
        val result: Json = dynamically[Json](json.result.result)

        if answer.contains(t"\"exceptionDetails\"") then Unset
        else safely(dynamically[Json](result.value).as[Text])

  // The address of DevTools, which the browser says on its standard error once it listens,
  // as `DevTools listening on ws://…`.
  def address(line: Text): Optional[Text] =
    val marker: Text = t"DevTools listening on "
    if line.starts(marker) then line.skip(marker.length).trim else Unset

  // The browser started, and a page of the size made in it, with a session attached; or what
  // went wrong.
  def open(binary: Text, profile: Text, width: Int, height: Int): Session | Text =
    safely:
      val command: List[Text] = launchCommand(binary, profile, width, height)
      val builder: java.lang.ProcessBuilder = java.lang.ProcessBuilder(command.map(_.s)*)
      builder.redirectOutput(java.lang.ProcessBuilder.Redirect.DISCARD)
      val process: java.lang.Process = builder.start().nn
      val errors = java.io.BufferedReader(java.io.InputStreamReader(process.getErrorStream.nn, "UTF-8"))

      def listening(tries: Int): Optional[Text] =
        if tries == 0 then Unset else errors.readLine() match
          case null         => Unset
          case line: String => address(line.tt).or(listening(tries - 1))

      val found: Optional[Text] = listening(200)

      // What the browser says afterwards is read and dropped, so that it is never kept
      // waiting for its standard error to be read.
      val drain: Thread = Thread:
        new Runnable:
          def run(): Unit = safely(while errors.readLine() != null do ())

      drain.setDaemon(true)
      drain.start()

      found match
        case listening: Text =>
          val inbox = java.util.concurrent.LinkedBlockingQueue[String]()
          val socket = connect(listening, inbox)
          val browser: Session = Session(process, socket, inbox, t"")
          val size: Text = t""""width":${width.show},"height":${height.show}"""

          val page: Optional[Session] =
            browser.call(t"Target.createTarget", t"""{"url":"about:blank",$size}""")
            . let(Session.field(_, t"targetId"))
            . let: (target: Text) =>
                browser.call(t"Target.attachToTarget", t"""{"targetId":"$target","flatten":true}""")
            . let(Session.field(_, t"sessionId"))
            . let(browser.attached(_))

          page match
            case page: Session =>
              val metrics: Text = t"""{$size,"deviceScaleFactor":1,"mobile":false}"""
              page.call(t"Page.enable")
              page.call(t"Emulation.setDeviceMetricsOverride", metrics)
              page

            case _ =>
              browser.close()
              t"$binary did not open a page"

        case _ =>
          process.destroy()
          t"$binary did not start listening for DevTools"

    . or(t"$binary could not be started")

  // A WebSocket to DevTools, whose messages, each put together from its parts, are put in
  // the inbox.
  private def connect(address: Text, inbox: java.util.concurrent.LinkedBlockingQueue[String])
  :   java.net.http.WebSocket =

    val listener: java.net.http.WebSocket.Listener = new java.net.http.WebSocket.Listener:
      private val parts: java.lang.StringBuilder = java.lang.StringBuilder()

      override def onText(socket: java.net.http.WebSocket | Null, data: CharSequence | Null, last: Boolean)
      :   java.util.concurrent.CompletionStage[?] | Null =

        parts.append(data)

        if last then
          inbox.put(parts.toString)
          parts.setLength(0)

        socket.nn.request(1)
        null

    java.net.http.HttpClient.newHttpClient().nn.newWebSocketBuilder().nn
    . buildAsync(java.net.URI.create(address.s), listener).nn.join().nn
