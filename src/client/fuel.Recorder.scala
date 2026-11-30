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
import pyrocosm.Filing

// A presentation recorded: its deck played to its schedule in a browser with no window, each
// frame of the video taken as a picture of the page, and the frames encoded, with the
// recording the schedule was timed by as their sound, by ffmpeg — the one Montreal Forced
// Aligner's environment has, so nothing more is installed for it.
//
// The frames are not filmed as the deck plays, but stepped: the page's clock is fuel's, which
// stands still while a frame is taken and is then moved on by a frame's time, so every frame
// is drawn in full, at its exact time, however long drawing it takes. The same deck is
// therefore the same video, on any machine. Chrome has a virtual clock of its own, but an
// animation follows it only where the browser's frames can be commanded too, which Chrome
// cannot do on macOS; so the clock is a script in the page instead, which holds the page's
// timers, its animation frames and the progress of each of its animations.
object Recorder:
  case class Size(width: Int, height: Int)

  val standard: Size = Size(1920, 1080)
  val rate: Int = 60

  // A size as `--size` gives it, `1920x1080`; `Unset` for what is not two numbers a video
  // can be, which are even, as the encoding needs.
  def size(text: Text): Optional[Size] =
    text.lower.cut(t"x") match
      case List(width, height) =>
        safely(Size(width.trim.as[Int], height.trim.as[Int])).let: (size: Size) =>
          val sound: Boolean =
            size.width >= 16 && size.height >= 16 && size.width <= 7680 && size.height <= 4320
            && size.width%2 == 0 && size.height%2 == 0

          if sound then size else Unset

      case _ =>
        Unset

  // The frames of a video of a duration, in seconds: enough to last as long as its sound.
  def frames(duration: Double, rate: Int): Int = (duration*rate).ceil.toInt.max(1)

  // The time of a frame, in milliseconds from the first.
  def time(frame: Int, rate: Int): Double = frame*1000.0/rate

  // Where a presentation's video is written when nothing says: beside it, with its name.
  def named(deck: Text): Text =
    val parts: List[Text] = deck.cut(t"/")
    val name: Text = parts.reverse.head.or(deck)
    val stem: Text = if name.contains(t".") then name.cut(t".").reverse.skip(1).reverse.join(t".") else name
    (parts.reverse.skip(1).reverse + List(t"$stem.webm")).join(t"/")

  def ffmpeg(home: Aligner.Home): Text = t"${home.env}/bin/ffmpeg"
  def ffprobe(home: Aligner.Home): Text = t"${home.env}/bin/ffprobe"

  // The commands, as the arguments of each process, so that they can be read and tested: the
  // encoder installed, where the aligner's environment has none; a recording's duration
  // asked; and the frames, read as PNGs from the standard input, encoded as VP9 with the
  // recording as Opus beside them, in WebM.
  def installCommand(home: Aligner.Home): List[Text] =
    List(home.micromamba, t"install", t"-y", t"-p", home.env, t"-c", t"conda-forge", t"ffmpeg")

  def probeCommand(home: Aligner.Home, audio: Text): List[Text] =
    List
      ( ffprobe(home), t"-v", t"error", t"-show_entries", t"format=duration", t"-of", t"csv=p=0",
        audio )

  def encodeCommand(home: Aligner.Home, audio: Text, output: Text, rate: Int): List[Text] =
    List
      ( ffmpeg(home), t"-y", t"-loglevel", t"error", t"-f", t"image2pipe", t"-framerate", rate.show,
        t"-c:v", t"png", t"-i", t"-", t"-i", audio, t"-map", t"0:v", t"-map", t"1:a", t"-c:v",
        t"libvpx-vp9", t"-pix_fmt", t"yuv420p", t"-b:v", t"0", t"-crf", t"30", t"-deadline",
        t"good", t"-cpu-used", t"4", t"-row-mt", t"1", t"-g", (rate*4).show, t"-c:a", t"libopus",
        t"-b:a", t"96k", t"-f", t"webm", output )

  // The code of why a presentation cannot be recorded, `↯/f.27.9.<variant>`: what is given to
  // `--align` is not a recording, or there is none (1); the browser cannot be installed (2), or
  // does not show the presentation (3); there is no encoder, and none can be installed (4); the
  // recording's duration cannot be read (5); and the encoder fails (6).
  private[fuel] def bolt(variant: Int): fulminate.Bolt =
    FuelBolts(FuelBolts.client, FuelBolts.recording, variant)

  case class Failure(variant: Int, message: Text)

  // A port nothing listens on, which the deck is served on for the browser alone: asked of
  // the system, and given back to be used.
  def port(): Int =
    safely:
      val socket: java.net.ServerSocket = java.net.ServerSocket(0)
      val port: Int = socket.getLocalPort
      socket.close()
      port

    . or(Presenter.port + 1)

  // The script which owns the page's clock, run before any of the page's own: time is what
  // `advance` last said, so a timer is run, and an animation frame given, only as the clock is
  // moved past it; and each animation of the page's — a transition, a CSS animation or one of
  // the Web Animations API's — is paused as it starts, and set to how long ago, by the clock,
  // that was. The clock is moved in steps no longer than a display's sixtieth of a second, so
  // that what waits for an animation frame waits as long as it would on one. `advance`
  // answers whether anything can have changed what is shown: a timer or a frame run, or an
  // animation in progress; and when something can, it answers only once the browser has drawn
  // the page twice more, by its own frames and not the clock's, so that the picture taken next
  // is of the page as the clock has left it, and never of the frame before. What a timer's
  // callback leaves to a promise is waited for before the animations are looked at, since
  // an animation started there would otherwise run by the real clock until the next step. The deck's controls and a timeline's are hidden, as nothing will
  // use them.
  val clock: Text =
    """
    (() => {
      let now = 0, sequence = 0;
      const painted = window.requestAnimationFrame.bind(window);
      const tick = 1000 / 60;
      const timers = new Map(), frames = new Map(), known = new Map();

      const timer = repeating => (callback, delay, ...values) => {
        const id = ++sequence;
        const wait = Math.max(0, Number(delay) || 0);
        timers.set(id, { id, callback, values, due: now + wait, every: repeating ? Math.max(1, wait) : null });
        return id;
      };

      window.setTimeout = timer(false);
      window.setInterval = timer(true);
      window.clearTimeout = window.clearInterval = id => { timers.delete(id); };
      window.requestAnimationFrame = callback => { const id = ++sequence; frames.set(id, callback); return id; };
      window.cancelAnimationFrame = id => { frames.delete(id); };
      performance.now = () => now;
      const epoch = Date.now();
      Date.now = () => epoch + now;

      function animate() {
        const current = document.getAnimations();
        const present = new Set(current);
        known.forEach((_, animation) => { if (!present.has(animation)) known.delete(animation); });

        current.forEach(animation => {
          if (!known.has(animation)) {
            if (animation.playState === "finished") return;
            known.set(animation, now);
            animation.pause();
            animation.currentTime = 0;
            return;
          }

          const elapsed = now - known.get(animation);
          const end = animation.effect ? animation.effect.getComputedTiming().endTime : 0;
          if (Number.isFinite(end) && elapsed >= end) { known.delete(animation); animation.finish(); }
          else animation.currentTime = elapsed;
        });

        return known.size > 0;
      }

      function call(callback, values) {
        try { if (typeof callback === "function") callback(...values); } catch (error) { console.error(error); }
      }

      // What the page's promises have waiting is run before anything more is done, so that an
      // animation one of them starts is the clock's from its first instant.
      const channel = new MessageChannel();
      const settled = () => new Promise(done => { channel.port1.onmessage = () => done(); channel.port2.postMessage(0); });
      const drawn = () => new Promise(done => painted(() => painted(() => done())));

      async function step(to) {
        let changed = known.size > 0;

        for (;;) {
          let first = null;
          timers.forEach(next => {
            if (next.due <= to && (!first || next.due < first.due || (next.due === first.due && next.id < first.id))) first = next;
          });
          if (!first) break;
          now = Math.max(now, first.due);
          if (first.every === null) timers.delete(first.id); else first.due += first.every;
          call(first.callback, first.values);
          await settled();
          animate();
          changed = true;
        }

        now = to;
        const due = [...frames.values()];
        frames.clear();
        due.forEach(callback => call(callback, [now]));
        if (due.length > 0) await settled();
        return animate() || due.length > 0 || changed;
      }

      window.fuelClock = {
        async advance(to) {
          let changed = false;
          while (now < to) changed = await step(to - now < tick + 0.001 ? to : now + tick) || changed;
          if (!changed) return "false";
          await drawn();
          return "true";
        },

        // The fonts of everything the page will show, loaded: those of what is hidden too, as
        // every slide but the first is, which the browser would otherwise fetch only when it
        // came to draw them, in the middle of the recording.
        async ready() {
          const loads = [];
          const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);

          for (let node = walker.nextNode(); node; node = walker.nextNode()) {
            if (!node.parentElement || !node.nodeValue.trim()) continue;
            const style = getComputedStyle(node.parentElement);
            const font = [style.fontStyle, style.fontWeight, style.fontSize, style.fontFamily].join(" ");
            loads.push(document.fonts.load(font, node.nodeValue).catch(() => null));
          }

          await Promise.all(loads);
          await document.fonts.ready;
          await drawn();
          animate();
          await drawn();
          return "ready";
        }
      };

      document.addEventListener("DOMContentLoaded", () => {
        const style = document.createElement("style");
        style.textContent = ".pyro-deck-controls, .pyro-timeline { display: none !important }";
        document.head.appendChild(style);
      });
    })();
    """.tt

  // Whether the page has the deck, wired, with the clock in it.
  private val arrived: Text =
    t"String(location.href !== 'about:blank' && document.readyState === 'complete' && !!window.fuelClock && !!document.querySelector('.pyro-deck'))"

  private def tail(output: Text, lines: Int = 12): Text =
    output.cut(t"\n").filter(_.trim != t"").reverse.keep(lines).reverse.map { line => t"  $line" }.join(t"\n")

  private def place(path: Text): Optional[Path on Linux] = safely(path.as[Path on Linux])

  private def clocked(seconds: Double): Text =
    val whole: Int = seconds.toInt
    val rest: Text = (whole%60).show
    t"${(whole/60).show}:${if rest.length < 2 then t"0$rest" else rest}"

  // The encoder, installed into the aligner's environment where that has none. `Unset` when it
  // is there; else what went wrong.
  def ensure(home: Aligner.Home)(using Stdio, Environment): Optional[Text] =
    if onDisk(ffmpeg(home)) then Unset else
      Out.println(t"fuel: installing ffmpeg into ${home.env} (once)")

      Aligner.run(installCommand(home), home) match
        case (0, _) if onDisk(ffmpeg(home)) => Unset
        case (_, output)                    => t"micromamba could not install ffmpeg:\n${tail(output)}"

  // A recording's duration, in seconds.
  def duration(home: Aligner.Home, audio: Text)(using Environment): Optional[Double] =
    Aligner.run(probeCommand(home, audio), home) match
      case (0, output) => safely(output.trim.cut(t"\n").head.trim.as[Double]).let: seconds =>
        if seconds > 0.0 then seconds else Unset

      case _ => Unset

  // The deck served at `url`, recorded to `output` with `audio` as its sound: the browser and
  // the encoder made ready, the page opened with the clock in it and waited for, with its
  // fonts; then each frame taken and given to the encoder, and the clock moved on. A frame
  // through which nothing can have changed is not taken again: the last is given once more,
  // which is most of a talk, since a slide is still while it is spoken over.
  // `Unset` when the video is written; else why it is not.
  def record
    ( url:     Text,
      audio:   Text,
      output:  Text,
      size:    Size,
      rate:    Int,
      mode:    Optional[Text],
      browser: Optional[Text] )
    (using Stdio, Environment)
  :   Optional[Failure] =

    Aligner.home.lay[Optional[Failure]](Failure(4, t"there is no cache directory with an encoder in")):
      (home: Aligner.Home) =>
        val binary: Text | Failure = browser.or:
          Browser.home.lay[Text | Failure](Failure(2, t"there is no cache directory to install the browser in")):
            (kept: Browser.Home) =>
              Browser.ensure(kept).lay[Text | Failure](kept.binary): (problem: Text) =>
                Failure(2, t"the browser could not be installed: $problem\n${Browser.manual(kept).join(t"\n")}")

        (binary: @unchecked) match
          case failure: Failure => failure
          case binary: Text     => ensure(home).lay(encoded(home, binary, url, audio, output, size, rate, mode)):
            (problem: Text) => Failure(4, problem)

  private def encoded
    ( home:   Aligner.Home,
      binary: Text,
      url:    Text,
      audio:  Text,
      output: Text,
      size:   Size,
      rate:   Int,
      mode:   Optional[Text] )
    (using Stdio, Environment)
  :   Optional[Failure] =

    duration(home, audio).lay[Optional[Failure]](Failure(5, t"the duration of $audio could not be read")):
      (seconds: Double) =>
        Filing.temporary: (work: Path on Linux) =>
          val profile: Text = t"${work.encode}/profile"
          val log: Text = t"${work.encode}/ffmpeg.log"

          (Browser.open(binary, profile, size.width, size.height): @unchecked) match
            case problem: Text =>
              Failure(3, problem)

            case page: Browser.Session =>
              val result: Optional[Failure] =
                shown(page, url, mode).or(filmed(home, page, audio, output, log, seconds, size, rate))

              page.close()
              if result.present then place(output).let(Filing.wipe(_))
              result

  // The page brought to the deck, still at its first instant: `Unset` once it is.
  private def shown(page: Browser.Session, url: Text, mode: Optional[Text]): Optional[Failure] =
    mode.let: (mode: Text) =>
      val feature: Text = t"""{"features":[{"name":"prefers-color-scheme","value":"$mode"}]}"""
      page.call(t"Emulation.setEmulatedMedia", feature)

    val script: Text = t"""{"source":${Browser.Session.quoted(clock)}}"""
    page.call(t"Page.addScriptToEvaluateOnNewDocument", script)
    page.call(t"Page.navigate", t"""{"url":${Browser.Session.quoted(url)}}""")

    def waiting(tries: Int): Boolean =
      page.evaluate(arrived, 10) == t"true" || tries > 0 && { Thread.sleep(100); waiting(tries - 1) }

    if !waiting(300) then Failure(3, t"the browser did not show the presentation at $url")
    else if page.evaluate(t"fuelClock.ready()", 120) != t"ready"
    then Failure(3, t"the presentation's fonts did not load")
    else Unset

  private def filmed
    ( home:    Aligner.Home,
      page:    Browser.Session,
      audio:   Text,
      output:  Text,
      log:     Text,
      seconds: Double,
      size:    Size,
      rate:    Int )
    (using Stdio)
  :   Optional[Failure] =

    val total: Int = frames(seconds, rate)
    val name: Text = output.cut(t"/").reverse.head.or(output)
    val shape: Text = t"${size.width.show}×${size.height.show}"
    Out.println(t"fuel: recording $name: ${clocked(seconds)} as ${total.show} frames, $shape at ${rate.show} a second")

    val started: Optional[java.lang.Process] = safely:
      val builder: java.lang.ProcessBuilder =
        java.lang.ProcessBuilder(encodeCommand(home, audio, output, rate).map(_.s)*)

      builder.redirectErrorStream(true)
      builder.redirectOutput(java.io.File(log.s))
      builder.start().nn

    started.lay[Optional[Failure]](Failure(6, t"ffmpeg could not be started")): (encoder: java.lang.Process) =>
      val sink = java.io.BufferedOutputStream(encoder.getOutputStream.nn, 1 << 20)
      def said: Text = readText(log).let(tail(_)).or(t"")

      // Each frame in turn, given to the encoder: the page as it is, taken afresh only if
      // moving the clock to the frame's time can have changed it. A loop, and not a
      // recursion, since a talk is a hundred thousand frames.
      var frame: Int = 0
      var last: Optional[Data] = Unset
      var taken: Int = 0
      var failure: Optional[Failure] = Unset

      while frame < total && failure.absent do
        val moved: Optional[Text] =
          if frame == 0 then t"true"
          else page.evaluate(t"fuelClock.advance(${time(frame, rate).toString.tt})")

        val picture: Optional[Data] =
          if moved == t"false" then last.or(page.screenshot())
          else if moved == t"true" then page.screenshot()
          else Unset

        if picture.absent
        then failure = Failure(3, t"the browser stopped at frame ${frame.show} of ${total.show}")

        picture.let: (picture: Data) =>
          val written: Boolean =
            safely(sink.write(picture.asInstanceOf[scala.Array[Byte]])).present && encoder.isAlive

          if !written then failure = Failure(6, t"ffmpeg stopped at frame ${frame.show}:\n$said")
          else
            val tenth: Int = (frame + 1)*10/total

            if tenth > frame*10/total && tenth < 10 then
              val at: Text = clocked(time(frame, rate)/1000.0)
              Out.println(t"fuel:   ${(tenth*10).show}% — $at of ${clocked(seconds)}")

            if moved == t"true" then taken += 1
            last = picture
            frame += 1

      safely(sink.close())

      failure.or:
        Out.println(t"fuel: ${taken.show} of the frames were taken afresh; finishing the encoding")
        val status: Optional[Int] = safely(encoder.waitFor())
        if status == 0 then Unset else Failure(6, t"ffmpeg could not encode $name:\n$said")
