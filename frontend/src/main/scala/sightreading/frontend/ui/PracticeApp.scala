package sightreading.frontend.ui

import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.typedarray.{Int8Array, byteArray2Int8Array}
import scala.util.{Failure, Success, Try}

import com.raquo.laminar.api.L.*
import com.raquo.laminar.nodes.ReactiveHtmlElement
import org.scalajs.dom

import sightreading.frontend.audio.Synth
import sightreading.frontend.library.{SongFile, SongStore}
import sightreading.frontend.input.{MidiInput, NoteEvent}
import sightreading.frontend.library.Library
import sightreading.frontend.system.ScreenWakeLock
import sightreading.shared.{AutoPlay, Bars, Chord, ControlKeys, EffectIntensity, EffectTheme, Gesture, HandSplit, InputMode, LibraryScan, LoopRange, LoopStart, MidiWriter, NoteLanguage, NoteNames, ParticleSystem, PitchEvent, Played, Practice, PracticeOutcome, Recorder, Repeats, SavedSettings, SessionParams, SessionState, Song, SongNote, Take, TakeEvent, TrackMode, Velocity}

/** Practice from a MIDI file: falling notes that wait for the right keys, played on a real piano over Web MIDI. */
object PracticeApp {

  private val WrongFlashMs = 600.0
  private val NoticeMs = 3500.0
  private val LeadBeats = 2
  private val MaxFrameMs = 100.0

  /** A recording kept for a while: shown in the list, played back, or downloaded from its `url`. */
  private final case class TakeEntry(number: Int, take: Take, name: String, url: String)

  /** A take being played back: what is still to sound, and when it began. */
  private final case class Replaying(number: Int, pending: List[TakeEvent], startedAt: Double)

  def apply(): HtmlElement = {
    val songName = Option(new dom.URLSearchParams(dom.window.location.search).get("song")).filter(LibraryScan.isSafeName)
    val song = Var(Option.empty[Song])
    // The song as read, before any split into hands.
    var original = Option.empty[Song]
    // What was saved for the song that is open, and where new settings go.
    var store = Option.empty[SongStore]
    var saved = Map.empty[String, String]
    val error = Var(Option.empty[String])
    val needAccess = Var(Option.empty[Library.Handle])
    val midi = new MidiInput
    val synth = new Synth
    List("pointerdown", "keydown", "touchstart", "click").foreach { name =>
      dom.window.addEventListener(name, (_: dom.Event) => synth.start(), true)
    }

    // The song opens once its saved settings are in: the library folder's file for a library song, else the browser's copy.
    def accept(blob: dom.Blob, name: String, folder: Option[Library.Handle]): Unit =
      blob.arrayBuffer().toFuture.onComplete {
        case Success(buffer) =>
          SongFile.read(new Int8Array(buffer).toArray).foreach {
            case Right(s) =>
              SongStore
                .hashOf(buffer)
                .flatMap(hash => SongStore.load(hash, s"$name-${blob.size.toLong}", folder.map(_ -> name)))
                .onComplete { loaded =>
                  loaded.foreach { (st, settings) =>
                    store = Some(st)
                    saved = settings
                  }
                  error.set(None)
                  original = Some(s)
                  song.set(Some(HandSplit(s, SessionParams.splitOf(activeSettings(saved)))))
                }
            case Left(e) => error.set(Some(e))
          }
        case Failure(_) => error.set(Some("Couldn't read that file"))
      }

    // A file picked or dropped goes through the same size check.
    def receive(file: dom.File): Unit =
      if (file.size > SongFile.MaxBytes) error.set(Some(s"File is too large (limit ${SongFile.MaxBytes / 1000} KB)"))
      else accept(file, file.name, None)

    // Dropping is only for choosing the first file: not with a library song, and not once a song is loaded. Whatever
    // is dropped anywhere on the page is kept from opening in the browser, which would leave the app.
    val dragging = Var(false)
    def canDrop: Boolean = songName.isEmpty && song.now().isEmpty

    def openFromLibrary(h: Library.Handle, name: String): Unit =
      Library.readFile(h, name).onComplete {
        case Success(file) => accept(file, name, Some(h))
        case Failure(_)    => error.set(Some(s"Couldn't read $name from the library folder"))
      }

    def start(name: String): Unit =
      Library.loadHandle().onComplete {
        case Success(Some(h)) =>
          Library.hasAccess(h).onComplete {
            case Success(true) => openFromLibrary(h, name)
            case _             => needAccess.set(Some(h))
          }
        case Success(None) => error.set(Some("No library folder yet. Choose one in the library."))
        case Failure(_)    => error.set(Some("Couldn't open the library folder"))
      }

    div(
      cls := "layout",
      windowEvents(_.onDragOver.preventDefault) --> { _ => if (canDrop) dragging.set(true) },
      windowEvents(_.onDragLeave) --> { ev => if (ev.relatedTarget == null) dragging.set(false) },
      windowEvents(_.onDrop.preventDefault) --> { ev =>
        dragging.set(false)
        if (canDrop) Option(ev.dataTransfer).flatMap(dt => Option(dt.files.item(0))).foreach(receive)
      },
      onMountCallback { _ =>
        // The song's name sits in the page's navigation line, where the page title would take a line of its own.
        songName.foreach(n => Option(dom.document.getElementById("page-title")).foreach(_.textContent = LibraryScan.title(n)))
        songName.foreach(start)
      },
      h1(cls := "sr-only", songName.fold("Practice from a MIDI file")(n => s"Practice: ${LibraryScan.title(n)}")),
      child <-- song.signal.combineWith(needAccess.signal).map {
        case (Some(s), _) =>
          val split = original.filter(_.tracks.size == 1).map(raw => SplitControl(SessionParams.splitOf(activeSettings(saved)).filter(_ => s.tracks.size == 2), at => song.set(Some(HandSplit(raw, at)))))
          session(s, songName, midi, synth, saved, store, split)
        case (None, Some(h)) =>
          div(
            p("The browser needs your permission to read the library folder again."),
            button(
              tpe := "button",
              "Allow access",
              onClick --> { _ =>
                Library.requestAccess(h).onComplete {
                  case Success(true) =>
                    needAccess.set(None)
                    songName.foreach(openFromLibrary(h, _))
                  case _ => error.set(Some("Access to the library folder was not granted"))
                }
              }
            )
          )
        case (None, None) => if (songName.isDefined) p("Loading...") else picker(receive, dragging.signal)
      },
      child.maybe <-- error.signal.map(_.map(m => p(role := "alert", color := "#d93025", m)))
    )
  }

  private def picker(onFile: dom.File => Unit, dragging: Signal[Boolean]): HtmlElement =
    div(
      padding := "32px",
      borderRadius := "8px",
      border <-- dragging.map(d => if (d) "2px dashed #2f80ed" else "2px dashed #bbb"),
      backgroundColor <-- dragging.map(d => if (d) "#eaf2ff" else "transparent"),
      p(marginTop := "0", "Drop a MIDI or MusicXML file here, or choose one from your computer."),
      input(
        tpe := "file",
        accept := ".mid,.midi,.musicxml,.mxl,.xml,audio/midi",
        inContext { el =>
          onChange --> { _ => Option(el.ref.files.item(0)).foreach(onFile) }
        }
      )
    )

  /** Offered for a song with a single track: where it is split into hands now, and how to change that. */
  private final case class SplitControl(at: Option[Int], change: Option[Int] => Unit)

  /** A link with any setting reproduces exactly that; a bare address opens with what was saved for the song. */
  private def activeSettings(saved: Map[String, String]): Map[String, String] = {
    val linked = new dom.URLSearchParams(dom.window.location.search)
    val fromLink = SessionParams.Keys.flatMap(k => Option(linked.get(k)).map(v => k -> v.take(40))).toMap
    if (fromLink.nonEmpty) fromLink else saved
  }

  private def session(song: Song, songName: Option[String], midi: MidiInput, synth: Synth, saved: Map[String, String], store: Option[SongStore], split: Option[SplitControl]): HtmlElement = {
    val reducedMotion = dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches
    val defaults = SessionParams.defaults(song, reducedMotion)
    val initial = SessionParams.decode(activeSettings(saved), defaults, song)
    val modes = Var(initial.modes.zipWithIndex.map((m, i) => i -> m).toMap)
    val loop = Var(initial.loop)
    val bpm = Var(initial.bpm)
    val zoom = Var(initial.zoom)
    val progress = Var((0, 0))
    val pass = Var(1)
    val position = Var("")
    val wake = new ScreenWakeLock
    val theme = Var(initial.theme)
    val intensity = Var(initial.intensity)
    val loopStart = Var(initial.loopStart)
    val easy = Var(initial.easy)
    val fingers = Var(initial.fingers)
    val hasFingers = song.tracks.exists(_.notes.exists(_.finger.isDefined))
    val shortcutsOpen = Var(false)
    // True while a run waits at its beginning for the learner's first key.
    val holding = Var(false)
    // Listen: every track plays by itself and nothing waits. Practise: the wait mode. A song from the library opens
    // paused, and so does any song while the browser still keeps audio silent (a drop is not a click): it starts on the
    // first key or click instead of playing without sound.
    val listening = Var(true)
    val paused = Var(songName.isDefined || !synth.running)
    var scrubbing = false
    var placed = false
    var loopChords = Vector.empty[Chord]
    val effects = new ParticleSystem(scala.util.Random)
    val repeats = Repeats.of(song)
    // Strikes wait here until the next frame, which knows the canvas width the key positions depend on.
    var pendingStrikes = Vector.empty[(Int, Int)]
    var userTracks = Map.empty[Int, Int]
    var practice = Practice.startAt(Vector.empty, song.ppq, 0)
    var autoNotes = Vector.empty[SongNote]
    var held = Set.empty[Int]
    var wrong = Map.empty[Int, Double]
    var stalled = false
    var clock = 0.0
    val bars = song.lengthTicks / song.barTicks

    // A new run. Practising: the learner's tracks decide the chords, the auto-play tracks sound as the song passes.
    // Listening: every shown track sounds, over the whole song, from where it is now unless told otherwise.
    def restart(resetPass: Boolean, listenFrom: Option[Double] = None): Unit = {
      val r = loop.now()
      val lead = (LeadBeats * song.beatTicks).toDouble
      if (listening.now()) {
        loopChords = Vector.empty
        autoNotes = song.tracks.filter(t => modes.now()(t.index) != TrackMode.Hidden).flatMap(_.notes)
        practice = Practice.startAt(Vector.empty, song.ppq, listenFrom.getOrElse(if (placed) practice.position else r.start - lead))
        progress.set((0, 0))
      } else {
        def notesOf(mode: TrackMode): Vector[SongNote] =
          song.tracks.filter(t => modes.now()(t.index) == mode).flatMap(_.notes).filter(n => n.start >= r.start && n.start < r.end)
        loopChords = Practice.chords(notesOf(TrackMode.Practice), song.ppq)
        autoNotes = notesOf(TrackMode.Auto)
        practice = Practice.startAt(loopChords, song.ppq, r.start - lead, easy.now())
        progress.set((0, loopChords.size))
      }
      placed = true
      if (resetPass) pass.set(1)
      stalled = false
      pendingStrikes = Vector.empty
      effects.clear()
      synth.allOff()
      holding.set(!listening.now() && loopStart.now() == LoopStart.WaitForKey)
    }
    restart(true)

    def applyLoop(r: LoopRange): Unit = {
      loop.set(r) // also re-syncs the text fields when the typed values were adjusted
      restart(true)
    }

    // Moves the song position. Listening goes anywhere in the song; practising stays inside the loop.
    def seekTo(tick: Double): Unit = {
      val lead = (LeadBeats * song.beatTicks).toDouble
      if (listening.now()) practice = Practice.startAt(Vector.empty, song.ppq, math.min(math.max(tick, -lead), song.lengthTicks.toDouble))
      else {
        val r = loop.now()
        practice = Practice.at(loopChords, song.ppq, math.min(math.max(tick, r.start - lead), r.end.toDouble), easy.now())
        progress.set((practice.index, loopChords.size))
      }
      stalled = false
      pendingStrikes = Vector.empty
      effects.clear()
      synth.allOff()
    }

    def togglePause(): Unit = {
      val next = !paused.now()
      paused.set(next)
      if (next) synth.allOff()
    }

    // The paused position, to the nearest beat, becomes one end of the loop.
    def setLoopStartHere(): Unit = {
      val p = math.max(practice.position, 0.0).round.toInt
      applyLoop(LoopRange.clamp(p, math.max(loop.now().end, p + song.beatTicks), song))
    }
    def setLoopEndHere(): Unit = {
      val p = math.max(practice.position, 0.0).round.toInt
      applyLoop(LoopRange.clamp(math.min(loop.now().start, p - song.beatTicks), p, song))
    }
    def stepLoop(direction: Int): Unit = {
      val r = loop.now()
      applyLoop(LoopRange.shifted(r, direction * (r.end - r.start), song))
    }

    val controlKeys = ControlKeys.available(song)
    var detector = ControlKeys.Detector()
    // A line that says what a gesture did, for a few seconds.
    val notice = Var("")
    var noticeUntil = 0.0
    def say(text: String): Unit = {
      notice.set(text)
      noticeUntil = dom.window.performance.now() + NoticeMs
    }

    def moveLoop(next: Option[LoopRange], none: String): Unit = next match {
      case Some(r) => applyLoop(r); say(s"Loop: ${Bars.describe(r.start, r.end, song)}")
      case None    => say(none)
    }

    // Recording from the piano. A take starts at the first key played and leaves out the control keys.
    val ignored = if (controlKeys) ControlKeys.Zone else Set.empty[Int]
    var recorder = Option.empty[Recorder]
    val recording = Var(false)
    val takes = Var(Vector.empty[TakeEntry])
    var takeCount = 0
    // A take heard again. Practice is held where it is while it plays, so stopping it leaves the loop, position and
    // pause exactly as they were.
    var replay = Option.empty[Replaying]
    val replayNumber = Var(Option.empty[Int])
    var replayHeld = Set.empty[Int]
    // What is shown over the piano while recording or playing back.
    val banner = Var("")
    // How hard each key was last struck: the played stream arrives just before the note event it belongs to.
    var velocities = Map.empty[Int, Int]

    def stopReplay(): Unit = if (replay.isDefined) {
      replayHeld.foreach(synth.noteOff)
      replayHeld = Set.empty
      synth.setSustain(false)
      replay = None
      replayNumber.set(None)
    }

    def startReplay(e: TakeEntry): Unit = {
      stopReplay()
      synth.allOff()
      replay = Some(Replaying(e.number, e.take.events.toList, dom.window.performance.now()))
      replayNumber.set(Some(e.number))
    }

    def toggleReplay(e: TakeEntry): Unit = if (replay.exists(_.number == e.number)) stopReplay() else startReplay(e)

    def startRecording(): Unit = {
      stopReplay()
      recorder = Some(Recorder(ignored))
      recording.set(true)
    }

    def stopRecording(): Unit = recorder.foreach { r =>
      recorder = None
      recording.set(false)
      r.finish(dom.window.performance.now()) match {
        case Some(take) =>
          takeCount += 1
          val d = new js.Date()
          val name = Take.fileName(d.getFullYear().toInt, d.getMonth().toInt + 1, d.getDate().toInt, d.getHours().toInt, d.getMinutes().toInt, d.getSeconds().toInt)
          val file = MidiWriter.write(take, bpm.now(), song.beatsPerBar, song.beatTicks)
          val url = dom.URL.createObjectURL(new dom.Blob(js.Array[dom.BlobPart](byteArray2Int8Array(file)), js.Dynamic.literal(`type` = "audio/midi").asInstanceOf[dom.BlobPropertyBag]))
          val all = takes.now() :+ TakeEntry(takeCount, take, name, url)
          all.dropRight(Take.Kept).foreach(e => dom.URL.revokeObjectURL(e.url))
          takes.set(all.takeRight(Take.Kept))
          say(s"Saved take $takeCount, ${Take.formatLength(take.lengthMs)}")
        case None => say("Nothing was recorded")
      }
    }

    def toggleRecording(): Unit = if (recorder.isDefined) stopRecording() else startRecording()

    // Called every frame: sounds what a playing take is due, and keeps the banner's text current.
    def tickTakes(): Unit = {
      val now = dom.window.performance.now()
      if (recorder.exists(_.isFull)) stopRecording()
      replay.foreach { r =>
        val (due, rest) = r.pending.span(_.ms <= now - r.startedAt)
        due.foreach(_.played match {
          case Played.NoteOn(p, v) => replayHeld += p; synth.noteOn(p, InputMode.Midi, v)
          case Played.NoteOff(p)   => replayHeld -= p; synth.noteOff(p)
          case Played.Pedal(down)  => synth.setSustain(down)
        })
        if (rest.isEmpty) stopReplay() else replay = Some(r.copy(pending = rest))
      }
      val text = (recorder, replay) match {
        case (Some(r), _) => r.startedAt.fold("Recording: play something")(_ => s"Recording ${Take.formatLength(r.elapsed(now))}")
        case (_, Some(r)) => s"Playing take ${r.number}: press any key to stop"
        case _            => ""
      }
      if (banner.now() != text) banner.set(text)
    }

    def runGesture(g: Gesture): Unit = g match {
      case Gesture.Restart  => restart(true); say(s"Restarted: ${Bars.describe(loop.now().start, loop.now().end, song)}")
      case Gesture.Previous => moveLoop(LoopRange.neighbour(loop.now(), -1, song), "No earlier section")
      case Gesture.Next     => moveLoop(LoopRange.neighbour(loop.now(), 1, song), "No later section")
      case Gesture.Half     => moveLoop(LoopRange.half(loop.now(), song), "The loop is already as short as it gets")
      case Gesture.Double   => moveLoop(LoopRange.doubled(loop.now(), song), "The loop already covers all it can")
      case Gesture.Record   => toggleRecording()
    }

    def onNote(ev: NoteEvent): Unit = ev match {
      // A key while a take plays only stops it: it is not heard as practice.
      case NoteEvent.On(_) if replay.isDefined => stopReplay()
      case NoteEvent.On(pitch) if controlKeys && ControlKeys.Zone(pitch) =>
        // Never judged or sounded: these keys only form gestures, recognised in the frame loop once they settle.
        held += pitch
        detector = detector.down(pitch, dom.window.performance.now())
      case NoteEvent.On(pitch) =>
        wake.keyPressed(dom.window.performance.now())
        held += pitch
        synth.noteOn(pitch, InputMode.Midi, velocities.getOrElse(pitch, Velocity.Default))
        // The key that starts a held run only starts it; it is not judged against the first chord.
        val starting = holding.now()
        if (starting) holding.set(false)
        val notJudged = starting || paused.now()
        val chordTracks = practice.current.map(_.tracks).getOrElse(Map.empty)
        val (next, outcome) = if (notJudged) (practice, PracticeOutcome.Ignored) else practice.press(pitch)
        practice = next
        outcome match {
          case PracticeOutcome.Wrong => wrong += pitch -> (clock + WrongFlashMs)
          case PracticeOutcome.Hit | PracticeOutcome.ChordDone =>
            val track = chordTracks.getOrElse(pitch, 0)
            userTracks += pitch -> track
            pendingStrikes :+= (pitch -> track)
            if (outcome == PracticeOutcome.ChordDone) progress.set((practice.index, practice.chords.size))
          case PracticeOutcome.Ignored => ()
        }
      case NoteEvent.Off(pitch) =>
        held -= pitch
        detector = detector.up(pitch, dom.window.performance.now())
        userTracks -= pitch
        synth.noteOff(pitch)
    }

    val splitNow = split.flatMap(_.at)
    val state: Signal[SessionState] =
      Signal.combine(bpm.signal, zoom.signal, loop.signal, modes.signal, theme.signal, intensity.signal, loopStart.signal, easy.signal, fingers.signal).map { (b, z, l, m, t, i, s, e, fg) =>
        SessionState(b, z, l, song.tracks.map(tr => m(tr.index)), t, i, s, e, splitNow, fg)
      }

    def snapshot(): SessionState =
      SessionState(bpm.now(), zoom.now(), loop.now(), song.tracks.map(tr => modes.now()(tr.index)), theme.now(), intensity.now(), loopStart.now(), easy.now(), splitNow, fingers.now())
    def savedText(s: SessionState): String = SavedSettings.render(SessionParams.encode(s, defaults, song))

    // The address bar follows the settings (without adding history entries), so a link reproduces them.
    def writeUrl(s: SessionState): Unit = {
      val params = new dom.URLSearchParams()
      songName.foreach(params.set("song", _))
      SessionParams.encode(s, defaults, song).foreach((k, v) => params.set(k, v))
      val query = params.toString
      try dom.window.history.replaceState(null, "", if (query.isEmpty) dom.window.location.pathname else s"${dom.window.location.pathname}?$query")
      catch { case _: Throwable => () } // some browsers throttle or refuse address changes; the page works without
    }

    def resetToDefaults(): Unit = {
      modes.set(defaults.modes.zipWithIndex.map((m, i) => i -> m).toMap)
      loop.set(defaults.loop)
      bpm.set(defaults.bpm)
      zoom.set(defaults.zoom)
      theme.set(defaults.theme)
      intensity.set(defaults.intensity)
      loopStart.set(defaults.loopStart)
      easy.set(defaults.easy)
      fingers.set(defaults.fingers)
      restart(true)
    }

    val strip = new TimelineStrip(song, () => loop.now(), applyLoop, t => seekTo(t.toDouble))
    // Dragging the falling notes (or the wheel) scrubs: notes moving down is the song moving forward.
    var scrub = Option.empty[(Double, Double)]
    lazy val canvas: ReactiveHtmlElement[dom.html.Canvas] = canvasTag(
      display.block,
      width := "100%",
      height := s"${PracticeCanvas.TotalHeight}px",
      styleProp("touch-action") := "none"
    ).amend(
      onPointerDown --> { ev =>
        if (ev.clientY - canvas.ref.getBoundingClientRect().top < PracticeCanvas.LaneHeight) {
          scrub = Some((ev.clientY, practice.position))
          scrubbing = true
          canvas.ref.setPointerCapture(ev.pointerId)
        }
      },
      onPointerMove --> { ev =>
        scrub.foreach((y0, p0) => seekTo(p0 + (ev.clientY - y0) * song.beatTicks / zoom.now()))
      },
      onPointerUp --> { _ => scrub = None; scrubbing = false },
      onPointerCancel --> { _ => scrub = None; scrubbing = false },
      onWheel.preventDefault --> { ev => seekTo(practice.position + ev.deltaY * song.beatTicks / zoom.now()) }
    )
    var running = true
    var last = 0.0
    var lastDrawn = Option.empty[(PracticeCanvas.Frame, Int, Double, Int, Int)]
    var animatedBefore = false
    lazy val loopFrame: js.Function1[Double, Unit] = frame(_)

    // One tick of the song: time moves on, auto-play notes sound, the run wraps. Drawing is left out when the tab is hidden.
    def step(now: Double, visible: Boolean): Unit = {
        val dt = math.min(if (last == 0.0) 0.0 else now - last, MaxFrameMs)
        last = now
        clock = now
        val before = practice.position
        practice = if (holding.now() || paused.now() || scrubbing || replay.isDefined) practice else practice.advance(dt * bpm.now() * song.ppq / 60000.0)
        val after = practice.position
        val waiting = practice.current.exists(c => after >= c.tick)
        AutoPlay.events(autoNotes, before, after).foreach {
          case PitchEvent.On(p)  => synth.noteOn(p, InputMode.Midi)
          case PitchEvent.Off(p) => synth.noteOff(p)
        }
        AutoPlay.starts(autoNotes, before, after).foreach(n => pendingStrikes :+= (n.pitch -> n.track))
        // While the song waits for the learner, whatever played by itself goes quiet instead of droning on.
        if (waiting && !stalled) synth.allOff()
        stalled = waiting
        if (listening.now()) {
          if (after >= song.lengthTicks) restart(false, Some(-(LeadBeats * song.beatTicks).toDouble))
        } else if (practice.finished && after >= loop.now().end) {
          pass.update(_ + 1)
          restart(false)
        }
        wake.tick(now)
        val (settled, gesture) = detector.poll(now)
        detector = settled
        gesture.foreach(runGesture)
        tickTakes()
        if (noticeUntil != 0.0 && now > noticeUntil) {
          notice.set("")
          noticeUntil = 0.0
        }
        wrong = wrong.filter(_._2 > clock)
        if (!visible) {
          pendingStrikes = Vector.empty
          lastDrawn = None
        } else {
        val shown = song.tracks.map(_.index).filter(i => modes.now()(i) != TrackMode.Hidden).toSet
        val cssWidth = canvas.ref.clientWidth
        val dpr = dom.window.devicePixelRatio
        val waitingFor = practice.current.filter(c => after >= c.tick).fold(Set.empty[Int])(_.pitches -- practice.hits)
        val autoLit = if (waiting) Map.empty[Int, Int] else AutoPlay.sounding(autoNotes, after)
        val litTrack = userTracks.filter((pitch, _) => held(pitch)) ++ autoLit ++ replayHeld.map(_ -> 0)
        val lit = held ++ autoLit.keys ++ replayHeld
        val currentTheme = theme.now()
        val power = intensity.now()
        val dtSeconds = dt / 1000.0
        effects.step(dtSeconds)
        def emitAt(pitch: Int): (Double, Double) = (PracticeCanvas.keyCenter(pitch, cssWidth), PracticeCanvas.keyWidthPx(pitch, cssWidth))
        pendingStrikes.foreach { (pitch, track) =>
          val (cx, kw) = emitAt(pitch)
          effects.strike(currentTheme, cx, PracticeCanvas.LaneHeight.toDouble, kw, track, power)
        }
        pendingStrikes = Vector.empty
        litTrack.foreach { (pitch, track) =>
          val (cx, kw) = emitAt(pitch)
          effects.sustain(currentTheme, cx, PracticeCanvas.LaneHeight.toDouble, kw, track, dtSeconds, power)
        }
        val frameData = PracticeCanvas.Frame(song, shown, after, zoom.now(), loop.now(), lit, litTrack, wrong.keySet, waitingFor, currentTheme, repeats, hasFingers && fingers.now())
        // Paused or waiting, nothing on screen changes: the picture is only redrawn when something it shows did, and
        // once more after the last particle died so none is left behind.
        val shownNow = (frameData, cssWidth, dpr, bpm.now(), strip.element.ref.clientWidth)
        val animating = effects.particles.nonEmpty
        if (animating || animatedBefore || !lastDrawn.contains(shownNow)) {
          lastDrawn = Some(shownNow)
          animatedBefore = animating
          val bar = math.min((math.max(after, 0.0) / song.barTicks).toInt + 1, bars)
          position.set(s"Bar $bar / $bars, ${Bars.formatTime(after, song, bpm.now())} / ${Bars.formatTime(song.lengthTicks.toDouble, song, bpm.now())}")
          strip.draw(after, shown)
          val pxW = math.round(cssWidth * dpr).toInt
          val pxH = math.round(PracticeCanvas.TotalHeight * dpr).toInt
          if (canvas.ref.width != pxW || canvas.ref.height != pxH) {
            canvas.ref.width = pxW
            canvas.ref.height = pxH
          }
          val ctx = canvas.ref.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
          ctx.setTransform(dpr, 0, 0, dpr, 0, 0)
          PracticeCanvas.draw(ctx, cssWidth, frameData, EffectLayer.drawTall(_, effects.particles, currentTheme))
          EffectLayer.drawFlashes(ctx, effects.particles, currentTheme)
        }
        }
    }

    def frame(now: Double): Unit =
      if (running) {
        step(now, visible = true)
        val _ = dom.window.requestAnimationFrame(loopFrame)
      }

    // A hidden tab gets no animation frames, which used to leave a sounding note held. A timer inside a worker is not
    // throttled like page timers, so it keeps the song and its sound going while the tab is in the background.
    val ticker: Option[js.Dynamic] = Try {
      val blob = js.Dynamic.newInstance(js.Dynamic.global.Blob)(js.Array("setInterval(() => postMessage(0), 25)"), js.Dynamic.literal(`type` = "text/javascript"))
      val worker = js.Dynamic.newInstance(js.Dynamic.global.Worker)(js.Dynamic.global.URL.createObjectURL(blob))
      worker.onmessage = ((_: js.Any) => if (running && dom.document.hidden) step(dom.window.performance.now(), visible = false)): js.Function1[js.Any, Unit]
      worker
    }.toOption

    // Space pauses and resumes; Left and Right move a beat (a bar with Shift), Home goes to the loop start. None of
    // it applies while a field, list or slider has the keyboard.
    val onKey: js.Function1[dom.KeyboardEvent, Unit] = { ev =>
      val typing = ev.target match {
        case i: dom.HTMLInputElement => i.`type` == "text" || i.`type` == "file" || i.`type` == "range"
        case _: dom.HTMLSelectElement | _: dom.HTMLTextAreaElement => true
        case _ => false
      }
      if (!typing && !ev.ctrlKey && !ev.metaKey && !ev.altKey) {
        val step = (if (ev.shiftKey) song.barTicks else song.beatTicks).toDouble
        ev.code match {
          case "Space" if !ev.repeat =>
            ev.preventDefault()
            dom.document.activeElement match {
              case b: dom.HTMLButtonElement => b.blur() // otherwise releasing the key would also press the button
              case _ => ()
            }
            togglePause()
          case "ArrowLeft"  => ev.preventDefault(); seekTo(practice.position - step)
          case "ArrowRight" => ev.preventDefault(); seekTo(practice.position + step)
          case "Home"       => ev.preventDefault(); seekTo(loop.now().start.toDouble)
          case _            => ()
        }
      }
    }

    // Anything the learner presses while a take plays ends it; the list's own buttons manage playback themselves.
    def inTakes(target: dom.EventTarget): Boolean = target match {
      case e: dom.Element => e.closest(".takes") != null
      case _              => false
    }
    val stopOnPointer: js.Function1[dom.Event, Unit] = ev => if (replay.isDefined && !inTakes(ev.target)) stopReplay()
    val stopOnKey: js.Function1[dom.KeyboardEvent, Unit] = ev =>
      if (replay.isDefined && !ev.ctrlKey && !ev.metaKey && !ev.altKey) {
        stopReplay()
        ev.preventDefault()
        ev.stopImmediatePropagation() // the key that stops a take is not also Space, a seek or a typed letter
      }

    div(
      midi.events --> Observer[NoteEvent](onNote),
      midi.played --> Observer[Played] { p =>
        p match {
          case Played.NoteOn(pitch, v) => velocities += pitch -> v
          case _                       => ()
        }
        recorder = recorder.map(_.add(p, dom.window.performance.now()))
      },
      state.changes.debounce(300) --> Observer[SessionState](writeUrl),
      state.changes.debounce(500) --> Observer[SessionState](s => store.foreach(_.save(savedText(s)))),
      onMountCallback { _ =>
        dom.window.addEventListener("keydown", onKey)
        dom.window.addEventListener("keydown", stopOnKey, true)
        dom.window.addEventListener("pointerdown", stopOnPointer, true)
        val _ = dom.window.requestAnimationFrame(loopFrame)
      },
      onUnmountCallback { _ =>
        dom.window.removeEventListener("keydown", onKey)
        dom.window.removeEventListener("keydown", stopOnKey, true)
        dom.window.removeEventListener("pointerdown", stopOnPointer, true)
        stopReplay()
        takes.now().foreach(e => dom.URL.revokeObjectURL(e.url))
        running = false
        ticker.foreach(_.terminate())
        wake.dispose()
      },
      trackPicker(song, modes, () => restart(true)),
      transport(song, listening, paused, () => togglePause(), m => { listening.set(m); paused.set(false); restart(true) }, () => setLoopStartHere(), () => setLoopEndHere(), t => seekTo(t.toDouble)),
      div(
        marginTop := "12px",
        display.flex,
        flexWrap.wrap,
        alignItems.center,
        columnGap := "16px",
        rowGap := "8px",
        label(
          "Tempo: ",
          slider(SessionParams.MinBpm, SessionParams.MaxBpm, bpm.signal, v => bpm.set(v)),
          " ",
          child.text <-- bpm.signal.map(b => s"$b bpm")
        ),
        label(
          input(
            tpe := "checkbox",
            checked <-- easy.signal,
            inContext { el =>
              onChange.mapToChecked --> { e =>
                el.ref.blur() // a focused checkbox would swallow Space
                easy.set(e)
                practice = practice.copy(easy = e)
              }
            }
          ),
          " Easy: one note of a chord is enough"
        ),
        Option.when(hasFingers)(
          label(
            input(
              tpe := "checkbox",
              checked <-- fingers.signal,
              inContext { el =>
                onChange.mapToChecked --> { v =>
                  el.ref.blur()
                  fingers.set(v)
                }
              }
            ),
            " Fingering",
            title := "The finger numbers the score carries, drawn on the notes"
          )
        ).toList,
        button(
          tpe := "button",
          "Restart",
          onClick --> { _ => restart(true) }
        ),
        label(
          "Zoom: ",
          slider(SessionParams.MinZoom, SessionParams.MaxZoom, zoom.signal, v => zoom.set(v))
        ),
        label(
          "Effects: ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                theme.set(EffectTheme.parse(Some(v), reducedMotion))
              }
            },
            EffectTheme.values.toSeq.map(t => option(value := t.toString, t.toString)),
            value <-- theme.signal.map(_.toString)
          )
        ),
        label(
          "Strength: ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                intensity.set(EffectIntensity.parse(Some(v)))
              }
            },
            EffectIntensity.values.toSeq.map(i => option(value := i.toString, i.toString)),
            value <-- intensity.signal.map(_.toString)
          )
        ),
        label(
          "Loop start: ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                loopStart.set(if (v == LoopStart.WaitForKey.toString) LoopStart.WaitForKey else LoopStart.Auto)
              }
            },
            option(value := LoopStart.Auto.toString, "Right away"),
            option(value := LoopStart.WaitForKey.toString, "Wait for a key"),
            value <-- loopStart.signal.map(_.toString)
          )
        ),
        split.toList.map { ctl =>
          label(
            "Hands: ",
            select(
              option(value := "", "One track"),
              (HandSplit.Middle - 12 to HandSplit.Middle + 12).map(p => option(value := p.toString, s"Split at ${NoteNames.name(p, NoteLanguage.English)}")),
              value := ctl.at.fold("")(_.toString),
              inContext { el =>
                onChange.mapToValue --> { v =>
                  el.ref.blur()
                  // The song is rebuilt with its new tracks and reads its settings again, so they are written first.
                  val next = snapshot().copy(modes = defaults.modes, split = v.toIntOption)
                  writeUrl(next)
                  store.foreach(_.save(savedText(next)))
                  ctl.change(v.toIntOption)
                }
              }
            )
          )
        },
        button(
          tpe := "button",
          "Reset to defaults",
          onClick --> { _ => resetToDefaults() }
        ),
        button(
          tpe := "button",
          child.text <-- shortcutsOpen.signal.map(o => if (o) "Hide piano shortcuts" else "Piano shortcuts"),
          onClick --> { _ => shortcutsOpen.update(!_) }
        ),
        button(
          tpe := "button",
          child.text <-- recording.signal.map(r => if (r) "Stop recording" else "Record"),
          title := "Record what you play on the piano (A7+B7+C8 starts and stops it)",
          onClick --> { _ => toggleRecording() }
        ),
        store.filter(_.folderOffered).toList.map { st =>
          button(
            tpe := "button",
            child.text <-- st.folderWritable.signal.map(w => if (w) "Settings saved in the folder" else "Save settings in the folder"),
            disabled <-- st.folderWritable.signal,
            onClick --> { _ => st.enableFolder(savedText(snapshot())) }
          )
        }
      ),
      child.maybe <-- shortcutsOpen.signal.map(open => Option.when(open)(shortcutsPanel(controlKeys))),
      child.maybe <-- takes.signal.map(t => Option.when(t.nonEmpty)(takesPanel(takes.signal, replayNumber.signal, recording.signal, toggleReplay))),
      loopEditor(song, loop, bpm, applyLoop, stepLoop),
      p(
        role := "status",
        child.text <-- position.signal.distinct,
        span(marginLeft := "16px", child.text <-- pass.signal.map(n => s"Pass $n")),
        span(
          marginLeft := "16px",
          child.text <-- progress.signal.combineWith(listening.signal).map { case (done, total, l) =>
            if (l) "Listening" else if (total == 0) "Nothing to practise" else s"Chord $done / $total"
          }
        ),
        span(marginLeft := "16px", fontWeight := "bold", child.text <-- paused.signal.map(p => if (p) "Paused, press Space to play" else "")),
        span(marginLeft := "16px", fontWeight := "bold", color := "#2f80ed", child.text <-- notice.signal),
        span(marginLeft := "16px", fontWeight := "bold", child.text <-- holding.signal.map(h => if (h) "Play any key to start" else "")),
        span(marginLeft := "16px", color := "#666", child.text <-- wake.awake.map(a => if (a) "Screen kept awake" else ""))
      ),
      strip.element,
      SoundControls(synth),
      MidiControls(midi, keyboardFallback = false),
      div(
        textAlign := "center",
        margin := "4px 0",
        display <-- banner.signal.map(t => if (t.isEmpty) "none" else "block"),
        span(
          padding := "4px 16px",
          borderRadius := "16px",
          color := "#ffffff",
          fontWeight := "bold",
          backgroundColor <-- recording.signal.map(r => if (r) "#d93025" else "#2f80ed"),
          child.text <-- banner.signal
        )
      ),
      canvas
    )
  }

  private def slider(min: Int, max: Int, current: Signal[Int], set: Int => Unit): HtmlElement =
    input(
      tpe := "range",
      minAttr := min.toString,
      maxAttr := max.toString,
      value <-- current.map(_.toString),
      inContext { el =>
        onInput --> { _ => el.ref.value.toIntOption.foreach(set) }
      }
    )

  /** Play or pause, listen or practise, jump to a position, and mark the loop ends at the paused position. */
  private def transport(
      song: Song,
      listening: Var[Boolean],
      paused: Var[Boolean],
      toggle: () => Unit,
      setListening: Boolean => Unit,
      loopStartHere: () => Unit,
      loopEndHere: () => Unit,
      goTo: Int => Unit
  ): HtmlElement = {
    val target = input(tpe := "text", size := 5, maxLength := 7)
    div(
      marginTop := "12px",
      button(tpe := "button", child.text <-- paused.signal.map(p => if (p) "Play (Space)" else "Pause (Space)"), onClick --> { _ => toggle() }),
      span(marginLeft := "8px", color := "#666", "◀ ▶ seek a beat, Shift a bar"),
      label(
        marginLeft := "16px",
        "Mode: ",
        select(
          inContext { el =>
            onChange.mapToValue --> { v =>
              el.ref.blur()
              setListening(v == "listen")
            }
          },
          option(value := "listen", "Listen (plays itself)"),
          option(value := "practise", "Practise (waits for you)"),
          value <-- listening.signal.map(l => if (l) "listen" else "practise")
        )
      ),
      form(
        display.inlineBlock,
        marginLeft := "16px",
        onSubmit.preventDefault --> { _ =>
          Bars.parse(target.ref.value, song).foreach(goTo)
        },
        label("Go to bar.beat "),
        target,
        button(tpe := "submit", marginLeft := "4px", "Go")
      ),
      button(tpe := "button", marginLeft := "16px", "Set loop start here", disabled <-- paused.signal.map(!_), onClick --> { _ => loopStartHere() }),
      button(tpe := "button", marginLeft := "4px", "Set loop end here", disabled <-- paused.signal.map(!_), onClick --> { _ => loopEndHere() })
    )
  }

  /** From and to as bar.beat, with the times they fall at; a form so that Enter applies them. */
  /** The piano gestures with a picture each, and the few keys of the computer keyboard. */
  private def shortcutsPanel(available: Boolean): HtmlElement =
    div(
      marginTop := "8px",
      padding := "8px 12px",
      border := "1px solid #bbb",
      borderRadius := "6px",
      p(
        marginTop := "0",
        "Press these keys together on the piano: the first five are its lowest keys (on an 88-key piano, A0 is the leftmost) and Record uses its top ones. ",
        "Hold them for a moment, because the app waits to see which keys you mean. They never sound and are not judged."
      ),
      if (available) emptyNode else p(fontWeight := "bold", "This song uses those keys, so the shortcuts are off for it."),
      div(
        display.flex,
        flexWrap.wrap,
        styleProp("gap") := "16px",
        Gesture.values.toSeq.map { g =>
          div(
            width := "160px",
            div(onMountCallback(ctx => ctx.thisNode.ref.innerHTML = ControlKeys.diagram(g))),
            strong(ControlKeys.title(g)),
            div(color := "#555", ControlKeys.describe(g))
          )
        }
      ),
      p(color := "#555", "On the computer: Space plays and pauses, the arrow keys seek a beat (Shift: a bar), Home goes to the loop start.")
    )

  /** The last recordings, newest first: length, listen, and the file to keep. */
  private def takesPanel(takes: Signal[Vector[TakeEntry]], playing: Signal[Option[Int]], recording: Signal[Boolean], toggle: TakeEntry => Unit): HtmlElement =
    div(
      cls := "takes",
      marginTop := "8px",
      display.flex,
      flexWrap.wrap,
      alignItems.center,
      styleProp("gap") := "8px 20px",
      strong("Takes"),
      children <-- takes.map(_.reverse).split(_.number) { (number, e, _) =>
        span(
          s"Take $number, ${Take.formatLength(e.take.lengthMs)} ",
          button(
            tpe := "button",
            marginLeft := "4px",
            child.text <-- playing.map(p => if (p.contains(number)) "Stop" else "Play"),
            disabled <-- recording,
            onClick --> { _ => toggle(e) }
          ),
          a(marginLeft := "8px", href := e.url, download := e.name, "Download")
        )
      },
      span(color := "#666", s"The last ${Take.Kept} stay until you leave the page.")
    )

  /** A pair of buttons that move one end of the loop by a bar. */
  private def nudge(end: String, by: Int => Unit): Modifier[HtmlElement] =
    Seq(
      button(tpe := "button", marginLeft := "4px", title := s"Move the loop $end one bar earlier", "-1 bar", onClick --> { _ => by(-1) }),
      button(tpe := "button", marginLeft := "2px", title := s"Move the loop $end one bar later", "+1 bar", onClick --> { _ => by(1) })
    )

  private def loopEditor(song: Song, loop: Var[LoopRange], bpm: Var[Int], apply: LoopRange => Unit, step: Int => Unit): HtmlElement = {
    def field(text: Signal[String]): Input =
      input(tpe := "text", size := 5, maxLength := 7, value <-- text)
    val from = field(loop.signal.map(r => Bars.format(r.start, song)))
    val to = field(loop.signal.map(r => Bars.format(r.end, song)))
    def commit(): Unit =
      (Bars.parse(from.ref.value, song), Bars.parse(to.ref.value, song)) match {
        case (Some(a), Some(b)) =>
          val r = LoopRange.clamp(math.min(a, b), math.max(a, b), song)
          if (r != loop.now()) apply(r) else loop.set(r)
        case _ => loop.set(loop.now()) // not a position: put the previous text back
      }
    def time(tick: LoopRange => Int): Signal[String] =
      loop.signal.combineWith(bpm.signal).map((r, b) => Bars.formatTime(tick(r).toDouble, song, b))
    form(
      marginTop := "12px",
      onSubmit.preventDefault --> { _ => commit() },
      label("Loop from bar.beat "),
      from.amend(onBlur --> { _ => commit() }),
      nudge("start", bars => apply(LoopRange.nudgeStart(loop.now(), bars, song))),
      span(color := "#666", " (", child.text <-- time(_.start), ")"),
      label(marginLeft := "12px", "to "),
      to.amend(onBlur --> { _ => commit() }),
      nudge("end", bars => apply(LoopRange.nudgeEnd(loop.now(), bars, song))),
      span(color := "#666", " (", child.text <-- time(_.end), ")"),
      strong(marginLeft := "12px", child.text <-- loop.signal.map(r => Bars.describe(r.start, r.end, song).capitalize)),
      button(tpe := "button", marginLeft := "12px", s"First ${LoopRange.OpeningBars} bars", onClick --> { _ => apply(LoopRange.opening(song)) }),
      button(tpe := "button", marginLeft := "4px", "Full track", onClick --> { _ => apply(LoopRange.full(song)) }),
      button(
        tpe := "button",
        marginLeft := "8px",
        "◀ Previous",
        disabled <-- loop.signal.map(r => LoopRange.neighbour(r, -1, song).isEmpty),
        onClick --> { _ => step(-1) }
      ),
      button(
        tpe := "button",
        marginLeft := "4px",
        "Next ▶",
        disabled <-- loop.signal.map(r => LoopRange.neighbour(r, 1, song).isEmpty),
        onClick --> { _ => step(1) }
      ),
      button(
        tpe := "button",
        marginLeft := "4px",
        "Half",
        disabled <-- loop.signal.map(r => LoopRange.half(r, song).isEmpty),
        onClick --> { _ => LoopRange.half(loop.now(), song).foreach(apply) }
      ),
      button(
        tpe := "button",
        marginLeft := "4px",
        "Double",
        disabled <-- loop.signal.map(r => LoopRange.doubled(r, song).isEmpty),
        onClick --> { _ => LoopRange.doubled(loop.now(), song).foreach(apply) }
      ),
      // Two text fields only submit on Enter when the form has a submit button.
      button(tpe := "submit", marginLeft := "12px", "Set"),
      span(marginLeft := "12px", color := "#666", "or drag on the strip below (Shift: by beat)")
    )
  }

  private def trackPicker(song: Song, modes: Var[Map[Int, TrackMode]], restart: () => Unit): HtmlElement =
    div(
      song.tracks.map { t =>
        label(
          marginRight := "20px",
          span(
            display.inlineBlock,
            width := "12px",
            height := "12px",
            marginRight := "6px",
            backgroundColor := PracticeCanvas.color(t.index)
          ),
          s"${t.name} (${t.notes.size} notes) ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                Try(TrackMode.valueOf(v)).foreach { m =>
                  modes.update(_.updated(t.index, m))
                  restart()
                }
              }
            },
            option(value := TrackMode.Practice.toString, "I play it"),
            option(value := TrackMode.Auto.toString, "Plays itself"),
            option(value := TrackMode.Hidden.toString, "Hidden"),
            value <-- modes.signal.map(_(t.index).toString)
          )
        )
      }
    )
}
