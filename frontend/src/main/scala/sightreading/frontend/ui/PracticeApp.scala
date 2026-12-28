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
import sightreading.frontend.ui.PracticeControls.TakeEntry
import sightreading.frontend.library.{SongFile, SongStore}
import sightreading.frontend.input.{MidiInput, MidiOutput, NoteEvent}
import sightreading.frontend.library.Library
import sightreading.frontend.system.ScreenWakeLock
import sightreading.shared.{AutoPlay, Bars, Chord, ControlKeys, Gesture, HandSplit, InputMode, LibraryScan, LoopRange, LoopStart, MidiWriter, ParticleSystem, PitchEvent, Played, Practice, PracticeOutcome, Recorder, Repeats, SavedSettings, SessionParams, SessionState, SoundOutput, Song, SongNote, Take, TakeEvent, TrackMode, Velocity}

/** Practice from a MIDI file: falling notes that wait for the right keys, played on a real piano over Web MIDI. */
object PracticeApp {

  private val WrongFlashMs = 600.0
  private val NoticeMs = 3500.0
  // Room kept under the piano.
  private val BottomMarginPx = 12
  private val LeadBeats = 2
  private val MaxFrameMs = 100.0

  /** A take being played back: what is still to sound, and when it began. */
  private final case class Replaying(number: Int, pending: List[TakeEvent], startedAt: Double)

  /** What a rebuilt session takes over from the one it replaces: the mode, whether it was paused, and where it was. */
  private final case class Resume(listening: Boolean, paused: Boolean, holding: Boolean, position: Double)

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
    val midiOut = new MidiOutput(midi)
    // Set by a session that is about to be replaced by a rebuild of the same song, read by the next one.
    var resume = Option.empty[Resume]
    // Closing the page must not leave a note held on the piano.
    dom.window.addEventListener("pagehide", (_: dom.Event) => midiOut.allOff())
    List("pointerdown", "keydown", "touchstart", "click").foreach { name =>
      dom.window.addEventListener(name, (_: dom.Event) => synth.start(), true)
    }

    // The song as read, split into hands and with or without its grace notes and ornaments. The new settings are kept
    // as the saved ones, since the song reads its settings again.
    def build(raw: Song, settings: Map[String, String]): Song = {
      HandSplit(raw.withExtras(SessionParams.gracesOf(settings), SessionParams.ornamentsOf(settings)), SessionParams.splitOf(settings).filter(_ => raw.tracks.size == 1))
    }
    def rebuild(raw: Song, settings: String): Unit = {
      saved = SavedSettings.parse(settings)
      song.set(Some(build(raw, saved)))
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
                  song.set(Some(build(s, activeSettings(saved))))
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
      // The MIDI input belongs to the page, not to a session: sessions come and go with every rebuild.
      midi.bindings,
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
          val graces = SessionParams.gracesOf(activeSettings(saved))
          val ornaments = SessionParams.ornamentsOf(activeSettings(saved))
          val splitAt = SessionParams.splitOf(activeSettings(saved)).filter(_ => s.tracks.size == 2)
          val split = original.filter(_.tracks.size == 1).map(raw => SplitControl(splitAt, (_, text) => rebuild(raw, text)))
          val graceControl = original.filter(_.hasGraces).map(raw => GraceControl(text => rebuild(raw, text)))
          val ornamentControl = original.filter(_.hasOrnaments).map(raw => GraceControl(text => rebuild(raw, text)))
          val taken = resume
          resume = None
          session(s, songName, midi, midiOut, synth, saved, store, split, graceControl, ornamentControl, taken, r => resume = Some(r))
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

  /** Offered for a song with a single track: where it is split into hands now, and how to change that (given the new settings text). */
  private final case class SplitControl(at: Option[Int], change: (Option[Int], String) => Unit)

  /** Offered for a song with grace notes (or ornaments): whether they are played now, and how to change that (given the new settings text). */
  private final case class GraceControl(change: String => Unit)

  /** A link with any setting reproduces exactly that; a bare address opens with what was saved for the song. */
  private def activeSettings(saved: Map[String, String]): Map[String, String] = {
    val linked = new dom.URLSearchParams(dom.window.location.search)
    val fromLink = SessionParams.Keys.flatMap(k => Option(linked.get(k)).map(v => k -> v.take(40))).toMap
    if (fromLink.nonEmpty) fromLink else saved
  }

  private def session(song: Song, songName: Option[String], midi: MidiInput, midiOut: MidiOutput, synth: Synth, saved: Map[String, String], store: Option[SongStore], split: Option[SplitControl], graceControl: Option[GraceControl], ornamentControl: Option[GraceControl], resumed: Option[Resume], handOver: Resume => Unit): HtmlElement = {
    val reducedMotion = dom.window.matchMedia("(prefers-reduced-motion: reduce)").matches
    val defaults = SessionParams.defaults(song, reducedMotion)
    val initial = SessionParams.decode(activeSettings(saved), defaults, song)
    val modes = Var(initial.modes.zipWithIndex.map((m, i) => i -> m).toMap)
    val loop = Var(initial.loop)
    val speed = Var(initial.speed)
    // The written tempo at the playhead, for the tempo label.
    val playheadBpm = Var(song.bpm)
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
    val graces = initial.graces
    val ornaments = initial.ornaments
    val hasFingers = song.tracks.exists(_.notes.exists(_.finger.isDefined))
    val shortcutsOpen = Var(false)
    val settingsOpen = Var(false)
    val sound = new SoundControls.Model(synth)
    val output = Var(initial.output)
    // The app's own sound goes where the output setting says; the learner's own keys never go to MIDI.
    def silence(): Unit = {
      synth.allOff()
      midiOut.allOff()
    }
    def appOn(pitch: Int, velocity: Int = Velocity.Default): Unit = {
      if (output.now().speakers) synth.noteOn(pitch, InputMode.Midi, velocity)
      if (output.now().midi && !sound.muted.now()) midiOut.noteOn(pitch, velocity)
    }
    def appOff(pitch: Int): Unit = {
      if (output.now().speakers) synth.noteOff(pitch)
      midiOut.noteOff(pitch)
    }
    def appSustain(down: Boolean): Unit = {
      if (output.now().speakers) synth.setSustain(down)
      if (!down || (output.now().midi && !sound.muted.now())) midiOut.sustain(down)
    }
    // True while a run waits at its beginning for the learner's first key.
    val holding = Var(false)
    // Listen: every track plays by itself and nothing waits. Practise: the wait mode. A song from the library opens
    // paused, and so does any song while the browser still keeps audio silent (a drop is not a click): it starts on the
    // first key or click instead of playing without sound.
    val listening = Var(resumed.forall(_.listening))
    val paused = Var(resumed.fold(songName.isDefined || !synth.running)(_.paused))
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
    val bars = song.meters.barCount(song.lengthTicks)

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
      silence()
      holding.set(!listening.now() && loopStart.now() == LoopStart.WaitForKey)
    }
    restart(true)
    // A rebuilt session carries on where the one before it was.
    resumed.foreach { r =>
      seekTo(r.position)
      holding.set(r.holding)
    }
    // Called just before the song is rebuilt (hands, grace notes): the next session takes this over.
    def handOverToRebuild(): Unit = handOver(Resume(listening.now(), paused.now(), holding.now(), practice.position))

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
      silence()
    }

    def togglePause(): Unit = {
      val next = !paused.now()
      paused.set(next)
      if (next) silence()
    }

    // The paused position, to the nearest beat, becomes one end of the loop.
    def setLoopStartHere(): Unit = {
      val p = math.max(practice.position, 0.0).round.toInt
      applyLoop(LoopRange.clamp(p, math.max(loop.now().end, song.meters.beatAfter(p)), song))
    }
    def setLoopEndHere(): Unit = {
      val p = math.max(practice.position, 0.0).round.toInt
      applyLoop(LoopRange.clamp(math.min(loop.now().start, song.meters.beatBefore(p)), p, song))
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
      replayHeld.foreach(appOff)
      replayHeld = Set.empty
      appSustain(false)
      replay = None
      replayNumber.set(None)
    }

    def startReplay(e: TakeEntry): Unit = {
      stopReplay()
      silence()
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
          val at = math.max(practice.position, 0.0).toInt
          val playedBpm = math.round(song.tempos.bpmAt(at) * speed.now() / 100.0).toInt
          val file = MidiWriter.write(take, playedBpm, song.meters.beatsPerBarAt(at), song.meters.beatTicksAt(at))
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
          case Played.NoteOn(p, v) => replayHeld += p; appOn(p, v)
          case Played.NoteOff(p)   => replayHeld -= p; appOff(p)
          case Played.Pedal(down)  => appSustain(down)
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
      case Gesture.Double   => moveLoop(LoopRange.doubled(loop.now(), song), "The loop already reaches the end")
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
      Signal.combine(speed.signal, zoom.signal, loop.signal, modes.signal, theme.signal, intensity.signal, loopStart.signal, easy.signal, fingers.signal.combineWith(output.signal)).map { (b, z, l, m, t, i, s, e, fo) =>
        SessionState(b, z, l, song.tracks.map(tr => m(tr.index)), t, i, s, e, splitNow, fo._1, fo._2, graces, ornaments)
      }

    def snapshot(): SessionState =
      SessionState(speed.now(), zoom.now(), loop.now(), song.tracks.map(tr => modes.now()(tr.index)), theme.now(), intensity.now(), loopStart.now(), easy.now(), splitNow, fingers.now(), output.now(), graces, ornaments)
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

    // The song is rebuilt with or without its grace notes and ornaments and reads its settings again, so they are written first.
    def setToggle(ctl: GraceControl, next: SessionState): Unit = {
      writeUrl(next)
      store.foreach(_.save(savedText(next)))
      handOverToRebuild()
      ctl.change(savedText(next))
    }

    def resetToDefaults(): Unit = {
      modes.set(defaults.modes.zipWithIndex.map((m, i) => i -> m).toMap)
      loop.set(defaults.loop)
      speed.set(defaults.speed)
      zoom.set(defaults.zoom)
      theme.set(defaults.theme)
      intensity.set(defaults.intensity)
      loopStart.set(defaults.loopStart)
      easy.set(defaults.easy)
      fingers.set(defaults.fingers)
      output.set(defaults.output)
      restart(true)
      // The grace notes and ornaments are part of the song as built, so putting them back rebuilds it.
      if (graces != defaults.graces || ornaments != defaults.ornaments) graceControl.orElse(ornamentControl).foreach(ctl => setToggle(ctl, snapshot().copy(graces = defaults.graces, ornaments = defaults.ornaments)))
    }

    val strip = new TimelineStrip(song, () => loop.now(), applyLoop, t => seekTo(t.toDouble))
    var laneHeight = PracticeCanvas.MinLaneHeight
    // Dragging the falling notes (or the wheel) scrubs: notes moving down is the song moving forward.
    var scrub = Option.empty[(Double, Double)]
    // The song position `dy` pixels further along the lane, which is laid out at one speed whatever the tempo.
    def laneMoved(from: Double, dy: Double): Double =
      song.tempos.unlayout(song.tempos.layout(from) + dy * song.beatTicks / zoom.now())
    lazy val canvas: ReactiveHtmlElement[dom.html.Canvas] = canvasTag(
      display.block,
      width := "100%",
      height := s"${PracticeCanvas.MinLaneHeight + PracticeCanvas.KeyboardHeight}px",
      styleProp("touch-action") := "none"
    ).amend(
      onPointerDown --> { ev =>
        if (ev.clientY - canvas.ref.getBoundingClientRect().top < laneHeight) {
          scrub = Some((ev.clientY, practice.position))
          scrubbing = true
          canvas.ref.setPointerCapture(ev.pointerId)
        }
      },
      onPointerMove --> { ev =>
        scrub.foreach((y0, p0) => seekTo(laneMoved(p0, ev.clientY - y0)))
      },
      onPointerUp --> { _ => scrub = None; scrubbing = false },
      onPointerCancel --> { _ => scrub = None; scrubbing = false },
      onWheel.preventDefault --> { ev => seekTo(laneMoved(practice.position, ev.deltaY)) }
    )
    // The lane takes what the window leaves below the controls, so the piano stays at the bottom of the window.
    def fitLane(): Int = {
      val top = canvas.ref.getBoundingClientRect().top + dom.window.pageYOffset
      val room = dom.window.innerHeight - top - PracticeCanvas.KeyboardHeight - BottomMarginPx
      math.min(math.max(room.toInt, PracticeCanvas.MinLaneHeight), PracticeCanvas.MaxLaneHeight)
    }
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
        practice = if (holding.now() || paused.now() || scrubbing || replay.isDefined) practice else practice.advance(song.tempos.advance(before, dt / 1000.0, speed.now() / 100.0) - before)
        val after = practice.position
        val waiting = practice.current.exists(c => after >= c.tick)
        AutoPlay.events(autoNotes, before, after).foreach {
          case PitchEvent.On(p)  => appOn(p)
          case PitchEvent.Off(p) => appOff(p)
        }
        AutoPlay.starts(autoNotes, before, after).foreach(n => pendingStrikes :+= (n.pitch -> n.track))
        // While the song waits for the learner, whatever played by itself goes quiet instead of droning on.
        if (waiting && !stalled) silence()
        stalled = waiting
        if (listening.now()) {
          if (after >= song.lengthTicks) restart(false, Some(-(LeadBeats * song.beatTicks).toDouble))
        } else if (practice.finished && after >= loop.now().end) {
          pass.update(_ + 1)
          restart(false)
        }
        // The screen stays awake while the song plays itself (Listen, an auto-play track, a take), not while it waits for the learner.
        wake.setPlaying(replay.isDefined || (!paused.now() && !holding.now() && (listening.now() || modes.now().values.exists(_ == TrackMode.Auto))))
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
        laneHeight = fitLane()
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
          effects.strike(currentTheme, cx, laneHeight.toDouble, kw, track, power)
        }
        pendingStrikes = Vector.empty
        litTrack.foreach { (pitch, track) =>
          val (cx, kw) = emitAt(pitch)
          effects.sustain(currentTheme, cx, laneHeight.toDouble, kw, track, dtSeconds, power)
        }
        val frameData = PracticeCanvas.Frame(song, shown, after, zoom.now(), loop.now(), lit, litTrack, wrong.keySet, waitingFor, currentTheme, repeats, hasFingers && fingers.now(), laneHeight)
        // Paused or waiting, nothing on screen changes: the picture is only redrawn when something it shows did, and
        // once more after the last particle died so none is left behind.
        val shownNow = (frameData, cssWidth, dpr, speed.now(), strip.element.ref.clientWidth)
        val animating = effects.particles.nonEmpty
        if (animating || animatedBefore || !lastDrawn.contains(shownNow)) {
          lastDrawn = Some(shownNow)
          animatedBefore = animating
          val bar = math.min(song.meters.barOf(math.max(after, 0.0).toInt) + 1, bars)
          position.set(s"Bar $bar / $bars, ${Bars.formatTime(after, song, speed.now())} / ${Bars.formatTime(song.lengthTicks.toDouble, song, speed.now())}")
          val written = math.round(song.tempos.bpmAt(after)).toInt
          if (playheadBpm.now() != written) playheadBpm.set(written)
          strip.draw(after, shown)
          val pxW = math.round(cssWidth * dpr).toInt
          val totalHeight = laneHeight + PracticeCanvas.KeyboardHeight
          canvas.ref.style.height = s"${totalHeight}px"
          val pxH = math.round(totalHeight * dpr).toInt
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
        // A beat (a bar with Shift) from the position, following the time signature there.
        def moved(direction: Int): Double = {
          val at = practice.position
          if (at < 0) at + direction * song.beatTicks
          else (if (ev.shiftKey) song.meters.moveBars(at.toInt, direction) else song.meters.moveBeats(at.toInt, direction)).toDouble
        }
        ev.code match {
          case "Space" if !ev.repeat =>
            ev.preventDefault()
            dom.document.activeElement match {
              case b: dom.HTMLButtonElement => b.blur() // otherwise releasing the key would also press the button
              case _ => ()
            }
            togglePause()
          case "ArrowLeft"  => ev.preventDefault(); seekTo(moved(-1))
          case "ArrowRight" => ev.preventDefault(); seekTo(moved(1))
          case "Home"       => ev.preventDefault(); seekTo(loop.now().start.toDouble)
          case "KeyS"       => ev.preventDefault(); settingsOpen.update(!_)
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

    val controls = PracticeControls.Ctx(
      song = song,
      modes = modes,
      loop = loop,
      speed = speed,
      playheadBpm = playheadBpm,
      zoom = zoom,
      theme = theme,
      intensity = intensity,
      loopStart = loopStart,
      easy = easy,
      fingers = fingers,
      output = output,
      midiOut = midiOut,
      listening = listening,
      paused = paused,
      hasFingers = hasFingers,
      reducedMotion = reducedMotion,
      hands = split.map { ctl =>
        PracticeControls.HandsControl(
          ctl.at,
          at => {
            // The song is rebuilt with its new tracks and reads its settings again, so they are written first.
            val next = snapshot().copy(modes = defaults.modes, split = at)
            writeUrl(next)
            store.foreach(_.save(savedText(next)))
            handOverToRebuild()
            ctl.change(at, savedText(next))
          }
        )
      },
      graces = graceControl.map(ctl => PracticeControls.GracesControl(graces, v => setToggle(ctl, snapshot().copy(graces = v)))),
      ornaments = ornamentControl.map(ctl => PracticeControls.OrnamentsControl(ornaments, v => setToggle(ctl, snapshot().copy(ornaments = v)))),
      folder = store.filter(_.folderOffered).map(st => PracticeControls.FolderControl(st.folderWritable.signal, () => st.enableFolder(savedText(snapshot())))),
      recording = recording.signal,
      takes = takes.signal,
      replayNumber = replayNumber.signal,
      restart = () => restart(true),
      togglePause = () => togglePause(),
      setListening = m => { listening.set(m); paused.set(false); restart(true) },
      setEasy = e => { easy.set(e); practice = practice.copy(easy = e) },
      loopStartHere = () => setLoopStartHere(),
      loopEndHere = () => setLoopEndHere(),
      goTo = t => seekTo(t.toDouble),
      applyLoop = applyLoop,
      stepLoop = stepLoop,
      toggleRecording = () => toggleRecording(),
      toggleReplay = toggleReplay,
      resetToDefaults = () => resetToDefaults()
    )

    div(
      midi.events --> Observer[NoteEvent](onNote),
      // Switching the output or muting must not leave a note sounding where it no longer belongs.
      output.signal.changes --> Observer[SoundOutput](_ => silence()),
      sound.muted.signal.changes --> Observer[Boolean](_ => midiOut.allOff()),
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
        silence()
        takes.now().foreach(e => dom.URL.revokeObjectURL(e.url))
        running = false
        ticker.foreach(_.terminate())
        wake.dispose()
      },
      PracticeControls.trackChips(controls),
      SingleBarShell(controls, sound, midi, settingsOpen),
      p(
        cls := "status",
        role := "status",
        title := "Where you are in the song, which pass this is, and what the app is doing.",
        child.text <-- position.signal.distinct,
        span(child.text <-- pass.signal.map(n => s"Pass $n")),
        span(
          child.text <-- progress.signal.combineWith(listening.signal).map { case (done, total, l) =>
            if (l) "Listening" else if (total == 0) "Nothing to practise" else s"Chord $done / $total"
          }
        ),
        span(fontWeight := "bold", child.text <-- paused.signal.map(p => if (p) "Paused, press Space to play" else "")),
        span(fontWeight := "bold", color := "#2f80ed", child.text <-- notice.signal),
        span(fontWeight := "bold", child.text <-- holding.signal.map(h => if (h) "Play any key to start" else "")),
        span(color := "#666", child.text <-- wake.awake.map(a => if (a) "Screen kept awake" else "")),
        SoundControls.hint(sound),
        PracticeControls.shortcutsButton(shortcutsOpen),
        span(
          cls := "hint",
          title := "Drag on the timeline strip to draw a loop. Hold Shift to snap to beats instead of bars.",
          "Drag on the strip to loop (Shift: by beat) \u00B7 ",
          span(title := "Left and right arrow keys move one beat, Shift moves one bar.", "\u2190 \u2192 seek a beat, Shift a bar")
        )
      ),
      PracticeControls.shortcutsPanelFor(shortcutsOpen, controlKeys),
      strip.element,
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
}
