package sightreading.frontend.ui

import scala.scalajs.js

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.audio.Synth
import sightreading.frontend.input.{MidiInput, NoteEvent, VirtualKeyboard}
import sightreading.frontend.notation.Highlight
import sightreading.frontend.storage.Storage
import sightreading.shared.{InputMode, KeyboardLayout, KeyMark, NoteGenerator, Outcome, PracticeSettings, Progress, NoteLanguage, RecordGroup, Score, StoredSettings, WrongFeedback}

object App {

  private val WrongFlashMs = 800

  def apply(): HtmlElement = {
    val rng = scala.util.Random
    val settings = Var(PracticeSettings.default.copy(hand = StoredSettings.parseHand(Storage.read(StoredSettings.HandKey))))
    val language = Var(StoredSettings.parseLanguage(Storage.read(StoredSettings.LanguageKey)))
    val mode = Var(InputMode.Virtual)
    val progress = Var(
      Progress.fromStored(
        StoredSettings.parseRecord(Storage.read(StoredSettings.RecordSingleKey)),
        StoredSettings.parseRecord(Storage.read(StoredSettings.RecordBothKey))
      )
    )
    val score = Var(Score.start(settings.now(), rng = rng))
    // The pitch of the last wrong press while its flash is showing; the staff and the keyboard both follow it.
    val wrongPress = Var(Option.empty[Int])
    val highlight = wrongPress.signal.map(w => if (w.isDefined) Highlight.Wrong else Highlight.Normal).distinct
    val keyMark: Signal[Option[KeyMark]] = wrongPress.signal.map { w =>
      w.map(WrongFeedback.locate(_, KeyboardLayout.FullRange))
    }
    val expectedKeys: Signal[Set[Int]] = wrongPress.signal.combineWith(score.signal, mode.signal).map { (w, sc, m) =>
      if (w.isDefined) WrongFeedback.expected(sc, m) else Set.empty[Int]
    }
    val input = new VirtualKeyboard(settings.signal.map(KeyboardLayout.range))
    val midi = new MidiInput
    val synth = new Synth
    var flashTimer: Option[js.timers.SetTimeoutHandle] = None

    def clearWrong(): Unit = {
      flashTimer.foreach(js.timers.clearTimeout)
      flashTimer = None
      wrongPress.set(None)
    }

    // The active input is whichever one produced the last note-on; a switch restarts the current step.
    def play(pitch: Int, source: InputMode): Unit = {
      val base =
        if (source != mode.now()) {
          clearWrong()
          mode.set(source)
          score.now().restartStep
        } else score.now()
      val (next, outcome) = base.play(pitch, source, NoteGenerator.next(settings.now(), rng))
      // Clear a wrong flash before the score changes, so the step's animation is not cut short by a second redraw.
      if (outcome != Outcome.Wrong) clearWrong()
      score.set(next)
      val group = RecordGroup.of(settings.now().hand)
      val before = progress.now()
      val after = before.onOutcome(outcome, group, base.remaining.contains(pitch))
      progress.set(after)
      if (after.record(group) != before.record(group)) {
        val key = if (group == RecordGroup.Single) StoredSettings.RecordSingleKey else StoredSettings.RecordBothKey
        Storage.write(key, StoredSettings.encodeRecord(after.record(group)))
      }
      if (outcome == Outcome.Wrong) {
        wrongPress.set(WrongFeedback.next(wrongPress.now(), outcome, pitch))
        flashTimer.foreach(js.timers.clearTimeout)
        flashTimer = Some(js.timers.setTimeout(WrongFlashMs.toDouble) {
          flashTimer = None
          wrongPress.set(None)
        })
      }
    }

    // Any setting change starts a fresh window; the counters and the streak carry on. The wrong-note flash is cleared.
    def applySettings(next: PracticeSettings): Unit = {
      Storage.write(StoredSettings.HandKey, StoredSettings.encodeHand(next.hand))
      // One transaction, so the score is never drawn with the new hand but the old window.
      Var.set(settings -> next, score -> Score.restarted(score.now(), next, rng = rng))
      clearWrong()
    }

    // Only the displayed names change; the score, the streak and the staff are untouched.
    def applyLanguage(next: NoteLanguage): Unit = {
      Storage.write(StoredSettings.LanguageKey, StoredSettings.encodeLanguage(next))
      language.set(next)
    }

    def resetRecords(): Unit = {
      if (dom.window.confirm("Reset both records?")) {
        progress.update(_.resetRecords)
        Storage.write(StoredSettings.RecordSingleKey, StoredSettings.encodeRecord(0))
        Storage.write(StoredSettings.RecordBothKey, StoredSettings.encodeRecord(0))
      }
    }

    // Audio needs a user gesture: the first click, key press or touch creates or resumes the context.
    // Capture listeners that never call preventDefault, so existing handlers and default actions are untouched.
    List("pointerdown", "keydown", "touchstart", "click").foreach { name =>
      dom.window.addEventListener(name, (_: dom.Event) => synth.start(), true)
    }

    div(
      cls := "layout",
      Layout.widthVar,
      EventStream.merge(
        input.events.map((InputMode.Virtual, _)),
        midi.events.map((InputMode.Midi, _))
      ) --> {
        case (source, NoteEvent.On(pitch)) =>
          synth.noteOn(pitch, source)
          play(pitch, source)
        case (source, NoteEvent.Off(pitch)) =>
          synth.noteOff(pitch)
          // A release from an input that is no longer the active one must not touch the score.
          if (source == mode.now()) score.update(_.release(pitch, source))
      },
      h1(cls := "sr-only", "Sight-Reading Trainer"),
      SettingsPanel(settings, applySettings, language, applyLanguage),
      p(
        "Played: ",
        child.text <-- score.signal.map(_.played.toString),
        " | Mistakes: ",
        child.text <-- score.signal.map(_.mistakes.toString)
      ),
      ProgressComponent(progress.signal, settings.signal.map(s => RecordGroup.of(s.hand)).distinct, resetRecords),
      ScoreComponent(score.signal, settings.signal.map(_.hand).distinct, highlight),
      p(
        cls := "input-mode",
        child.text <-- mode.signal.map {
          case InputMode.Midi    => "Input: MIDI piano"
          case InputMode.Virtual => "Input: on-screen keyboard"
        }
      ),
      p(
        cls := "hint",
        role := "status",
        aria.live := "polite",
        child.text <-- score.signal.combineWith(settings.signal.map(_.hand), mode.signal, language.signal).map { (sc, h, m, l) =>
          sc.hint(h, m, l).getOrElse("")
        }
      ),
      SoundControls(synth),
      MidiControls(midi),
      KeyboardComponent(input, midi.pitches, keyMark, expectedKeys, language.signal)
    )
  }
}
