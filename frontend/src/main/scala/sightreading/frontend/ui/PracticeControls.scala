package sightreading.frontend.ui

import scala.util.Try

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.input.{MidiInput, MidiOutput}
import sightreading.shared.{Bars, ControlKeys, EffectIntensity, EffectTheme, ExtraNotes, Gesture, HandSplit, LoopRange, LoopStart, NoteLanguage, NoteNames, SessionParams, Song, SoundOutput, Take, TrackMode}

/**
 * The practice page's controls as small views, so that a shell (today the single bar with a settings popover, see
 * [[SingleBarShell]]) only decides where each one goes. Every view takes the session's state through [[Ctx]].
 */
object PracticeControls {

  /** A recording kept for a while: shown in the list, played back, or downloaded from its `url`. */
  final case class TakeEntry(number: Int, take: Take, name: String, url: String)

  /** Offered for a song with a single track: where it is split into hands now, and how to change that. */
  final case class HandsControl(at: Option[Int], change: Option[Int] => Unit)

  /** Offered for a song with grace notes: what they do now, and how to change that. */
  final case class GracesControl(now: ExtraNotes, change: ExtraNotes => Unit)

  /** Offered for a song with ornaments (trills, mordents, turns, rolled chords): what they do now, and how to change that. */
  final case class OrnamentsControl(now: ExtraNotes, change: ExtraNotes => Unit)

  /** Offered when the song can keep its settings in the library folder. */
  final case class FolderControl(writable: Signal[Boolean], enable: () => Unit)

  /** What the views need from a session: its state and what its buttons do. */
  final case class Ctx(
      song: Song,
      modes: Var[Map[Int, TrackMode]],
      loop: Var[LoopRange],
      speed: Var[Int],
      playheadBpm: Var[Int],
      zoom: Var[Int],
      theme: Var[EffectTheme],
      intensity: Var[EffectIntensity],
      loopStart: Var[LoopStart],
      easy: Var[Boolean],
      fingers: Var[Boolean],
      output: Var[SoundOutput],
      midiOut: MidiOutput,
      listening: Var[Boolean],
      paused: Var[Boolean],
      hasFingers: Boolean,
      reducedMotion: Boolean,
      hands: Option[HandsControl],
      graces: Option[GracesControl],
      ornaments: Option[OrnamentsControl],
      folder: Option[FolderControl],
      recording: Signal[Boolean],
      takes: Signal[Vector[TakeEntry]],
      replayNumber: Signal[Option[Int]],
      restart: () => Unit,
      togglePause: () => Unit,
      setListening: Boolean => Unit,
      setEasy: Boolean => Unit,
      loopStartHere: () => Unit,
      loopEndHere: () => Unit,
      goTo: Int => Unit,
      applyLoop: LoopRange => Unit,
      stepLoop: Int => Unit,
      toggleRecording: () => Unit,
      toggleReplay: TakeEntry => Unit,
      resetToDefaults: () => Unit
  )

  /** Drops the focus from a button once it was pressed, so that Space keeps playing and pausing. */
  val blurButtons: Modifier[HtmlElement] =
    onClick --> { ev =>
      ev.target match {
        case b: dom.HTMLButtonElement => b.blur()
        case _                        => ()
      }
    }

  /** Small explanatory text; `below` puts it on its own line under the row's controls. */
  private def caption(text: String, below: Boolean = true): HtmlElement = span(cls := "cap", cls("below") := below, text)
  private def row(mods: Modifier[HtmlElement]*): HtmlElement = div(cls := "row", mods)
  private def rows(mods: Modifier[HtmlElement]*): HtmlElement = div(cls := "rows", mods)
  private def group(mods: Modifier[HtmlElement]*): HtmlElement = span(cls := "grp", mods)

  def slider(min: Int, max: Int, current: Signal[Int], set: Int => Unit): HtmlElement =
    input(
      tpe := "range",
      minAttr := min.toString,
      maxAttr := max.toString,
      value <-- current.map(_.toString),
      inContext { el =>
        Seq(
          onInput --> { _ => el.ref.value.toIntOption.foreach(set) },
          onMouseUp --> { _ => el.ref.blur() } // a focused slider would swallow Space
        )
      }
    )

  // ---- Tracks ----

  /** One chip per track: its colour, name and note count, and what the track does. */
  def trackChips(c: Ctx): HtmlElement =
    div(
      cls := "chips",
      c.song.tracks.map { t =>
        div(
          cls := "chip",
          span(cls := "sw", backgroundColor := PracticeCanvas.color(t.index), title := "This colour is how this track's notes look on the lane and the strip."),
          span(title := "This colour is how this track's notes look on the lane and the strip.", t.name, " ", small(s"${t.notes.size} notes")),
          select(
            title := "Choose what this track does: you play it, it plays itself, or it is hidden.",
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                Try(TrackMode.valueOf(v)).foreach { m =>
                  c.modes.update(_.updated(t.index, m))
                  c.restart()
                }
              }
            },
            option(value := TrackMode.Practice.toString, "I play it"),
            option(value := TrackMode.Auto.toString, "Plays itself"),
            option(value := TrackMode.Hidden.toString, "Hidden"),
            value <-- c.modes.signal.map(_(t.index).toString)
          )
        )
      }
    )

  // ---- Transport and loop buttons ----

  def playButton(c: Ctx): HtmlElement =
    button(
      tpe := "button",
      cls := "pri",
      title := "Start or pause the song. Space does the same.",
      child.text <-- c.paused.signal.map(p => if (p) "▶ Play" else "Pause"),
      onClick --> { _ => c.togglePause() }
    )

  def modeSelect(c: Ctx): HtmlElement =
    select(
      title := "Listen plays every track by itself. Practise waits for you to play the notes of your tracks.",
      inContext { el =>
        onChange.mapToValue --> { v =>
          el.ref.blur()
          c.setListening(v == "listen")
        }
      },
      option(value := "listen", "Listen"),
      option(value := "practise", "Practise"),
      value <-- c.listening.signal.map(l => if (l) "listen" else "practise")
    )

  private val TempoTip = "How fast the song plays, as a percent of the written tempo; every tempo change in the song is scaled. Shown: the written tempo at the playhead, and the percent with the tempo it makes. Slower is easier to learn."

  def tempo(c: Ctx): HtmlElement =
    span(
      cls := "tempo",
      title := TempoTip,
      label("Tempo"),
      slider(SessionParams.MinSpeed, SessionParams.MaxSpeed, c.speed.signal, v => c.speed.set(v)).amend(title := TempoTip),
      b(cls := "bpm", title := TempoTip, child.text <-- c.playheadBpm.signal.combineWith(c.speed.signal).map((written, percent) => Bars.tempoLabel(written, percent)))
    )

  def restartButton(c: Ctx): HtmlElement =
    button(tpe := "button", "Restart", title := "Go back to the start of the loop and begin a fresh pass.", onClick --> { _ => c.restart() })

  def loopLabel(c: Ctx): HtmlElement =
    span(
      title := "The bars covered by the loop right now.",
      span(cls := "lbl", "Loop"),
      strong(child.text <-- c.loop.signal.map(r => Bars.describe(r.start, r.end, c.song).capitalize))
    )

  /** Previous and Next: move the loop by its own length. */
  def loopSteps(c: Ctx): HtmlElement =
    group(
      button(
        tpe := "button",
        "◀ Prev",
        title := "Move the loop back by its own length. A0, B0 and C1 together on the piano do the same.",
        disabled <-- c.loop.signal.map(r => LoopRange.neighbour(r, -1, c.song).isEmpty),
        onClick --> { _ => c.stepLoop(-1) }
      ),
      button(
        tpe := "button",
        "Next ▶",
        title := "Move the loop forward by its own length. B0 and C1 together on the piano do the same.",
        disabled <-- c.loop.signal.map(r => LoopRange.neighbour(r, 1, c.song).isEmpty),
        onClick --> { _ => c.stepLoop(1) }
      )
    )

  /** Half and Double: change the loop's length, keeping its start. */
  def loopSize(c: Ctx): HtmlElement =
    group(
      button(
        tpe := "button",
        "Half",
        title := "Make the loop half as long, keeping its start. A0 and A#0 together on the piano do the same.",
        disabled <-- c.loop.signal.map(r => LoopRange.half(r, c.song).isEmpty),
        onClick --> { _ => LoopRange.half(c.loop.now(), c.song).foreach(c.applyLoop) }
      ),
      button(
        tpe := "button",
        "Double",
        title := "Make the loop twice as long: the start stays and the end moves later. A#0 and B0 together on the piano do the same.",
        disabled <-- c.loop.signal.map(r => LoopRange.doubled(r, c.song).isEmpty),
        onClick --> { _ => LoopRange.doubled(c.loop.now(), c.song).foreach(c.applyLoop) }
      )
    )

  def loopPresets(c: Ctx): HtmlElement =
    group(
      button(tpe := "button", s"First ${LoopRange.OpeningBars}", title := "Loop the first four bars of the song.", onClick --> { _ => c.applyLoop(LoopRange.opening(c.song)) }),
      button(tpe := "button", "Full", title := "Loop the whole song.", onClick --> { _ => c.applyLoop(LoopRange.full(c.song)) })
    )

  /** Mark the loop ends at the paused position. */
  def loopHere(c: Ctx): HtmlElement =
    group(
      button(tpe := "button", "Set start", title := "Make the current position the start of the loop. Works while paused.", disabled <-- c.paused.signal.map(!_), onClick --> { _ => c.loopStartHere() }),
      button(tpe := "button", "Set end", title := "Make the current position the end of the loop. Works while paused.", disabled <-- c.paused.signal.map(!_), onClick --> { _ => c.loopEndHere() })
    )

  // ---- Settings groups ----

  private val extraLabels = Vector(ExtraNotes.Required -> "Required", ExtraNotes.ShownOnly -> "Shown only", ExtraNotes.Hidden -> "Hidden")

  private def extraRow(name: String, tip: String, hint: String, now: ExtraNotes, change: ExtraNotes => Unit): HtmlElement =
    row(
      label(
        title := tip,
        s"$name ",
        select(
          extraLabels.map((v, text) => option(value := v.param, text)),
          value := now.param,
          inContext { el =>
            onChange.mapToValue --> { v =>
              el.ref.blur()
              ExtraNotes.values.find(_.param == v).foreach(change)
            }
          }
        )
      ),
      caption(hint)
    )

  /** How the song waits: Easy, Fingering, Hands, Loop start. */
  def practiceGroup(c: Ctx): HtmlElement =
    rows(
      row(
        label(
          title := "Playing one note of a chord is enough to move on. Wrong notes still do not count.",
          input(
            tpe := "checkbox",
            checked <-- c.easy.signal,
            inContext { el =>
              onChange.mapToChecked --> { e =>
                el.ref.blur() // a focused checkbox would swallow Space
                c.setEasy(e)
              }
            }
          ),
          " Easy"
        ),
        caption("One note of a chord is enough to move on.")
      ),
      Option.when(c.hasFingers)(
        row(
          label(
            title := "Show the finger numbers from the score on the notes.",
            input(
              tpe := "checkbox",
              checked <-- c.fingers.signal,
              inContext { el =>
                onChange.mapToChecked --> { v =>
                  el.ref.blur()
                  c.fingers.set(v)
                }
              }
            ),
            " Fingering"
          ),
          caption("Show finger numbers on the notes.")
        )
      ).toList,
      c.graces.toList.map { ctl =>
        extraRow("Grace notes", "Short ornament notes before a main note. Required: Practise mode asks for them. Shown only: they fall and sound but are not asked for. Hidden: left out. Changing it reloads the song.", "Short ornament notes before a main note.", ctl.now, ctl.change)
      },
      c.ornaments.toList.map { ctl =>
        extraRow("Ornaments", "The ornaments the score marks: trills, mordents, turns and rolled chords. Required: Practise mode asks for every extra note. Shown only: they fall and sound but are not asked for. Hidden: played as written. Changing it reloads the song.", "Trills, mordents, turns and rolled chords.", ctl.now, ctl.change)
      },
      c.hands.toList.map { ctl =>
        row(
          label(
            title := "Split a single-track song into a right hand and a left hand at the chosen key.",
            "Hands ",
            select(
              option(value := "", "One track"),
              (HandSplit.Middle - 12 to HandSplit.Middle + 12).map(p => option(value := p.toString, s"Split at ${NoteNames.name(p, NoteLanguage.English)}")),
              value := ctl.at.fold("")(_.toString),
              inContext { el =>
                onChange.mapToValue --> { v =>
                  el.ref.blur()
                  ctl.change(v.toIntOption)
                }
              }
            )
          ),
          caption("Which key divides the right hand from the left.")
        )
      },
      row(
        label(
          title := "Right away starts each pass at once. Wait for a key holds each pass until you play any key.",
          "Loop start ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                c.loopStart.set(if (v == LoopStart.WaitForKey.toString) LoopStart.WaitForKey else LoopStart.Auto)
              }
            },
            option(value := LoopStart.Auto.toString, "Right away"),
            option(value := LoopStart.WaitForKey.toString, "Wait for a key"),
            value <-- c.loopStart.signal.map(_.toString)
          )
        ),
        caption("Whether each pass starts at once or waits for you.")
      )
    )

  /** How it is drawn: Zoom, Effects, Strength. */
  def lookGroup(c: Ctx): HtmlElement =
    rows(
      row(
        label(
          title := "How much time the falling notes show at once. More zoom shows less time and bigger notes.",
          "Zoom ",
          slider(SessionParams.MinZoom, SessionParams.MaxZoom, c.zoom.signal, v => c.zoom.set(v)).amend(title := "How much time the falling notes show at once. More zoom shows less time and bigger notes.")
        ),
        label(
          title := "The look of the sparkles and glow when a note is hit. Plain turns the effects off.",
          "Effects ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                c.theme.set(EffectTheme.parse(Some(v), c.reducedMotion))
              }
            },
            EffectTheme.values.toSeq.map(t => option(value := t.toString, t.toString)),
            value <-- c.theme.signal.map(_.toString)
          )
        ),
        label(
          title := "How strong the effects are.",
          "Strength ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                c.intensity.set(EffectIntensity.parse(Some(v)))
              }
            },
            EffectIntensity.values.toSeq.map(i => option(value := i.toString, i.toString)),
            value <-- c.intensity.signal.map(_.toString)
          )
        ),
        caption("Zoom sets how much time you see; effects are the glow on hits.")
      )
    )

  /** What you hear and play: Piano sound, the MIDI device and its status, the piano credit. Mute stays on the bar. */
  def soundGroup(c: Ctx, sound: SoundControls.Model, midi: MidiInput): HtmlElement =
    rows(
      row(SoundControls.pianoBox(sound), caption("Off gives a plain synth sound, to tell if an oddity comes from the samples.")),
      row(
        MidiControls.picker(midi),
        MidiControls.statusText(midi, keyboardFallback = false),
        MidiControls.tryAgain(midi)
      ),
      row(
        label(
          title := "Where the song's own sound goes. MIDI sends it to your piano, so you hear it in headphones plugged into the piano. It needs the piano to accept MIDI over USB. With the piano's local control on, it may sound twice, but only for notes you play yourself. Mute silences the choice.",
          "Sound output ",
          select(
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                c.output.set(SoundOutput.parse(Some(v)))
              }
            },
            SoundOutput.values.toSeq.map(o => option(value := o.param, o.label)),
            value <-- c.output.signal.map(_.param)
          )
        ),
        MidiControls.outputPicker(c.midiOut)
      ),
      row(SoundControls.credit.amend(cls := "credit"))
    )

  /** From and to as bar.beat, with the times they fall at; a form so that Enter applies them. Then the jump to a position. */
  def loopGroup(c: Ctx): HtmlElement = {
    def field(text: Signal[String], tip: String): Input =
      input(tpe := "text", size := 5, maxLength := 7, title := tip, value <-- text)
    val fromTip = "The bar and beat where the loop starts, like 1.1. Press Enter or Set to apply."
    val toTip = "The bar and beat where the loop ends. Press Enter or Set to apply."
    val from = field(c.loop.signal.map(r => Bars.format(r.start, c.song)), fromTip)
    val to = field(c.loop.signal.map(r => Bars.format(r.end, c.song)), toTip)
    def commit(): Unit =
      (Bars.parse(from.ref.value, c.song), Bars.parse(to.ref.value, c.song)) match {
        case (Some(a), Some(b)) =>
          val r = LoopRange.clamp(math.min(a, b), math.max(a, b), c.song)
          if (r != c.loop.now()) c.applyLoop(r) else c.loop.set(r)
        case _ => c.loop.set(c.loop.now()) // not a position: put the previous text back
      }
    def time(tick: LoopRange => Int): HtmlElement =
      span(cls := "cap", title := "The time in the song where this loop edge is, at the current tempo.", child.text <-- c.loop.signal.combineWith(c.speed.signal).map((r, s) => Bars.formatTime(tick(r).toDouble, c.song, s)))
    def nudge(end: String, by: Int => Unit): HtmlElement =
      group(
        button(tpe := "button", "-1 bar", title := s"Move the loop $end one bar earlier.", onClick --> { _ => by(-1) }),
        button(tpe := "button", "+1 bar", title := s"Move the loop $end one bar later.", onClick --> { _ => by(1) })
      )
    val target = input(tpe := "text", size := 5, maxLength := 7, title := "Type a bar and beat like 12.3 and press Go to jump there.")
    rows(
      form(
        cls := "row",
        onSubmit.preventDefault --> { _ => commit() },
        span(title := fromTip, "from"),
        from.amend(onBlur --> { _ => commit() }),
        nudge("start", bars => c.applyLoop(LoopRange.nudgeStart(c.loop.now(), bars, c.song))),
        time(_.start),
        span(title := toTip, marginLeft := "8px", "to"),
        to.amend(onBlur --> { _ => commit() }),
        nudge("end", bars => c.applyLoop(LoopRange.nudgeEnd(c.loop.now(), bars, c.song))),
        time(_.end),
        // Two text fields only submit on Enter when the form has a submit button.
        button(tpe := "submit", "Set", title := "Apply the two loop fields.")
      ),
      form(
        cls := "row",
        onSubmit.preventDefault --> { _ => Bars.parse(target.ref.value, c.song).foreach(c.goTo) },
        span(title := "Type a bar and beat like 12.3 and press Go to jump there.", "Go to bar.beat"),
        target,
        button(tpe := "submit", "Go", title := "Jump to the bar and beat you typed."),
        caption("Type a bar and beat, like 12.3.", below = false)
      )
    )
  }

  /** Record, the takes list, saving in the folder, Reset to defaults. */
  def toolsGroup(c: Ctx): HtmlElement =
    rows(
      row(
        button(
          tpe := "button",
          title := "Record what you play on the piano. A7, B7 and C8 together start and stop it.",
          child.text <-- c.recording.map(r => if (r) "Stop recording" else "● Record"),
          onClick --> { _ => c.toggleRecording() }
        ),
        c.folder.toList.map { f =>
          button(
            tpe := "button",
            title := "Write this song's settings next to the song in your library folder, so they follow the file.",
            child.text <-- f.writable.map(w => if (w) "Settings saved in the folder" else "Save settings in the folder"),
            disabled <-- f.writable,
            onClick --> { _ => f.enable() }
          )
        }
      ),
      child.maybe <-- c.takes.map(t => Option.when(t.nonEmpty)(takesPanel(c.takes, c.replayNumber, c.recording, c.toggleReplay))),
      row(
        button(
          tpe := "button",
          "Reset to defaults",
          title := "Put every setting back to its default and clear the saved settings for this song.",
          onClick --> { _ => c.resetToDefaults() }
        ),
        caption("Puts every setting back to its default.", below = false)
      )
    )

  /** The toggle for the shortcuts panel; it sits in the status row of the main page. */
  def shortcutsButton(open: Var[Boolean]): HtmlElement =
    button(
      tpe := "button",
      cls := "linkish",
      title := "Show the key combinations on the lowest and highest piano keys that control the app.",
      child.text <-- open.signal.map(o => if (o) "Hide piano shortcuts" else "Piano shortcuts"),
      onClick --> { _ => open.update(!_) }
    )

  /** The panel the button opens, collapsed by default. */
  def shortcutsPanelFor(open: Var[Boolean], available: Boolean): Modifier[HtmlElement] =
    child.maybe <-- open.signal.map(o => Option.when(o)(shortcutsPanel(available)))

  /** The piano gestures with a picture each, and the few keys of the computer keyboard. */
  private def shortcutsPanel(available: Boolean): HtmlElement =
    div(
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
      p(color := "#555", marginBottom := "0", "On the computer: Space plays and pauses, the arrow keys seek a beat (Shift: a bar), Home goes to the loop start, S opens the settings.")
    )

  /** The last recordings, newest first: length, listen, and the file to keep. */
  private def takesPanel(takes: Signal[Vector[TakeEntry]], playing: Signal[Option[Int]], recording: Signal[Boolean], toggle: TakeEntry => Unit): HtmlElement =
    div(
      cls := "takes",
      title := "Your latest recordings. The last 5 are kept until you leave the page.",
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
            title := "Listen to this take, or stop it. Pressing any key also stops it.",
            child.text <-- playing.map(p => if (p.contains(number)) "Stop" else "Play"),
            disabled <-- recording,
            onClick --> { _ => toggle(e) }
          ),
          a(marginLeft := "8px", href := e.url, download := e.name, title := "Save this take as a MIDI file.", "Download")
        )
      },
      span(color := "#666", s"The last ${Take.Kept} stay until you leave the page.")
    )
}
