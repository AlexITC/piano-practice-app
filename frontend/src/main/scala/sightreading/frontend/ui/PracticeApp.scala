package sightreading.frontend.ui

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.scalajs.js.typedarray.Int8Array
import scala.util.{Failure, Success}

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.audio.Synth
import sightreading.frontend.input.{MidiInput, NoteEvent}
import sightreading.shared.{InputMode, MidiFile, Practice, PracticeOutcome, Song}

/** Practice from a MIDI file: falling notes that wait for the right keys, played on a real piano over Web MIDI. */
object PracticeApp {

  private val WrongFlashMs = 600.0
  private val LeadBeats = 3
  private val MaxFrameMs = 100.0

  def apply(): HtmlElement = {
    val song = Var(Option.empty[Song])
    val error = Var(Option.empty[String])
    val midi = new MidiInput
    val synth = new Synth
    List("pointerdown", "keydown", "touchstart", "click").foreach { name =>
      dom.window.addEventListener(name, (_: dom.Event) => synth.start(), true)
    }
    div(
      cls := "layout",
      h1("Practice from a MIDI file"),
      child <-- song.signal.map {
        case None    => picker(song, error)
        case Some(s) => session(s, midi, synth)
      },
      child.maybe <-- error.signal.map(_.map(m => p(role := "alert", color := "#d93025", m)))
    )
  }

  private def picker(song: Var[Option[Song]], error: Var[Option[String]]): HtmlElement =
    div(
      p("Choose a MIDI file from your computer. To practise another one, reload the page."),
      input(
        tpe := "file",
        accept := ".mid,.midi,audio/midi",
        inContext { el =>
          onChange --> { _ =>
            Option(el.ref.files.item(0)).foreach { file =>
              if (file.size > MidiFile.MaxBytes) error.set(Some(s"File is too large (limit ${MidiFile.MaxBytes / 1000} KB)"))
              else
                file.arrayBuffer().toFuture.onComplete {
                  case Success(buf) =>
                    MidiFile.parse(new Int8Array(buf).toArray) match {
                      case Right(s) => error.set(None); song.set(Some(s))
                      case Left(e)  => error.set(Some(e))
                    }
                  case Failure(_) => error.set(Some("Couldn't read that file"))
                }
            }
          }
        }
      )
    )

  private def session(song: Song, midi: MidiInput, synth: Synth): HtmlElement = {
    val selected = Var(Set(song.tracks.head.index))
    val bpm = Var(song.bpm)
    val progress = Var((0, 0))
    var practice = Practice.start(Vector.empty, song.ppq, 0)
    var held = Set.empty[Int]
    var wrong = Map.empty[Int, Double]
    var clock = 0.0

    def restart(): Unit = {
      val notes = song.tracks.filter(t => selected.now().contains(t.index)).flatMap(_.notes)
      val chords = Practice.chords(notes, song.ppq)
      practice = Practice.start(chords, song.ppq, LeadBeats.toDouble * song.ppq)
      progress.set((0, chords.size))
    }
    restart()

    def onNote(ev: NoteEvent): Unit = ev match {
      case NoteEvent.On(pitch) =>
        held += pitch
        synth.noteOn(pitch, InputMode.Midi)
        val (next, outcome) = practice.press(pitch)
        practice = next
        outcome match {
          case PracticeOutcome.Wrong     => wrong += pitch -> (clock + WrongFlashMs)
          case PracticeOutcome.ChordDone => progress.set((practice.index, practice.chords.size))
          case _                         => ()
        }
      case NoteEvent.Off(pitch) =>
        held -= pitch
        synth.noteOff(pitch)
    }

    val canvas = canvasTag(
      display.block,
      width := "100%",
      height := s"${PracticeCanvas.TotalHeight}px"
    )
    var running = true
    var last = 0.0

    lazy val loop: js.Function1[Double, Unit] = frame(_)
    def frame(now: Double): Unit =
      if (running) {
        val dt = math.min(if (last == 0.0) 0.0 else now - last, MaxFrameMs)
        last = now
        clock = now
        practice = practice.advance(dt * bpm.now() * song.ppq / 60000.0)
        wrong = wrong.filter(_._2 > clock)
        val cssWidth = canvas.ref.clientWidth
        val dpr = dom.window.devicePixelRatio
        val pxW = math.round(cssWidth * dpr).toInt
        val pxH = math.round(PracticeCanvas.TotalHeight * dpr).toInt
        if (canvas.ref.width != pxW || canvas.ref.height != pxH) {
          canvas.ref.width = pxW
          canvas.ref.height = pxH
        }
        val ctx = canvas.ref.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
        ctx.setTransform(dpr, 0, 0, dpr, 0, 0)
        val waiting = practice.current.filter(c => practice.position >= c.tick).fold(Set.empty[Int])(_.pitches -- practice.hits)
        PracticeCanvas.draw(ctx, cssWidth, PracticeCanvas.Frame(song, selected.now(), practice.position, held, wrong.keySet, waiting))
        val _ = dom.window.requestAnimationFrame(loop)
      }

    div(
      midi.events --> Observer[NoteEvent](onNote),
      onMountCallback(_ => { val _ = dom.window.requestAnimationFrame(loop) }),
      onUnmountCallback(_ => running = false),
      trackPicker(song, selected, restart),
      div(
        marginTop := "12px",
        label(
          "Tempo: ",
          input(
            tpe := "range",
            minAttr := "20",
            maxAttr := "200",
            value <-- bpm.signal.map(_.toString),
            inContext { el =>
              onInput --> { _ => el.ref.value.toIntOption.foreach(bpm.set) }
            }
          ),
          " ",
          child.text <-- bpm.signal.map(b => s"$b bpm")
        ),
        button(
          tpe := "button",
          marginLeft := "16px",
          "Restart",
          onClick --> { _ => restart() }
        ),
        span(
          marginLeft := "16px",
          role := "status",
          child.text <-- progress.signal.map((done, total) => if (total > 0 && done >= total) "Finished" else s"Chord $done / $total")
        )
      ),
      SoundControls(synth),
      MidiControls(midi, keyboardFallback = false),
      canvas
    )
  }

  private def trackPicker(song: Song, selected: Var[Set[Int]], restart: () => Unit): HtmlElement =
    div(
      song.tracks.map { t =>
        label(
          marginRight := "16px",
          input(
            tpe := "checkbox",
            checked <-- selected.signal.map(_.contains(t.index)),
            inContext { el =>
              onChange.mapToChecked --> { on =>
                val next = if (on) selected.now() + t.index else selected.now() - t.index
                // At least one track stays on, otherwise there is nothing to practise.
                if (next.nonEmpty) { selected.set(next); restart() } else el.ref.checked = true
              }
            }
          ),
          span(
            display.inlineBlock,
            width := "12px",
            height := "12px",
            margin := "0 4px 0 6px",
            backgroundColor := PracticeCanvas.color(t.index)
          ),
          s"${t.name} (${t.notes.size} notes)"
        )
      }
    )
}
