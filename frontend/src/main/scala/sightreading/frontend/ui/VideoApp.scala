package sightreading.frontend.ui

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.Failure

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.input.{MidiInput, NoteEvent}
import sightreading.shared.{ControlKeys, Gesture, VideoLoop}

/**
 * A video from a file, with a loop and the piano's lowest keys as the remote control (the same gestures as the
 * practice page). The video waits at the start of the loop until a key is played, since there is no song to wait for.
 */
object VideoApp {

  private val NoticeMs = 4000.0
  private val TickMs = 30
  private val Speeds = List(0.5, 0.75, 1.0)
  // Seconds before the loop end at which the video turns back, so a frame of the next part is not shown.
  private val EndMargin = 0.03
  private val SeekSeconds = 5.0
  private val Gestures = Gesture.values.toSeq.filter(_ != Gesture.Record)

  def apply(): HtmlElement = {
    val midi = new MidiInput
    val fileName = Var("")
    val failed = Var(false)
    val duration = Var(0.0)
    val loop = Var(VideoLoop(0.0, 0.0))
    val waitForKey = Var(true)
    val waiting = Var(false)
    val notice = Var("")
    val shortcutsOpen = Var(false)
    var noticeUntil = 0.0
    var detector = ControlKeys.Detector()
    var objectUrl = Option.empty[String]
    var ticker = Option.empty[Int]

    val player = videoTag(
      display.block,
      width := "100%",
      maxHeight := "70vh",
      backgroundColor := "#000",
      onError.mapTo(true) --> failed.writer
    )
    val media = player.ref

    def say(text: String): Unit = {
      notice.set(text)
      noticeUntil = dom.window.performance.now() + NoticeMs
    }

    def play(): Unit = {
      waiting.set(false)
      media.play().toOption.foreach(_.toFuture.onComplete {
        case Failure(_) if !media.ended => say("The browser blocked the start: click the page once, then play again")
        case _                          => ()
      })
    }
    def pause(): Unit = media.pause()
    def toStart(): Unit = {
      media.currentTime = loop.now().start
      if (waitForKey.now()) {
        pause()
        waiting.set(true)
      } else play()
    }
    def applyLoop(r: VideoLoop): Unit = {
      loop.set(r)
      toStart()
    }
    def moveLoop(next: Option[VideoLoop], none: String): Unit = next match {
      case Some(r) => applyLoop(r); say(s"Loop: ${VideoLoop.describe(r)}")
      case None    => say(none)
    }
    def toggle(): Unit = if (media.paused || media.ended) play() else pause()

    def load(file: dom.File): Unit = {
      objectUrl.foreach(dom.URL.revokeObjectURL)
      val url = dom.URL.createObjectURL(file)
      objectUrl = Some(url)
      fileName.set(file.name)
      failed.set(false)
      duration.set(0.0)
      media.src = url
    }

    val bar: LoopBar = new LoopBar(() => duration.now(), () => loop.now(), applyLoop, t => media.currentTime = t)

    def onGesture(g: Gesture): Unit = {
      val d = duration.now()
      g match {
        case Gesture.Restart  => toStart(); say("Loop restarted")
        case Gesture.Previous => moveLoop(VideoLoop.neighbour(loop.now(), -1, d), "No earlier section")
        case Gesture.Next     => moveLoop(VideoLoop.neighbour(loop.now(), 1, d), "No later section")
        case Gesture.Half     => moveLoop(VideoLoop.half(loop.now(), d), "The loop is already as short as it gets")
        case Gesture.Double   => moveLoop(VideoLoop.doubled(loop.now(), d), "The loop already covers all it can")
        case Gesture.Record   => ()
      }
    }

    def onNote(ev: NoteEvent): Unit = ev match {
      case NoteEvent.On(pitch) if ControlKeys.Zone(pitch) => detector = detector.down(pitch, dom.window.performance.now())
      case NoteEvent.On(_)                                => if (waiting.now() && duration.now() > 0) play()
      case NoteEvent.Off(pitch)                           => detector = detector.up(pitch, dom.window.performance.now())
    }

    def tick(): Unit = {
      val now = dom.window.performance.now()
      if (duration.now() > 0) {
        val (next, fired) = detector.poll(now)
        detector = next
        fired.foreach(onGesture)
        val r = loop.now()
        if ((!media.paused || media.ended) && media.currentTime >= r.end - EndMargin) toStart()
        bar.draw(media.currentTime)
      }
      if (notice.now().nonEmpty && now > noticeUntil) notice.set("")
    }

    val status: Signal[String] = Signal.combine(fileName.signal, failed.signal, duration.signal, waiting.signal, notice.signal).map {
      case (_, true, _, _, _)         => "This browser cannot play this file (its format or codec is not supported)."
      case ("", _, _, _, _)           => "Choose a video file."
      case (_, _, _, _, n) if n.nonEmpty => n
      case (_, _, _, true, _)         => "Press any key on the piano (or Space) to start."
      case _                          => ""
    }

    // Typing in a field or list keeps the keys; a focused button or checkbox does not, so Space still plays and pauses.
    def editing(e: dom.Event): Boolean = e.target match {
      case i: dom.html.Input => i.`type` == "text"
      case t: dom.Element    => t.tagName == "SELECT" || t.tagName == "TEXTAREA"
      case _                 => false
    }
    def dropFocus(e: dom.Event): Unit = e.target match {
      case b: dom.html.Button                          => b.blur()
      case i: dom.html.Input if i.`type` == "checkbox" => i.blur()
      case _                                           => ()
    }
    val fromText = Var("")
    val toText = Var("")
    val gotoText = Var("")
    def applyFields(): Unit = {
      val d = duration.now()
      (VideoLoop.parse(fromText.now()), VideoLoop.parse(toText.now())) match {
        case (Some(a), Some(b)) if d > 0 && b > a => applyLoop(VideoLoop.clamp(a, b, d)); say(s"Loop: ${VideoLoop.describe(loop.now())}")
        case _                                    => say("Type the loop as seconds or minutes:seconds, with the end after the start")
      }
    }
    def goTo(): Unit = VideoLoop.parse(gotoText.now()) match {
      case Some(t) if duration.now() > 0 => media.currentTime = math.min(t, duration.now()); gotoText.set("")
      case _                             => say("Type a time as seconds or minutes:seconds")
    }
    def timeField(text: Var[String], name: String) = input(
      tpe := "text",
      width := "5em",
      aria.label := name,
      controlled(value <-- text.signal, onInput.mapToValue --> text.writer)
    )
    def onKey(ev: dom.KeyboardEvent): Unit =
      if (duration.now() > 0 && !editing(ev) && !ev.ctrlKey && !ev.metaKey && !ev.altKey) {
        def seek(by: Double): Unit = { ev.preventDefault(); media.currentTime = math.min(math.max(media.currentTime + by, 0.0), duration.now()) }
        ev.key match {
          case " "          => ev.preventDefault(); toggle()
          case "ArrowLeft"  => seek(-SeekSeconds)
          case "ArrowRight" => seek(SeekSeconds)
          case "Home"       => ev.preventDefault(); toStart()
          case _            => ()
        }
      }

    div(
      player.amend(
        onLoadedMetadata --> { _ =>
          duration.set(media.duration)
          loop.set(VideoLoop.full(media.duration))
          media.currentTime = 0
          waiting.set(waitForKey.now())
        }
      ),
      bar.element,
      div(
        marginTop := "8px",
        display.flex,
        flexWrap.wrap,
        alignItems.center,
        styleProp("gap") := "8px 16px",
        label(
          "Video: ",
          input(
            tpe := "file",
            accept := "video/*,.mkv",
            onChange --> { ev =>
              val files = ev.target.asInstanceOf[dom.html.Input].files
              if (files.length > 0) load(files(0))
            }
          )
        ),
        button(tpe := "button", child.text <-- waiting.signal.map(w => if (w) "Start" else "Play / pause"), onClick --> { _ => toggle() }),
        button(
          tpe := "button",
          "Loop starts here",
          title := "Make the current position the start of the loop",
          onClick --> { _ => applyLoop(VideoLoop.clamp(math.min(media.currentTime, loop.now().end - VideoLoop.MinLength), loop.now().end, duration.now())) }
        ),
        button(
          tpe := "button",
          "Loop ends here",
          title := "Make the current position the end of the loop",
          onClick --> { _ =>
            val p = media.currentTime
            loop.set(VideoLoop.clamp(loop.now().start, math.max(p, loop.now().start + VideoLoop.MinLength), duration.now()))
          }
        ),
        button(tpe := "button", "Whole video", onClick --> { _ => applyLoop(VideoLoop.full(duration.now())) }),
        form(
          display.flex,
          alignItems.center,
          styleProp("gap") := "6px",
          "Loop from ",
          timeField(fromText, "Loop start"),
          " to ",
          timeField(toText, "Loop end"),
          button(tpe := "submit", "Apply"),
          onSubmit.preventDefault --> { _ => applyFields() },
          loop.signal --> Observer[VideoLoop] { r => fromText.set(VideoLoop.clock(r.start)); toText.set(VideoLoop.clock(r.end)) }
        ),
        form(
          display.flex,
          alignItems.center,
          styleProp("gap") := "6px",
          "Go to ",
          timeField(gotoText, "Go to time"),
          button(tpe := "submit", "Go"),
          onSubmit.preventDefault --> { _ => goTo() }
        ),
        label(
          "Speed: ",
          select(
            Speeds.map(s => option(value := s.toString, s"${math.round(s * 100)}%")),
            value := "1",
            inContext { el =>
              onChange.mapToValue --> { v =>
                el.ref.blur()
                media.playbackRate = v.toDouble
              }
            }
          )
        ),
        label(
          input(tpe := "checkbox", onChange.mapToChecked --> { m => media.muted = m }),
          " Mute the video",
          title := "Practice along with the piano alone"
        ),
        label(
          input(tpe := "checkbox", checked <-- waitForKey.signal, onChange.mapToChecked --> waitForKey.writer),
          " Wait for a key at the loop start"
        ),
        button(
          tpe := "button",
          child.text <-- shortcutsOpen.signal.map(o => if (o) "Hide piano shortcuts" else "Piano shortcuts"),
          onClick --> { _ => shortcutsOpen.update(!_) }
        )
      ),
      div(marginTop := "8px", minHeight := "1.5em", fontWeight := "bold", role := "status", aria.live := "polite", child.text <-- status),
      child.maybe <-- shortcutsOpen.signal.map(open => Option.when(open)(shortcutsPanel)),
      MidiControls(midi, keyboardFallback = false),
      midi.events --> Observer[NoteEvent](onNote),
      windowEvents(_.onKeyDown) --> Observer[dom.KeyboardEvent](onKey),
      windowEvents(_.onClick) --> Observer[dom.MouseEvent](dropFocus),
      onMountUnmountCallback(
        _ => {
          val id = dom.window.setInterval(() => tick(), TickMs.toDouble)
          ticker = Some(id)
        },
        _ => {
          ticker.foreach(dom.window.clearInterval)
          objectUrl.foreach(dom.URL.revokeObjectURL)
        }
      )
    )
  }

  private def shortcutsPanel: HtmlElement =
    div(
      marginTop := "8px",
      padding := "8px 12px",
      border := "1px solid #bbb",
      borderRadius := "6px",
      p(
        marginTop := "0",
        "Press these keys together on the piano: they are its lowest keys (on an 88-key piano, A0 is the leftmost). ",
        "Hold them for a moment, because the app waits to see which keys you mean. They never sound. Any other key starts the video when it waits at the loop start."
      ),
      div(
        display.flex,
        flexWrap.wrap,
        styleProp("gap") := "16px",
        Gestures.map { g =>
          div(
            width := "160px",
            div(onMountCallback(ctx => ctx.thisNode.ref.innerHTML = ControlKeys.diagram(g))),
            strong(ControlKeys.title(g)),
            div(color := "#555", ControlKeys.describe(g))
          )
        }
      ),
      p(color := "#555", "On the computer: Space plays and pauses, Left and Right seek 5 seconds, the Go to box jumps to a time, the Loop from-to boxes set the loop by typing, Home goes to the loop start. Click the strip to seek, drag on it to choose a loop, drag its green and yellow ends to adjust.")
    )
}
