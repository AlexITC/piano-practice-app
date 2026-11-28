package sightreading.frontend.input

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.shared.{KeyboardLayout, PitchEvent, PitchRange, PressedKeys}

/**
 * The on-screen keyboard as a [[NoteInput]]: clicks and mapped computer keys become note events.
 * Held-key bookkeeping is the pure [[PressedKeys]]; this class only wires it to the DOM.
 * Attach [[bindings]] to an element so the global listeners live as long as it is mounted.
 */
final class VirtualKeyboard(val range: Signal[PitchRange]) extends NoteInput {

  // All pointers (mouse, touch, pen) share this one source on purpose: one note at a time per the story.
  private val MouseSource = "mouse"

  private val pressed = Var(PressedKeys())
  private val bus = new EventBus[NoteEvent]
  private var codes: Map[String, Int] = Map.empty

  def events: EventStream[NoteEvent] = bus.events

  /** Pitches currently held, for highlighting. */
  val pitches: Signal[Set[Int]] = pressed.signal.map(_.pitches)

  /** Every drawn key (white and black), ascending: always the full keyboard, whatever the active hand. */
  val keys: Vector[KeyboardLayout.Key] = KeyboardLayout.keys(KeyboardLayout.FullRange)

  /** Pitch -> computer key code, for the labels (black keys included). */
  val labels: Signal[Map[Int, String]] =
    range.map(r => KeyboardLayout.assign(r).map { case (code, pitch) => pitch -> code })

  private def run(transition: (PressedKeys, List[PitchEvent])): Unit = {
    val (next, out) = transition
    pressed.set(next)
    out.foreach {
      case PitchEvent.On(p)  => bus.emit(NoteEvent.On(p))
      case PitchEvent.Off(p) => bus.emit(NoteEvent.Off(p))
    }
  }

  def mouseDown(pitch: Int): Unit = run(pressed.now().down(MouseSource, pitch))
  def mouseUp(): Unit = run(pressed.now().up(MouseSource))
  def releaseAll(): Unit = run(pressed.now().releaseAll)

  private def ignoredTarget(ev: dom.KeyboardEvent): Boolean =
    ev.target match {
      case el: dom.Element => Set("SELECT", "INPUT", "TEXTAREA")(el.tagName.toUpperCase)
      case _               => false
    }

  private def onKeyDown(ev: dom.KeyboardEvent): Unit =
    if (!(ev.ctrlKey || ev.metaKey || ev.altKey || ev.shiftKey || ev.isComposing || ignoredTarget(ev))) {
      codes.get(ev.code).foreach { pitch =>
        ev.preventDefault()
        if (!ev.repeat) run(pressed.now().down(ev.code, pitch))
      }
    }

  private def onKeyUp(ev: dom.KeyboardEvent): Unit = run(pressed.now().up(ev.code))

  /** Global listeners and cleanup; attach to the keyboard's root element. */
  val bindings: Modifier[HtmlElement] = Seq(
    range.distinct --> Observer[PitchRange] { r =>
      codes = KeyboardLayout.assign(r)
      releaseAll()
    },
    documentEvents(_.onKeyDown) --> Observer[dom.KeyboardEvent](onKeyDown),
    documentEvents(_.onKeyUp) --> Observer[dom.KeyboardEvent](onKeyUp),
    documentEvents(_.onPointerUp) --> Observer[dom.PointerEvent](_ => mouseUp()),
    documentEvents(_.onPointerCancel) --> Observer[dom.PointerEvent](_ => mouseUp()),
    windowEvents(_.onBlur) --> Observer[dom.Event](_ => releaseAll()),
    documentEvents(_.onVisibilityChange) --> Observer[dom.Event] { _ =>
      if (dom.document.visibilityState == "hidden") releaseAll()
    },
    onUnmountCallback(_ => releaseAll())
  )
}
