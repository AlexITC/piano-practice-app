package sightreading.frontend.input

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.{Failure, Success}

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.shared.{MidiDevice, MidiMessage, MidiStatus, Played, PitchEvent}

/**
 * A real piano as a [[NoteInput]], over Web MIDI. Access is requested by [[connect]] (called on mount), the
 * device list follows plug and unplug, and one device at a time is listened to. Byte parsing is the
 * pure [[MidiMessage]]. Attach [[bindings]] to an element so cleanup runs when it unmounts.
 */
final class MidiInput extends NoteInput {

  private val bus = new EventBus[NoteEvent]
  private val playedBus = new EventBus[Played]
  private val statusVar = Var[MidiStatus](if (WebMidi.isSupported) MidiStatus.Idle else MidiStatus.Unsupported)
  private val devicesVar = Var(List.empty[MidiDevice])
  private val selectedVar = Var(Option.empty[String])

  private var access: Option[WebMidi.MIDIAccess] = None
  private var listening: Option[WebMidi.MIDIInputPort] = None
  private val heldVar = Var(Set.empty[Int])
  // The device the learner wants: their pick, or the one auto-selected. It comes back after a replug, and
  // the first device is only auto-selected when nothing was ever wanted.
  private var preferred = Option.empty[String]
  private var userChoseNone = false
  private var disposed = false

  // Told after the device list or the chosen device changed, so [[MidiOutput]] can follow.
  private[input] var onChange: () => Unit = () => ()

  private[input] def midiAccess: Option[WebMidi.MIDIAccess] = access

  /** The name of the device being listened to. */
  private[input] def selectedName: Option[String] =
    selectedVar.now().flatMap(id => devicesVar.now().find(_.id == id)).map(_.name)

  def events: EventStream[NoteEvent] = bus.events

  /** What the player does, with key velocity and the sustain pedal, for recording. */
  def played: EventStream[Played] = playedBus.events

  val status: Signal[MidiStatus] = statusVar.signal
  val devices: Signal[List[MidiDevice]] = devicesVar.signal
  val selected: Signal[Option[String]] = selectedVar.signal

  /** Pitches currently held on the device, for lighting the keys. */
  val pitches: Signal[Set[Int]] = heldVar.signal

  /**
   * Ask the browser for MIDI access. Idempotent while granted or pending; after a denial or failure it asks again.
   * `retry` asks again even while pending, for a prompt the browser never showed or the learner dismissed.
   */
  def connect(retry: Boolean = false): Unit =
    if (access.isEmpty && (retry || statusVar.now() != MidiStatus.Requesting)) {
      WebMidi.request() match {
        case None => statusVar.set(MidiStatus.Unsupported)
        case Some(promise) =>
          statusVar.set(MidiStatus.Requesting)
          promise.toFuture.onComplete {
            case _ if disposed => ()
            case Success(_) if access.isDefined => () // an earlier request got there first
            case Success(granted) =>
              access = Some(granted)
              WebMidi.onStateChange(granted, Some(() => refresh()))
              refresh()
            case Failure(err) =>
              val name = err match {
                case e: js.JavaScriptException =>
                  Option(e.exception)
                    .collect { case o: js.Object => o.asInstanceOf[js.Dynamic].name }
                    .filter(n => js.typeOf(n) == "string")
                    .map(_.asInstanceOf[String].take(40))
                    .getOrElse("Error")
                case _ => "Error"
              }
              dom.console.warn(s"Web MIDI request failed: $name")
              statusVar.set(
                if (Set("SecurityError", "NotAllowedError")(name)) MidiStatus.Denied else MidiStatus.Failed(name)
              )
          }
      }
    }

  /** Listen to this device (or none). Releases anything still held from the previous one. */
  def select(id: Option[String]): Unit = {
    userChoseNone = id.isEmpty
    preferred = id
    listen(id)
  }

  private def listen(id: Option[String]): Unit = {
    listening.foreach(WebMidi.onMessage(_, None))
    listening = None
    releaseAll()
    selectedVar.set(None)
    for (a <- access; wanted <- id; port <- WebMidi.inputs(a).find(_.id == wanted)) {
      WebMidi.onMessage(port, Some(onMessage))
      listening = Some(port)
      selectedVar.set(Some(wanted))
    }
    onChange()
  }

  /** Rebuild the device list from the browser's, keeping the chosen device while it is still there. */
  private def refresh(): Unit =
    for (a <- access) {
      val ports = WebMidi.inputs(a)
      devicesVar.set(ports.map(p => MidiDevice(p.id, Option(p.name).filter(_.nonEmpty).getOrElse(p.id).take(60))))
      statusVar.set(if (ports.isEmpty) MidiStatus.NoDevices else MidiStatus.Ready)
      val keep = listening.map(_.id).filter(id => ports.exists(_.id == id))
      // Keep the device while it is there; bring back the preferred one on replug; otherwise take the first
      // device, but only when nothing was ever wanted and the learner didn't opt out. A lone device is always
      // used: the picker is hidden for one device, so the learner could not pick it themselves.
      val next = keep
        .orElse(preferred.filter(id => ports.exists(_.id == id)))
        .orElse(
          if ((preferred.isEmpty && !userChoseNone && ports.nonEmpty) || ports.size == 1) ports.headOption.map(_.id)
          else None
        )
      if (next.isDefined && preferred.isEmpty) preferred = next
      if (next != listening.map(_.id)) listen(next)
      onChange()
    }

  private def onMessage(ev: WebMidi.MIDIMessageEvent): Unit = {
    // parse only looks at the first three bytes; don't copy a whole sysex dump.
    val bytes = (0 until math.min(ev.data.length, 3)).map(i => ev.data(i).toInt)
    MidiMessage.played(bytes).foreach(playedBus.emit)
    MidiMessage.parse(bytes).foreach {
      case PitchEvent.On(p) =>
        heldVar.update(_ + p)
        bus.emit(NoteEvent.On(p))
      case PitchEvent.Off(p) =>
        heldVar.update(_ - p)
        bus.emit(NoteEvent.Off(p))
    }
  }

  private def releaseAll(): Unit = {
    val released = heldVar.now()
    heldVar.set(Set.empty)
    released.foreach(p => bus.emit(NoteEvent.Off(p)))
  }

  /** Cleanup; attach to the controls' root element. */
  val bindings: Modifier[HtmlElement] = Seq(
    windowEvents(_.onBlur) --> Observer[dom.Event](_ => releaseAll()),
    onUnmountCallback { _ =>
      disposed = true
      listening.foreach(WebMidi.onMessage(_, None))
      access.foreach(WebMidi.onStateChange(_, None))
      releaseAll()
    }
  )
}
