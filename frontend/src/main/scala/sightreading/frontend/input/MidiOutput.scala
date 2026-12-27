package sightreading.frontend.input

import com.raquo.laminar.api.L.*

import sightreading.shared.{MidiDevice, MidiOut}

/**
 * The piano's Web MIDI output, for the app's own playback. It shares [[MidiInput]]'s access and picks the port
 * with [[MidiOut.choose]]. It remembers what it sent, so [[allOff]] releases exactly those notes.
 */
final class MidiOutput(input: MidiInput) {

  private val devicesVar = Var(List.empty[MidiDevice])
  private val selectedVar = Var(Option.empty[String])
  private var preferred = Option.empty[String]
  private var port = Option.empty[WebMidi.MIDIOutputPort]
  private var held = Set.empty[Int]
  private var pedal = false

  val devices: Signal[List[MidiDevice]] = devicesVar.signal
  val selected: Signal[Option[String]] = selectedVar.signal

  input.onChange = () => refresh()

  /** The learner's pick of output port; None goes back to the automatic choice. */
  def select(id: Option[String]): Unit = {
    preferred = id
    refresh()
  }

  private def refresh(): Unit =
    for (a <- input.midiAccess) {
      val ports = WebMidi.outputs(a)
      val list = ports.map(p => MidiDevice(p.id, Option(p.name).filter(_.nonEmpty).getOrElse(p.id).take(60)))
      devicesVar.set(list)
      val chosen = MidiOut.choose(input.selectedName, list, preferred)
      if (chosen != port.map(_.id)) {
        allOff()
        port = chosen.flatMap(id => ports.find(_.id == id))
        selectedVar.set(chosen)
      }
    }

  private def send(bytes: Vector[Int]): Unit = port.foreach(_.send(scala.scalajs.js.Array(bytes*)))

  def noteOn(pitch: Int, velocity: Int): Unit = if (port.isDefined) {
    held += pitch
    send(MidiOut.noteOn(pitch, velocity))
  }

  def noteOff(pitch: Int): Unit = if (held(pitch)) {
    held -= pitch
    send(MidiOut.noteOff(pitch))
  }

  def sustain(down: Boolean): Unit = if (port.isDefined && pedal != down) {
    pedal = down
    send(MidiOut.sustain(down))
  }

  /** Releases every note and the pedal that were sent, so nothing hangs on the piano. */
  def allOff(): Unit = {
    held.foreach(p => send(MidiOut.noteOff(p)))
    if (pedal) send(MidiOut.sustain(false))
    held = Set.empty
    pedal = false
  }
}
