package sightreading.shared

/** Everything a player does that a recording keeps: a key going down (with its velocity) or up, and the sustain pedal. */
enum Played {
  case NoteOn(pitch: Int, velocity: Int)
  case NoteOff(pitch: Int)
  case Pedal(down: Boolean)
}

/** Turns raw Web MIDI bytes into note events. Pure, so it is tested on the JVM. */
object MidiMessage {

  private val NoteOff = 0x80
  private val NoteOn = 0x90
  private val ControlChange = 0xb0
  private val SustainController = 64
  private val PedalDownFrom = 64

  /**
   * Note On with velocity above 0 is `On`; Note Off, or Note On with velocity 0 (many devices release
   * that way), is `Off`. Any channel. Everything else (control change, pitch bend, clock, sysex,
   * aftertouch) and anything truncated or malformed is ignored.
   */
  def parse(data: Seq[Int]): Option[PitchEvent] =
    played(data).collect {
      case Played.NoteOn(pitch, _) => PitchEvent.On(pitch)
      case Played.NoteOff(pitch)   => PitchEvent.Off(pitch)
    }

  /** Like [[parse]], but keeps the velocity and also reads the sustain pedal (controller 64, down from 64). */
  def played(data: Seq[Int]): Option[Played] =
    data match {
      case Seq(status, first, second, _*) if isData(first) && isData(second) && isStatus(status) =>
        (status & 0xf0) match {
          case NoteOn if second > 0                                      => Some(Played.NoteOn(first, second))
          case NoteOn | NoteOff                                          => Some(Played.NoteOff(first))
          case ControlChange if first == SustainController               => Some(Played.Pedal(second >= PedalDownFrom))
          case _                                                         => None
        }
      case _ => None
    }

  private def isStatus(b: Int): Boolean = b >= 0x80 && b <= 0xff
  private def isData(b: Int): Boolean = b >= 0 && b <= 0x7f
}
