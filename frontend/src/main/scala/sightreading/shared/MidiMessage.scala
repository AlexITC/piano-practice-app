package sightreading.shared

/** Turns raw Web MIDI bytes into note events. Pure, so it is tested on the JVM. */
object MidiMessage {

  private val NoteOff = 0x80
  private val NoteOn = 0x90

  /**
   * Note On with velocity above 0 is `On`; Note Off, or Note On with velocity 0 (many devices release
   * that way), is `Off`. Any channel. Everything else (control change, pitch bend, clock, sysex,
   * aftertouch) and anything truncated or malformed is ignored.
   */
  def parse(data: Seq[Int]): Option[PitchEvent] =
    data match {
      case Seq(status, note, velocity, _*) if isData(note) && isData(velocity) && isStatus(status) =>
        (status & 0xf0) match {
          case NoteOn if velocity > 0 => Some(PitchEvent.On(note))
          case NoteOn | NoteOff       => Some(PitchEvent.Off(note))
          case _                      => None
        }
      case _ => None
    }

  private def isStatus(b: Int): Boolean = b >= 0x80 && b <= 0xff
  private def isData(b: Int): Boolean = b >= 0 && b <= 0x7f
}
