package sightreading.shared

/** Where the app's own playback (a song playing itself, a take heard again) goes. Notes the learner plays never go to MIDI. */
enum SoundOutput(val param: String, val label: String) {
  case Speakers extends SoundOutput("speakers", "Speakers")
  case Midi extends SoundOutput("midi", "MIDI (piano only)")
  case Both extends SoundOutput("both", "Both")
  case Silent extends SoundOutput("none", "None")

  def speakers: Boolean = this == Speakers || this == Both
  def midi: Boolean = this == Midi || this == Both
}

object SoundOutput {

  /** The URL text of a mode; anything unknown or missing is the default, [[Speakers]]. */
  def parse(raw: Option[String]): SoundOutput = values.find(v => raw.contains(v.param)).getOrElse(Speakers)
}

/** Raw MIDI messages for the app's playback (channel 1) and the choice of output port. Pure. */
object MidiOut {

  private val SustainController = 64
  private val AllNotesOffController = 123

  def noteOn(pitch: Int, velocity: Int): Vector[Int] = Vector(0x90, pitch & 0x7f, math.min(math.max(velocity, 1), 127))
  def noteOff(pitch: Int): Vector[Int] = Vector(0x80, pitch & 0x7f, 0)
  def sustain(down: Boolean): Vector[Int] = Vector(0xb0, SustainController, if (down) 127 else 0)
  def allNotesOff: Vector[Int] = Vector(0xb0, AllNotesOffController, 0)

  /**
   * The output to send to: the one the learner picked while it is still there, else the one named like the input
   * device being played (a piano shows up as an input and an output with the same name), else the first.
   */
  def choose(inputName: Option[String], outputs: List[MidiDevice], preferred: Option[String]): Option[String] = {
    def same(a: String, b: String): Boolean = a.trim.equalsIgnoreCase(b.trim)
    preferred
      .filter(id => outputs.exists(_.id == id))
      .orElse(inputName.flatMap(n => outputs.find(o => same(o.name, n))).map(_.id))
      .orElse(outputs.headOption.map(_.id))
  }
}
