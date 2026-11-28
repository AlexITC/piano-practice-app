package sightreading.shared

object Pitch {

  /** Equal temperament, A4 (MIDI 69) = 440 Hz. */
  def frequency(midi: Int): Double = 440.0 * math.pow(2.0, (midi - 69) / 12.0)
}
