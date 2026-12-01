package sightreading.shared

/**
 * Which recorded piano note stands in for each key. The recordings are one every three semitones from A0 to C8; a
 * key between two of them plays the nearest one, sped up or slowed down. Pure.
 */
object SampleMap {

  val Lowest = 21
  val Highest = 108
  private val Step = 3

  /** The pitches that have a recording. */
  val roots: Vector[Int] = Vector.range(Lowest, Highest + 1, Step)

  /** The recorded pitch nearest to `pitch`. */
  def rootFor(pitch: Int): Int = {
    val offset = math.min(math.max(pitch, Lowest), Highest) - Lowest
    Lowest + (offset + 1) / Step * Step
  }

  /** The file name of a recording, as in "Ds4.mp3" (D#4). */
  def fileName(root: Int): String = {
    val name = (root % 12) match {
      case 0 => "C"
      case 3 => "Ds"
      case 6 => "Fs"
      case _ => "A"
    }
    s"$name${root / 12 - 1}.mp3"
  }

  /** How much faster than the recording `pitch` must play. */
  def rate(pitch: Int, root: Int): Double = math.pow(2.0, (pitch - root) / 12.0)
}

/** How a key's strength shapes its sound. Pure. */
object Velocity {

  /** What a key struck without a recorded strength gets. */
  val Default = 90

  /** Loudness from 0.1 to 1: soft keys are much quieter, not just a little. */
  def gain(velocity: Int): Double = 0.1 + 0.9 * math.pow(strength(velocity), 1.6)

  /** A soft key is also duller: the low-pass cutoff rises with the strength. */
  def cutoffHz(velocity: Int): Double = 1500.0 + 14000.0 * strength(velocity) * strength(velocity)

  private def strength(velocity: Int): Double = math.min(math.max(velocity, 1), 127) / 127.0
}
