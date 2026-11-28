package sightreading.shared

/** Notation spelling for the renderer. Natural notes only (C major) for now. */
object Spelling {

  private val letters = Map(0 -> "c", 2 -> "d", 4 -> "e", 5 -> "f", 7 -> "g", 9 -> "a", 11 -> "b")

  /** VexFlow key for a MIDI pitch, e.g. 60 -> "c/4". */
  def key(midi: Int): String = {
    require(midi >= 0 && midi <= 127, s"not a MIDI pitch: $midi")
    val letter = letters.getOrElse(midi % 12, throw new IllegalArgumentException(s"not a natural note: $midi"))
    s"$letter/${midi / 12 - 1}"
  }
}
