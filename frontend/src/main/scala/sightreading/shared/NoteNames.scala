package sightreading.shared

enum NoteLanguage {
  case English, Spanish
}

/** Display names for MIDI pitches. Spanish is fixed-do (Do is always C); sharps are written with `#`. */
object NoteNames {

  private val english = Vector("C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B")
  private val spanish = Vector("Do", "Do#", "Re", "Re#", "Mi", "Fa", "Fa#", "Sol", "Sol#", "La", "La#", "Si")

  /** e.g. 60 -> "C4" or "Do4", 61 -> "C#4" or "Do#4". */
  def name(pitch: Int, language: NoteLanguage): String = {
    val letters = language match {
      case NoteLanguage.English => english
      case NoteLanguage.Spanish => spanish
    }
    s"${letters(Math.floorMod(pitch, 12))}${Math.floorDiv(pitch, 12) - 1}"
  }
}
