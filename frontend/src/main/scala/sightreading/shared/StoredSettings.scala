package sightreading.shared

/** Keys and pure parsing/encoding of the values kept in browser storage. Anything invalid falls back to a default. */
object StoredSettings {

  val HandKey: String = "sightreading.hand"
  val LanguageKey: String = "sightreading.language"
  val MutedKey: String = "sightreading.muted"
  val PianoSamplesKey: String = "sightreading.piano-samples"
  val RecordSingleKey: String = "sightreading.record.single"
  val RecordBothKey: String = "sightreading.record.both"

  /** Only a non-negative integer that fits an Int (digits only); anything else is 0. */
  def parseRecord(raw: Option[String]): Int = raw match {
    case Some(t) if t.nonEmpty && t.length <= 10 && t.forall(c => c >= '0' && c <= '9') =>
      t.toLongOption.filter(_ <= Int.MaxValue.toLong).map(_.toInt).getOrElse(0)
    case _ => 0
  }

  def encodeRecord(n: Int): String = math.max(n, 0).toString

  /** Exact `Left`, `Right` or `Both`; anything else (missing, empty, other case, garbage) is `Right`. */
  def parseHand(raw: Option[String]): Hand = raw match {
    case Some("Left") => Hand.Left
    case Some("Right") => Hand.Right
    case Some("Both") => Hand.Both
    case _ => Hand.Right
  }

  def encodeHand(hand: Hand): String = hand match {
    case Hand.Left => "Left"
    case Hand.Right => "Right"
    case Hand.Both => "Both"
  }

  /** Exact `English` or `Spanish`; anything else is `English`. */
  def parseLanguage(raw: Option[String]): NoteLanguage = raw match {
    case Some("Spanish") => NoteLanguage.Spanish
    case _ => NoteLanguage.English
  }

  def encodeLanguage(language: NoteLanguage): String = language match {
    case NoteLanguage.English => "English"
    case NoteLanguage.Spanish => "Spanish"
  }

  /** True only for the exact text `true`. */
  def parseMuted(raw: Option[String]): Boolean = raw.contains("true")

  def encodeMuted(muted: Boolean): String = if (muted) "true" else "false"

  /** The recorded piano sound is on unless the stored text is exactly `false`. */
  def parsePianoSamples(raw: Option[String]): Boolean = !raw.contains("false")

  def encodePianoSamples(on: Boolean): String = if (on) "true" else "false"
}
