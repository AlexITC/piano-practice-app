package sightreading.shared

/** Pure layout of the on-screen keyboard and its computer-key mapping. White and black keys. */
object KeyboardLayout {

  /** The drawn keyboard in every hand mode: left hand low end to right hand high end (F2 - G5, 23 white keys). */
  val FullRange: PitchRange = PitchRange(PracticeSettings.DefaultLeftRange.low, PracticeSettings.DefaultRightRange.high)

  /** The pitches the active hand plays; keys outside it (but drawn) are click- and MIDI-only. */
  def range(settings: PracticeSettings): PitchRange = settings.hand match {
    case Hand.Right => settings.rightRange
    case Hand.Left  => settings.leftRange
    case Hand.Both  => PitchRange(settings.leftRange.low, settings.rightRange.high)
  }

  /** Natural pitches in the range, ascending. */
  def whiteKeys(range: PitchRange): Vector[Int] =
    (range.low to range.high).filter(p => NoteGenerator.naturalPitchClasses(p % 12)).toVector

  /** One drawn key: `slot` is the index of the white key at or below it (a white key's own index). */
  final case class Key(pitch: Int, isBlack: Boolean, slot: Int)

  val MiddleC: Int = 60

  /** Black key width and height as a share of a white key's width and of the keyboard's height. */
  val BlackWidthRatio: Double = 0.6
  val BlackHeightRatio: Double = 0.62

  private val blackPitchClasses = Set(1, 3, 6, 8, 10)

  /** Black pitches that are drawn: both neighbouring naturals must be in range, so there is no half key. */
  def blackKeys(range: PitchRange): Vector[Int] =
    (range.low to range.high)
      .filter(p => blackPitchClasses(p % 12) && p - 1 >= range.low && p + 1 <= range.high)
      .toVector

  /** True when a drawn black key sits at `pitch - 1`, overlapping the left edge of the white key `pitch`. */
  def hasBlackBelow(pitch: Int, range: PitchRange): Boolean = blackKeys(range).contains(pitch - 1)

  /** True when a drawn black key sits at `pitch + 1`, overlapping the right edge of the white key `pitch`. */
  def hasBlackAbove(pitch: Int, range: PitchRange): Boolean = blackKeys(range).contains(pitch + 1)

  /** All drawn keys, ascending by pitch. */
  def keys(range: PitchRange): Vector[Key] = {
    val whites = whiteKeys(range)
    val slotOf = whites.zipWithIndex.toMap
    val all = whites.map(p => Key(p, isBlack = false, slotOf(p))) ++
      blackKeys(range).map(p => Key(p, isBlack = true, slotOf(p - 1)))
    all.sortBy(_.pitch)
  }

  def whiteCount(range: PitchRange): Int = whiteKeys(range).size

  /** Left edge in percent of the keyboard width; a black key is centred on the boundary of its two whites. */
  def leftPercent(k: Key, whiteCount: Int): Double =
    if (k.isBlack) (k.slot + 1 - BlackWidthRatio / 2) / whiteCount * 100
    else k.slot.toDouble / whiteCount * 100

  def widthPercent(k: Key, whiteCount: Int): Double =
    if (k.isBlack) BlackWidthRatio / whiteCount * 100 else 100.0 / whiteCount

  /** White keys by position (bottom row, then top row), as `KeyboardEvent.code` values. */
  val whiteCodes: Vector[String] =
    Vector("KeyZ", "KeyX", "KeyC", "KeyV", "KeyB", "KeyN", "KeyM", "Comma", "Period", "Slash") ++
      Vector("KeyQ", "KeyW", "KeyE", "KeyR", "KeyT", "KeyY", "KeyU", "KeyI", "KeyO", "KeyP", "BracketLeft", "BracketRight", "Backslash")

  /** Black keys by the slot of the white key below them (home row, then the number row). */
  val blackCodes: Vector[String] =
    Vector("KeyS", "KeyD", "KeyF", "KeyG", "KeyH", "KeyJ", "KeyK", "KeyL", "Semicolon", "Quote") ++
      Vector("Digit2", "Digit3", "Digit4", "Digit5", "Digit6", "Digit7", "Digit8", "Digit9", "Digit0", "Minus", "Equal")

  /** Computer key code -> pitch. Keys beyond the available codes stay click- and MIDI-only. */
  def assign(range: PitchRange): Map[String, Int] =
    keys(range).flatMap { k =>
      val table = if (k.isBlack) blackCodes else whiteCodes
      table.lift(k.slot).map(_ -> k.pitch)
    }.toMap

  private val symbols = Map(
    "Comma" -> ",", "Period" -> ".", "Slash" -> "/", "Semicolon" -> ";", "Quote" -> "'",
    "Minus" -> "-", "Equal" -> "=", "BracketLeft" -> "[", "BracketRight" -> "]", "Backslash" -> "\\"
  )

  /** Display text for a key code, e.g. KeyZ -> "Z", Digit2 -> "2". */
  def label(code: String): String =
    symbols.getOrElse(
      code,
      if (code.startsWith("Key")) code.drop(3) else if (code.startsWith("Digit")) code.drop(5) else code
    )
}
