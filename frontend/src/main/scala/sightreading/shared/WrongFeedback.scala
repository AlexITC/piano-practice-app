package sightreading.shared

/** Which edge of the keyboard an out-of-range pitch lies beyond. */
enum Side {
  case Below, Above
}

/** Where a wrongly pressed pitch is shown. */
enum KeyMark {
  case OnKey(pitch: Int)
  case OutOfRange(side: Side, pitch: Int)
}

/** Pure rules for the wrong-note feedback on the keyboard. */
object WrongFeedback {

  /** A pitch inside the keyboard range is marked on its key, otherwise at the matching edge. */
  def locate(pitch: Int, range: PitchRange): KeyMark =
    if (pitch < range.low) KeyMark.OutOfRange(Side.Below, pitch)
    else if (pitch > range.high) KeyMark.OutOfRange(Side.Above, pitch)
    else KeyMark.OnKey(pitch)

  /** The pitch to show as wrong after a play: a wrong press sets (or replaces) it, a correct one clears it. */
  def next(current: Option[Int], outcome: Outcome, pitch: Int): Option[Int] = outcome match {
    case Outcome.Wrong                       => Some(pitch)
    case Outcome.Partial | Outcome.Advanced => None
  }

  /** The pitches to mark as expected: the next one for the virtual keyboard, all still to play for MIDI. */
  def expected(score: Score, mode: InputMode): Set[Int] = mode match {
    case InputMode.Virtual => score.remaining.headOption.toSet
    case InputMode.Midi    => score.remaining.toSet
  }
}
