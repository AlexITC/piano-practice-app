package sightreading.shared

/** Which hand(s) the learner practises. */
enum Hand {
  case Left, Right, Both
}

/** How the learner plays: a MIDI piano can play both hands at once, the on-screen keyboard cannot. */
enum InputMode {
  case Virtual, Midi
}

/** An inclusive range of MIDI note numbers (60 = middle C). */
final case class PitchRange(low: Int, high: Int) {
  require(low <= high, s"empty pitch range: $low > $high")
}

/** What to practise. Remembered in the browser. */
final case class PracticeSettings(
    hand: Hand,
    rightRange: PitchRange,
    leftRange: PitchRange
)

object PracticeSettings {
  val DefaultRightRange: PitchRange = PitchRange(60, 79) // C4 - G5
  val DefaultLeftRange: PitchRange = PitchRange(41, 60) // F2 - C4

  val default: PracticeSettings = PracticeSettings(
    hand = Hand.Right,
    rightRange = DefaultRightRange,
    leftRange = DefaultLeftRange
  )
}

/** One step of the endless score: the note(s) the learner must play next. */
final case class Step(right: Option[Int], left: Option[Int]) {
  def pitches: List[Int] = right.toList ++ left.toList
}
