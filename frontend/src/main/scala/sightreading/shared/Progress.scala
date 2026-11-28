package sightreading.shared

/** Which saved record a hand mode counts toward: one for a single hand (right or left), one for both hands. */
enum RecordGroup {
  case Single, Both
}

object RecordGroup {
  def of(hand: Hand): RecordGroup = hand match {
    case Hand.Left | Hand.Right => RecordGroup.Single
    case Hand.Both              => RecordGroup.Both
  }
}

/**
 * The streak (consecutive accepted notes, session only) and the best streak per group. Each accepted note counts
 * one, so a both-hands step adds two. A wrong press sets the streak to 0.
 */
final case class Progress(streak: Int, single: Int, both: Int) {

  def record(group: RecordGroup): Int = group match {
    case RecordGroup.Single => single
    case RecordGroup.Both   => both
  }

  /**
   * Apply the outcome of one press; after an increase the record of `group` is raised if beaten. `isNew` is false when
   * the accepted pitch was already counted for this step (a MIDI re-press), which must not add to the streak.
   */
  def onOutcome(outcome: Outcome, group: RecordGroup, isNew: Boolean = true): Progress = outcome match {
    case Outcome.Wrong => copy(streak = 0)
    case (Outcome.Partial | Outcome.Advanced) if !isNew => this
    case Outcome.Partial | Outcome.Advanced =>
      val s = streak + 1
      group match {
        case RecordGroup.Single => copy(streak = s, single = math.max(single, s))
        case RecordGroup.Both   => copy(streak = s, both = math.max(both, s))
      }
  }

  /** Zero both records; the running streak is kept. */
  def resetRecords: Progress = copy(single = 0, both = 0)
}

object Progress {
  def fromStored(single: Int, both: Int): Progress = Progress(0, single, both)
}
