package sightreading.shared

import scala.util.Random

/** Relative weights (out of `Total`) of the three kinds of both-hands step. */
object StepWeights {
  val RightOnly: Int = 50
  val LeftOnly: Int  = 35
  val Both: Int      = 15
  val Total: Int     = 100
  require(RightOnly + LeftOnly + Both == Total, "step weights must sum to Total")
}

/** Pure generator for the endless score. Natural notes only (C major) for now. */
object NoteGenerator {

  private[shared] val naturalPitchClasses = Set(0, 2, 4, 5, 7, 9, 11)

  private def naturals(range: PitchRange): Vector[Int] =
    (range.low to range.high).filter(p => naturalPitchClasses(p % 12)).toVector

  private def pick(range: PitchRange, rng: Random): Int = {
    val candidates = naturals(range)
    require(candidates.nonEmpty, s"no natural notes in $range")
    candidates(rng.nextInt(candidates.size))
  }

  /** The next step for the given settings. */
  def next(settings: PracticeSettings, rng: Random): Step = settings.hand match {
    case Hand.Right => Step(Some(pick(settings.rightRange, rng)), None)
    case Hand.Left  => Step(None, Some(pick(settings.leftRange, rng)))
    case Hand.Both  => pickKind(settings, rng)
  }

  /** Both-hands mode: draw the kind first (right only, left only, both), then the pitches, right before left. */
  private def pickKind(settings: PracticeSettings, rng: Random): Step = {
    val draw = rng.nextInt(StepWeights.Total)
    if (draw < StepWeights.RightOnly) Step(Some(pick(settings.rightRange, rng)), None)
    else if (draw < StepWeights.RightOnly + StepWeights.LeftOnly) Step(None, Some(pick(settings.leftRange, rng)))
    else {
      val r = pick(settings.rightRange, rng)
      Step(Some(r), Some(pick(settings.leftRange, rng)))
    }
  }

  /** An endless iterator of steps. */
  def stream(settings: PracticeSettings, rng: Random = new Random()): Iterator[Step] =
    Iterator.continually(next(settings, rng))
}
