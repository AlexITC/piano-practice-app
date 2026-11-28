package sightreading.shared

import scala.util.Random

/** What a played pitch did to the score. */
enum Outcome {
  case Wrong, Partial, Advanced
}

/**
 * The endless score. `window.head` is the current step; `remaining` holds the pitches of that step still to play
 * (right hand first, then left). `past` holds the last few played steps (oldest first, at most
 * `ScrollWindow.MaxPast`) and `steps` counts the steps completed since the window was created; there is no longer
 * history. `played` counts notes: a both-hands step is worth two.
 */
final case class Score(
    window: Vector[Step],
    remaining: List[Int],
    played: Int,
    mistakes: Int,
    past: Vector[Step] = Vector.empty,
    steps: Int = 0
) {

  def current: Step = window.head

  /**
   * Which hands of the current step are still to be played. Decided by position, not pitch membership: when both
   * hands share a pitch and one of them is already played, the left hand is the one reported pending.
   */
  def pending: (right: Boolean, left: Boolean) = {
    val leftPending = current.left.exists(remaining.contains)
    val rest = if (leftPending) remaining.diff(current.left.toList) else remaining
    (right = current.right.exists(rest.contains), left = leftPending)
  }

  /**
   * A pitch goes down. Virtual input accepts only `remaining.head` (so both hands go right then left). MIDI accepts
   * any pitch of the step, and the step is complete once all of them are held at the same time: `remaining` is what
   * is not currently held (see `release`). A pitch shared by both hands counts for both. `next` is only evaluated
   * when the step is completed.
   */
  def play(pitch: Int, mode: InputMode, next: => Step): (Score, Outcome) = {
    val accepted = mode match {
      case InputMode.Virtual => remaining.headOption.contains(pitch)
      case InputMode.Midi    => current.pitches.contains(pitch)
    }
    if (!accepted) (copy(mistakes = mistakes + 1), Outcome.Wrong)
    else {
      val left = mode match {
        case InputMode.Virtual => remaining.diff(List(pitch))
        case InputMode.Midi    => remaining.filterNot(_ == pitch)
      }
      if (left.nonEmpty) (copy(remaining = left), Outcome.Partial)
      else {
        val newWindow = window.tail :+ next
        val newPast = (past :+ current).takeRight(ScrollWindow.MaxPast)
        (Score(newWindow, newWindow.head.pitches, played + current.pitches.size, mistakes, newPast, steps + 1), Outcome.Advanced)
      }
    }
  }

  /**
   * A pitch goes up. In MIDI mode a released pitch that had been counted for this step is expected again, so the
   * notes must overlap. A pitch held over from the previous step was never counted, so its release changes nothing.
   * Virtual input ignores releases.
   */
  def release(pitch: Int, mode: InputMode): Score = mode match {
    case InputMode.Virtual => this
    case InputMode.Midi =>
      if (current.pitches.contains(pitch) && !remaining.contains(pitch))
        copy(remaining = current.pitches.filter(p => p == pitch || remaining.contains(p)))
      else this
  }

  /** Forget partial progress on the current step (used when the input mode changes mid-step). */
  def restartStep: Score = copy(remaining = current.pitches)

  /** The "what next" line for both-hands practice; `None` for a single hand. */
  def hint(hand: Hand, mode: InputMode, language: NoteLanguage): Option[String] =
    if (hand != Hand.Both) None
    else
      mode match {
        case InputMode.Midi if current.pitches.size >= 2 => Some("Play both notes together")
        case _ =>
          if (pending.right) current.right.map(n => s"Next: right hand (${NoteNames.name(n, language)})")
          else current.left.map(n => s"Next: left hand (${NoteNames.name(n, language)})")
      }
}

object Score {
  val defaultSize: Int = ScrollWindow.Columns

  def start(settings: PracticeSettings, size: Int = defaultSize, rng: Random = new Random()): Score = {
    require(size >= 1, "window must hold at least one step")
    val window = Vector.fill(size)(NoteGenerator.next(settings, rng))
    Score(window, window.head.pitches, 0, 0)
  }

  /** A fresh window for new settings that keeps the counters (`played`, `mistakes`) of `old`; past notes and `steps` restart. */
  def restarted(old: Score, settings: PracticeSettings, size: Int = defaultSize, rng: Random = new Random()): Score =
    start(settings, size, rng).copy(played = old.played, mistakes = old.mistakes)
}
