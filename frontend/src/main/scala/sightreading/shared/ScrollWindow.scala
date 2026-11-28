package sightreading.shared

/** How the marker moves between steps. */
enum Motion {

  /** The current-note marker moves one column right; the notes stay put. */
  case MarkerMoves

  /** The marker stays in the middle; the notes shift one column left. */
  case NotesShift
}

/**
 * Window arithmetic for the scrolling staff: `Columns` note columns, the marker in the middle once `steps` reaches
 * `Middle`. `steps` is the number of steps completed in the current window.
 */
object ScrollWindow {
  val Columns: Int = 13
  val Middle: Int = (Columns - 1) / 2

  /** Past notes kept: one more than visible in steady state, so the one sliding off can be animated. */
  val MaxPast: Int = Middle + 1

  /** Upcoming notes the window must hold (the visible ones, with the marker at column 0). */
  val FutureMax: Int = Columns - 1

  def markerColumn(steps: Int): Int = math.min(math.max(steps, 0), Middle)
  def pastVisible(steps: Int): Int = markerColumn(steps)
  def futureVisible(steps: Int): Int = Columns - 1 - markerColumn(steps)

  /** How many columns the notes have scrolled left. */
  def scrolled(steps: Int): Int = math.max(0, steps - Middle)

  /** The motion of the step that follows `stepsBefore` completed steps. */
  def motion(stepsBefore: Int): Motion = if (stepsBefore < Middle) Motion.MarkerMoves else Motion.NotesShift
}
