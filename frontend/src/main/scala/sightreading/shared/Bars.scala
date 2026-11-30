package sightreading.shared

/** Positions written the way musicians say them: bar.beat, both counted from 1. Pure. */
object Bars {

  private val Pattern = """(\d{1,4})(?:\.(\d{1,2}))?""".r

  def format(tick: Int, song: Song): String =
    s"${tick / song.barTicks + 1}.${(tick % song.barTicks) / song.beatTicks + 1}"

  /** "3" is bar 3 beat 1, "3.2" is bar 3 beat 2. Anything else, or a beat outside the bar, is None. */
  def parse(text: String, song: Song): Option[Int] =
    text.trim match {
      case Pattern(bar, beat) =>
        val b = bar.toInt
        val n = Option(beat).fold(1)(_.toInt)
        if (b >= 1 && n >= 1 && n <= song.beatsPerBar) Some((b - 1) * song.barTicks + (n - 1) * song.beatTicks) else None
      case _ => None
    }

  /** Minutes and seconds of a tick position at a constant tempo; before the start counts as 0:00. */
  def formatTime(ticks: Double, song: Song, bpm: Int): String = {
    val seconds = (math.max(ticks, 0.0) / song.ppq * 60.0 / bpm).toInt
    val rest = seconds % 60
    s"${seconds / 60}:${if (rest < 10) "0" else ""}$rest"
  }

  /** A loop the way it is said: "bars 5 to 8" for whole bars (the end included), bar.beat positions otherwise. */
  def describe(start: Int, end: Int, song: Song): String = {
    val bar = song.barTicks
    if (start % bar == 0 && (end % bar == 0 || end == song.lengthTicks)) {
      val first = start / bar + 1
      val last = (end + bar - 1) / bar
      if (first == last) s"bar $first" else s"bars $first to $last"
    } else s"${format(start, song)} to ${format(end, song)}"
  }
}
