package sightreading.shared

/** Positions written the way musicians say them: bar.beat, both counted from 1. Pure. */
object Bars {

  private val Pattern = """(\d{1,4})(?:\.(\d{1,2}))?""".r

  def format(tick: Int, song: Song): String =
    s"${song.meters.barOf(tick) + 1}.${song.meters.beatInBar(tick) + 1}"

  /** "3" is bar 3 beat 1, "3.2" is bar 3 beat 2. Anything else, or a beat outside the bar, is None. */
  def parse(text: String, song: Song): Option[Int] =
    text.trim match {
      case Pattern(bar, beat) =>
        val b = bar.toInt
        val n = Option(beat).fold(1)(_.toInt)
        val start = song.meters.barStart(b - 1)
        if (b >= 1 && n >= 1 && n <= song.meters.beatsPerBarAt(start)) Some(start + (n - 1) * song.meters.beatTicksAt(start)) else None
      case _ => None
    }

  /** Minutes and seconds of a tick position through the song's tempo changes at `speed` percent of the written tempo; before the start counts as 0:00. */
  def formatTime(ticks: Double, song: Song, speed: Int): String = {
    val seconds = song.tempos.secondsAt(math.max(ticks, 0.0), speed / 100.0).toInt
    val rest = seconds % 60
    s"${seconds / 60}:${if (rest < 10) "0" else ""}$rest"
  }

  /** The tempo as written and, when the speed is not 100, the percent and the tempo it makes: "♩=120" or "♩=120 · 50% = 60". */
  def tempoLabel(writtenBpm: Int, speed: Int): String =
    if (speed == 100) s"♩=$writtenBpm" else s"♩=$writtenBpm · $speed% = ${math.round(writtenBpm * speed / 100.0)}"

  /** A loop the way it is said: "bars 5 to 8" for whole bars (the end included), bar.beat positions otherwise. */
  def describe(start: Int, end: Int, song: Song): String = {
    val meters = song.meters
    if (meters.isBarLine(start) && (meters.isBarLine(end) || end == song.lengthTicks)) {
      val first = meters.barOf(start) + 1
      val last = meters.barCount(end)
      if (first == last) s"bar $first" else s"bars $first to $last"
    } else s"${format(start, song)} to ${format(end, song)}"
  }
}
