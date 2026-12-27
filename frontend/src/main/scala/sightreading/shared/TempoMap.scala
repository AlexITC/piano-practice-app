package sightreading.shared

/** From `tick` on the song plays at `bpm` quarter notes a minute, until the next change. */
final case class TempoChange(tick: Int, bpm: Double)

/**
 * The tempo changes of a song (steps, no gradual ones), and the conversion between ticks and seconds that follows
 * them. `speed` is the share of the written tempo that is played (1.0 as written, 0.5 half as fast). Before tick 0
 * and after the last change the nearest tempo goes on. Pure.
 */
final case class TempoMap(ppq: Int, changes: Vector[TempoChange]) {

  private val starts: Array[Int] = changes.map(_.tick).toArray
  private val secondsPerTick: Array[Double] = changes.map(c => 60.0 / (c.bpm * ppq)).toArray
  // Seconds at the written tempo from tick 0 to the start of each change.
  private val offsets: Array[Double] = {
    val out = new Array[Double](changes.size)
    (1 until changes.size).foreach(i => out(i) = out(i - 1) + (starts(i) - starts(i - 1)) * secondsPerTick(i - 1))
    out
  }

  private def lastAtOrBefore(values: Array[Double], x: Double): Int = {
    var low = 0
    var high = values.length - 1
    while (low < high) {
      val mid = (low + high + 1) / 2
      if (values(mid) <= x) low = mid else high = mid - 1
    }
    low
  }

  private def segmentOfTick(tick: Double): Int = {
    var low = 0
    var high = starts.length - 1
    while (low < high) {
      val mid = (low + high + 1) / 2
      if (starts(mid) <= tick) low = mid else high = mid - 1
    }
    low
  }

  /** The seconds from the start of the song to a tick. */
  def secondsAt(tick: Double, speed: Double = 1.0): Double = {
    val i = segmentOfTick(math.max(tick, 0.0))
    val base = if (tick < 0) tick * secondsPerTick(0) else offsets(i) + (tick - starts(i)) * secondsPerTick(i)
    base / speed
  }

  /** The tick reached after some seconds from the start of the song; the inverse of [[secondsAt]]. */
  def tickAt(seconds: Double, speed: Double = 1.0): Double = {
    val written = seconds * speed
    if (written < 0) written / secondsPerTick(0)
    else {
      val i = lastAtOrBefore(offsets, written)
      starts(i) + (written - offsets(i)) / secondsPerTick(i)
    }
  }

  /** Where the song is after playing `seconds` more from `tick`. */
  def advance(tick: Double, seconds: Double, speed: Double): Double = tickAt(secondsAt(tick, speed) + seconds, speed)

  /** The written tempo at a tick. */
  def bpmAt(tick: Double): Double = changes(segmentOfTick(math.max(tick, 0.0))).bpm

  /**
   * A tick as the tick it would be if the whole song kept its first tempo: where a note sits on the falling-notes
   * lane, so a faster section is drawn shorter and notes fall at one speed whatever the tempo. Equal to the tick for
   * a song with one tempo.
   */
  def layout(tick: Double): Double = if (changes.size == 1) tick else secondsAt(tick) / secondsPerTick(0)

  /** The tick at a lane position; the inverse of [[layout]]. */
  def unlayout(position: Double): Double = if (changes.size == 1) position else tickAt(position * secondsPerTick(0))
}

object TempoMap {

  val MinBpm = 20.0
  val MaxBpm = 300.0
  val DefaultBpm = 120.0

  /**
   * A tidy map from changes found in a file, in any order: tempos kept inside 20 to 300, the first one of two at the
   * same tick winning, a change to the tempo already playing dropped, and the first tempo going back to tick 0. No
   * changes at all is 120.
   */
  def of(ppq: Int, found: Seq[TempoChange]): TempoMap = {
    val sorted = found.map(c => c.copy(tick = math.max(c.tick, 0), bpm = c.bpm.max(MinBpm).min(MaxBpm))).sortBy(_.tick)
    val oneEach = sorted.foldLeft(Vector.empty[TempoChange])((acc, c) => if (acc.lastOption.exists(_.tick == c.tick)) acc else acc :+ c)
    val steps = oneEach.foldLeft(Vector.empty[TempoChange])((acc, c) => if (acc.lastOption.exists(_.bpm == c.bpm)) acc else acc :+ c)
    TempoMap(ppq, if (steps.isEmpty) Vector(TempoChange(0, DefaultBpm)) else steps.updated(0, steps.head.copy(tick = 0)))
  }
}
