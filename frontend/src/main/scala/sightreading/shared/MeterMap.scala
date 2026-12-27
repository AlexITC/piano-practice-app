package sightreading.shared

/** From `tick` on a bar has `beatsPerBar` beats of `beatTicks` ticks each, until the next change, which starts a new bar. */
final case class MeterChange(tick: Int, beatsPerBar: Int, beatTicks: Int) {
  def barTicks: Int = beatsPerBar * beatTicks
}

/**
 * The time signatures of a song and the bar and beat lines that follow from them. Bars are numbered from 0 across
 * all changes (a bar the next change cuts short still counts). The last signature goes on without end and the
 * first goes back before tick 0. Pure.
 */
final case class MeterMap(changes: Vector[MeterChange]) {

  // The index of the first bar and the first beat of each signature.
  private val firstBars: Vector[Int] = counts(_.barTicks)
  private val firstBeats: Vector[Int] = counts(_.beatTicks)

  private def counts(unit: MeterChange => Int): Vector[Int] =
    changes.zip(changes.drop(1)).scanLeft(0) { case (before, (c, next)) => before + (next.tick - c.tick + unit(c) - 1) / unit(c) }

  private def segmentOfTick(tick: Int): Int = math.max(changes.lastIndexWhere(_.tick <= tick), 0)

  private def segmentOf(indexes: Vector[Int], index: Int): Int = math.max(indexes.lastIndexWhere(_ <= index), 0)

  def barTicksAt(tick: Int): Int = changes(segmentOfTick(tick)).barTicks

  def beatTicksAt(tick: Int): Int = changes(segmentOfTick(tick)).beatTicks

  def beatsPerBarAt(tick: Int): Int = changes(segmentOfTick(tick)).beatsPerBar

  /** The bar a tick is in, from 0. */
  def barOf(tick: Int): Int = {
    val i = segmentOfTick(tick)
    firstBars(i) + math.floorDiv(tick - changes(i).tick, changes(i).barTicks)
  }

  /** The tick a bar starts at. */
  def barStart(bar: Int): Int = {
    val i = segmentOf(firstBars, bar)
    changes(i).tick + (bar - firstBars(i)) * changes(i).barTicks
  }

  /** The beat a tick is in, counted from 0 across the whole song. */
  def beatOf(tick: Int): Int = {
    val i = segmentOfTick(tick)
    firstBeats(i) + math.floorDiv(tick - changes(i).tick, changes(i).beatTicks)
  }

  def beatStart(beat: Int): Int = {
    val i = segmentOf(firstBeats, beat)
    changes(i).tick + (beat - firstBeats(i)) * changes(i).beatTicks
  }

  def isBarLine(tick: Int): Boolean = barStart(barOf(tick)) == tick

  /** The beat of its bar a tick is in, from 0. */
  def beatInBar(tick: Int): Int = (tick - barStart(barOf(tick))) / beatTicksAt(tick)

  /** How many bars a song of this length has (the last one may be cut short). */
  def barCount(length: Int): Int = if (length <= 0) 0 else barOf(length - 1) + 1

  /** The first bar line at or after a tick, at least the end of the first bar. */
  def ceilBar(tick: Int): Int = {
    val t = math.max(tick, 1)
    val b = barOf(t)
    if (barStart(b) == t) t else barStart(b + 1)
  }

  /** The bar line nearest a tick; halfway goes to the later one. */
  def nearestBar(tick: Int): Int = nearest(barStart(barOf(tick)), barStart(barOf(tick) + 1), tick)

  /** The beat line nearest a tick, never before the start. */
  def nearestBeat(tick: Int): Int = {
    val t = math.max(tick, 0)
    nearest(beatStart(beatOf(t)), beatStart(beatOf(t) + 1), t)
  }

  private def nearest(low: Int, high: Int, tick: Int): Int = if (tick - low < high - tick) low else high

  /** The first beat line after a tick. */
  def beatAfter(tick: Int): Int = beatStart(beatOf(tick) + 1)

  /** The last beat line before a tick (the start for anything at or before the first beat). */
  def beatBefore(tick: Int): Int = {
    val b = beatOf(tick)
    math.max(beatStart(if (beatStart(b) == tick) b - 1 else b), 0)
  }

  /** A tick moved by whole bars, keeping its place in the bar when the new bar is as long. */
  def moveBars(tick: Int, bars: Int): Int = {
    val b = barOf(tick)
    val target = math.max(b + bars, 0)
    val offset = tick - barStart(b)
    barStart(target) + (if (offset < barStart(target + 1) - barStart(target)) offset else 0)
  }

  /** A tick moved by whole beats, keeping its place in the beat when the new beat is as long. */
  def moveBeats(tick: Int, beats: Int): Int = {
    val b = beatOf(tick)
    val target = math.max(b + beats, 0)
    val offset = tick - beatStart(b)
    beatStart(target) + (if (offset < beatStart(target + 1) - beatStart(target)) offset else 0)
  }
}

object MeterMap {

  /** A tidy map from signatures found in a file: the first at a tick winning, repeats of the current one dropped, the first going back to tick 0. None at all is 4/4 of `ppq` beats. */
  def of(ppq: Int, found: Seq[MeterChange]): MeterMap = {
    val sorted = found.map(c => c.copy(tick = math.max(c.tick, 0))).sortBy(_.tick)
    val oneEach = sorted.foldLeft(Vector.empty[MeterChange])((acc, c) => if (acc.lastOption.exists(_.tick == c.tick)) acc else acc :+ c)
    val steps = oneEach.foldLeft(Vector.empty[MeterChange])((acc, c) => if (acc.lastOption.exists(l => l.beatsPerBar == c.beatsPerBar && l.beatTicks == c.beatTicks)) acc else acc :+ c)
    MeterMap(if (steps.isEmpty) Vector(MeterChange(0, 4, ppq)) else steps.updated(0, steps.head.copy(tick = 0)))
  }
}
