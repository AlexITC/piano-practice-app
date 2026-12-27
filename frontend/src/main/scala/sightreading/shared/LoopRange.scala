package sightreading.shared

/** The part of the song that repeats, in ticks. */
final case class LoopRange(start: Int, end: Int)

object LoopRange {

  def full(song: Song): LoopRange = LoopRange(0, song.lengthTicks)

  /** Snaps both ends to the nearest beat, keeps them inside the song and at least one beat apart. */
  def clamp(start: Int, end: Int, song: Song): LoopRange = {
    val meters = song.meters
    val s = math.min(math.max(meters.nearestBeat(start), 0), meters.beatBefore(song.lengthTicks))
    val e = math.min(math.max(meters.nearestBeat(end), meters.beatAfter(s)), song.lengthTicks)
    LoopRange(s, e)
  }

  /** The same length moved by `by` ticks, snapped to beats and kept inside the song. */
  def shifted(r: LoopRange, by: Int, song: Song): LoopRange = {
    val length = r.end - r.start
    val start = math.min(math.max(r.start + by, 0), math.max(song.lengthTicks - length, 0))
    clamp(start, start + length, song)
  }

  /** The nearest bar line to a tick (the end of the song counts as one when it is closer). */
  def nearestBar(tick: Int, song: Song): Int = {
    val line = song.meters.nearestBar(tick)
    if (math.abs(tick - song.lengthTicks) < math.abs(tick - line)) song.lengthTicks else line
  }

  /** The whole bars between two ticks, in either order: the first bar down to the last bar up. */
  def wholeBars(a: Int, b: Int, song: Song): LoopRange = {
    val meters = song.meters
    val start = meters.barStart(meters.barOf(math.min(a, b)))
    val end = meters.ceilBar(math.max(a, b))
    clamp(start, math.max(end, meters.barStart(meters.barOf(start) + 1)), song)
  }

  /** The start moved by whole bars, never past the end. */
  def nudgeStart(r: LoopRange, bars: Int, song: Song): LoopRange =
    clamp(math.min(song.meters.moveBars(r.start, bars), song.meters.beatBefore(r.end)), r.end, song)

  /** The end moved by whole bars, never before the start. */
  def nudgeEnd(r: LoopRange, bars: Int, song: Song): LoopRange =
    clamp(r.start, math.max(song.meters.moveBars(r.end, bars), song.meters.beatAfter(r.start)), song)

  /** The loop a song opens on: its first four bars, or the whole song when it is no longer than that. */
  def opening(song: Song): LoopRange =
    if (song.lengthTicks > song.meters.barStart(OpeningBars)) LoopRange(0, song.meters.barStart(OpeningBars)) else full(song)

  val OpeningBars = 4

  /** The same length one step earlier or later; None at the song's edge. */
  def neighbour(r: LoopRange, direction: Int, song: Song): Option[LoopRange] = {
    val moved = shifted(r, direction * (r.end - r.start), song)
    Option.when(moved != r)(moved)
  }

  /** The first half, in whole bars when the loop is two bars or more and in beats below that. */
  def half(r: LoopRange, song: Song): Option[LoopRange] = {
    val meters = song.meters
    def move(tick: Int, n: Int): Int = if (r.end >= meters.moveBars(r.start, 2)) meters.moveBars(tick, n) else meters.moveBeats(tick, n)
    // How many whole bars (beats, below two bars) fit in the loop.
    val units = Iterator.from(1).takeWhile(n => move(r.start, n) <= r.end).size
    if (units < 2) None
    else {
      val first = clamp(r.start, move(r.start, units / 2), song)
      Option.when(first != r)(first)
    }
  }

  /**
   * Twice the length. A loop that sits on a multiple of its own length grows to the block of twice that size
   * it belongs to (bars 9-12 becomes 9-16, then 1-16); any other loop grows forward. None once nothing can grow.
   */
  def doubled(r: LoopRange, song: Song): Option[LoopRange] = {
    val length = r.end - r.start
    val size = 2 * length
    val start = if (length > 0 && r.start % length == 0) r.start / size * size else r.start
    val grown = clamp(start, start + size, song)
    Option.when(grown != r && grown.start <= r.start && grown.end >= r.end)(grown)
  }
}
