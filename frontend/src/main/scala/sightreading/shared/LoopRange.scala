package sightreading.shared

/** The part of the song that repeats, in ticks. */
final case class LoopRange(start: Int, end: Int)

object LoopRange {

  def full(song: Song): LoopRange = LoopRange(0, song.lengthTicks)

  /** Snaps both ends to the nearest beat, keeps them inside the song and at least one beat apart. */
  def clamp(start: Int, end: Int, song: Song): LoopRange = {
    val beat = song.beatTicks
    def snap(t: Int): Int = (t + beat / 2) / beat * beat
    val s = math.min(math.max(snap(start), 0), song.lengthTicks - beat)
    val e = math.min(math.max(snap(end), s + beat), song.lengthTicks)
    LoopRange(s, e)
  }

  /** The same length moved by `by` ticks, snapped to beats and kept inside the song. */
  def shifted(r: LoopRange, by: Int, song: Song): LoopRange = {
    val length = r.end - r.start
    val start = math.min(math.max(r.start + by, 0), math.max(song.lengthTicks - length, 0))
    clamp(start, start + length, song)
  }
}
