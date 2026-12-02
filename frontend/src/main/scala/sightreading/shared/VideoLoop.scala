package sightreading.shared

/** A stretch of a video, in seconds. */
final case class VideoLoop(start: Double, end: Double) {
  def length: Double = end - start
}

/** Moving and resizing a [[VideoLoop]] inside a video of `duration` seconds. Pure. */
object VideoLoop {

  /** The shortest loop. */
  val MinLength = 0.5

  def full(duration: Double): VideoLoop = VideoLoop(0.0, duration)

  /** Both ends rounded to a tenth of a second, kept inside the video and at least [[MinLength]] apart. */
  def clamp(start: Double, end: Double, duration: Double): VideoLoop = {
    def tenth(t: Double): Double = math.round(t * 10) / 10.0
    val s = math.min(math.max(tenth(start), 0.0), math.max(duration - MinLength, 0.0))
    val e = math.min(math.max(tenth(end), s + MinLength), duration)
    VideoLoop(s, e)
  }

  /** The same length one step earlier or later; None at the video's edge. */
  def neighbour(r: VideoLoop, direction: Int, duration: Double): Option[VideoLoop] = {
    val start = math.min(math.max(r.start + direction * r.length, 0.0), math.max(duration - r.length, 0.0))
    val moved = clamp(start, start + r.length, duration)
    Option.when(moved != r)(moved)
  }

  /** The first half; None when that would be shorter than [[MinLength]]. */
  def half(r: VideoLoop, duration: Double): Option[VideoLoop] =
    Option.when(r.length / 2 >= MinLength)(clamp(r.start, r.start + r.length / 2, duration))

  /** Twice the length, growing forward and, at the end of the video, backward; None once nothing can grow. */
  def doubled(r: VideoLoop, duration: Double): Option[VideoLoop] = {
    val end = math.min(r.start + 2 * r.length, duration)
    val start = math.max(math.min(r.start, end - 2 * r.length), 0.0)
    val grown = clamp(start, end, duration)
    Option.when(grown.length > r.length)(grown)
  }

  /** "1:05.3 - 1:12.0 (6.7 s)". */
  def describe(r: VideoLoop): String = s"${clock(r.start)} - ${clock(r.end)} (${f"${r.length}%.1f"} s)"

  def clock(seconds: Double): String = {
    val tenths = math.round(math.max(seconds, 0.0) * 10).toInt
    val whole = tenths / 10
    f"${whole / 60}%d:${whole % 60}%02d.${tenths % 10}%d"
  }

  /** A time typed as seconds ("83.5") or minutes and seconds ("1:23.5"); None for anything else. */
  def parse(text: String): Option[Double] = {
    val Plain = raw"(\d+(?:\.\d+)?)".r
    val Minutes = raw"(\d+):([0-5]?\d(?:\.\d+)?)".r
    text.trim match {
      case Plain(s)      => Some(s.toDouble)
      case Minutes(m, s) => Some(m.toInt * 60 + s.toDouble)
      case _             => None
    }
  }
}
