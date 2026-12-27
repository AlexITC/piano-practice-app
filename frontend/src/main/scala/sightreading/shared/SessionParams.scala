package sightreading.shared

/** Whether a run of the loop starts at once, or holds at its beginning until the learner plays a key. */
enum LoopStart {
  case Auto, WaitForKey
}

/** Everything on the practice page the learner can set; this is what the URL carries. */
final case class SessionState(
    bpm: Int,
    zoom: Int,
    loop: LoopRange,
    modes: Vector[TrackMode],
    theme: EffectTheme,
    intensity: EffectIntensity,
    loopStart: LoopStart,
    easy: Boolean,
    split: Option[Int] = None,
    fingers: Boolean = true,
    output: SoundOutput = SoundOutput.Speakers,
    graces: Boolean = true
)

/**
 * The practice page's settings as query parameters: `bpm`, `zoom`, `from` and `to` (bar.beat), `tracks` (one of
 * p, a, h per track for practise, plays itself, hidden), `fx`, `level` (effect intensity), `start` (`wait`), `easy` (`1`) and `split` (a pitch: the song's only track is split into hands there) and `fingers` (`0` hides the fingering a score carries) and `grace` (`0` leaves out the grace notes a score carries) and `out` (where the song's own sound goes: `midi`, `both` or `none`; speakers by default). Only what differs from the defaults is written,
 * and anything invalid in a link falls back to its default. Pure.
 */
object SessionParams {

  val MinBpm = 20
  val MaxBpm = 300
  val MinZoom = 40
  val MaxZoom = 300
  val DefaultZoom = 120

  val Keys: Vector[String] = Vector("bpm", "zoom", "from", "to", "tracks", "fx", "level", "start", "easy", "split", "fingers", "out", "grace")

  private val letters = Map[TrackMode, Char](TrackMode.Practice -> 'p', TrackMode.Auto -> 'a', TrackMode.Hidden -> 'h')
  private val modeOf = letters.map(_.swap)

  /** The first track is the learner's, the others play themselves, and the loop is the song's first bars. */
  def defaults(song: Song, reducedMotion: Boolean): SessionState =
    SessionState(
      song.bpm,
      DefaultZoom,
      LoopRange.opening(song),
      song.tracks.map(t => if (t.index == 0) TrackMode.Practice else TrackMode.Auto),
      EffectTheme.parse(None, reducedMotion),
      EffectIntensity.Medium,
      LoopStart.Auto,
      false
    )

  def encode(state: SessionState, defaults: SessionState, song: Song): Vector[(String, String)] =
    Vector(
      Option.when(state.bpm != defaults.bpm)("bpm" -> state.bpm.toString),
      Option.when(state.zoom != defaults.zoom)("zoom" -> state.zoom.toString)
    ).flatten ++
      (if (state.loop != defaults.loop) Vector("from" -> Bars.format(state.loop.start, song), "to" -> Bars.format(state.loop.end, song)) else Vector.empty) ++
      Vector(
        Option.when(state.modes != defaults.modes)("tracks" -> state.modes.map(letters).mkString),
        Option.when(state.theme != defaults.theme)("fx" -> state.theme.toString),
        Option.when(state.intensity != defaults.intensity)("level" -> state.intensity.toString),
        Option.when(state.loopStart != defaults.loopStart)("start" -> "wait"),
        Option.when(state.easy != defaults.easy)("easy" -> "1"),
        Option.when(state.split != defaults.split)("split" -> state.split.fold("")(_.toString)).filter(_._2.nonEmpty),
        Option.when(state.fingers != defaults.fingers)("fingers" -> (if (state.fingers) "1" else "0")),
        Option.when(state.output != defaults.output)("out" -> state.output.param),
        Option.when(state.graces != defaults.graces)("grace" -> (if (state.graces) "1" else "0"))
      ).flatten

  def decode(query: Map[String, String], defaults: SessionState, song: Song): SessionState = {
    def int(key: String, low: Int, high: Int): Option[Int] =
      query.get(key).flatMap(_.toIntOption).filter(v => v >= low && v <= high)
    val loop = for {
      a <- query.get("from").flatMap(Bars.parse(_, song))
      b <- query.get("to").flatMap(Bars.parse(_, song))
    } yield LoopRange.clamp(math.min(a, b), math.max(a, b), song)
    val modes = defaults.modes.zipWithIndex.map { (default, i) =>
      query.get("tracks").flatMap(_.lift(i)).flatMap(modeOf.get).getOrElse(default)
    }
    SessionState(
      int("bpm", MinBpm, MaxBpm).getOrElse(defaults.bpm),
      int("zoom", MinZoom, MaxZoom).getOrElse(defaults.zoom),
      loop.getOrElse(defaults.loop),
      modes,
      query.get("fx").flatMap(v => EffectTheme.values.find(_.toString == v)).getOrElse(defaults.theme),
      query.get("level").flatMap(v => EffectIntensity.values.find(_.toString == v)).getOrElse(defaults.intensity),
      if (query.get("start").contains("wait")) LoopStart.WaitForKey else defaults.loopStart,
      if (query.get("easy").contains("1")) true else defaults.easy,
      splitOf(query).orElse(defaults.split),
      query.get("fingers") match {
        case Some("0") => false
        case Some("1") => true
        case _         => defaults.fingers
      },
      query.get("out").map(v => SoundOutput.parse(Some(v))).getOrElse(defaults.output),
      gracesOf(query)
    )
  }

  /** Whether grace notes are played: yes unless the settings say `grace=0`. */
  def gracesOf(query: Map[String, String]): Boolean = !query.get("grace").contains("0")

  /** The pitch the song's track is split at, when the settings carry a valid one. */
  def splitOf(query: Map[String, String]): Option[Int] =
    query.get("split").flatMap(_.toIntOption).filter(p => p >= 1 && p <= 127)
}
