package sightreading.shared

/** Whether a run of the loop starts at once, or holds at its beginning until the learner plays a key. */
enum LoopStart {
  case Auto, WaitForKey
}

/** What a song's extra notes (grace notes, ornaments) do: wait mode asks for them, they only fall and sound, or they are left out. */
enum ExtraNotes(val param: String) {
  case Required extends ExtraNotes("req")
  case ShownOnly extends ExtraNotes("show")
  case Hidden extends ExtraNotes("0")
}

object ExtraNotes {

  /** `0`, `show` or `req`; `1` and anything else mean the default (`1` is what links wrote when it was a checkbox). */
  def parse(value: Option[String], default: ExtraNotes): ExtraNotes = value.flatMap(v => values.find(_.param == v)).getOrElse(default)
}

/** Everything on the practice page the learner can set; this is what the URL carries. */
final case class SessionState(
    speed: Int,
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
    graces: ExtraNotes = ExtraNotes.Required,
    ornaments: ExtraNotes = ExtraNotes.ShownOnly
)

/**
 * The practice page's settings as query parameters: `speed` (percent of the written tempo; links and saved settings from
 * when this was a `bpm` still work, see [[speedFromBpm]]), `zoom`, `from` and `to` (bar.beat), `tracks` (one of
 * p, a, h per track for practise, plays itself, hidden), `fx`, `level` (effect intensity), `start` (`wait`), `easy` (`1`) and `split` (a pitch: the song's only track is split into hands there) and `fingers` (`0` hides the fingering a score carries) and `grace` and `ornaments` (what to do with the grace notes and the ornament notes (trills, mordents, turns, rolled chords) a score carries: `0` leaves them out, `show` lets them fall and sound without wait mode asking for them, `req` asks for them; the default is `req` for grace notes and `show` for ornaments, and `1` means the default) and `out` (where the song's own sound goes: `midi`, `both` or `none`; speakers by default). Only what differs from the defaults is written,
 * and anything invalid in a link falls back to its default. Pure.
 */
object SessionParams {

  /** The tempo setting is a percent of the written tempo. */
  val MinSpeed = 10
  val MaxSpeed = 200
  val DefaultSpeed = 100
  /** The range an old `bpm` link could carry. */
  val MinBpm = 20
  val MaxBpm = 300
  val MinZoom = 40
  val MaxZoom = 300
  val DefaultZoom = 120
  val DefaultGraces: ExtraNotes = ExtraNotes.Required
  val DefaultOrnaments: ExtraNotes = ExtraNotes.ShownOnly

  val Keys: Vector[String] = Vector("speed", "bpm", "zoom", "from", "to", "tracks", "fx", "level", "start", "easy", "split", "fingers", "out", "grace", "ornaments")

  private val letters = Map[TrackMode, Char](TrackMode.Practice -> 'p', TrackMode.Auto -> 'a', TrackMode.Hidden -> 'h')
  private val modeOf = letters.map(_.swap)

  /** The first track is the learner's, the others play themselves, and the loop is the song's first bars. */
  def defaults(song: Song, reducedMotion: Boolean): SessionState =
    SessionState(
      DefaultSpeed,
      DefaultZoom,
      LoopRange.opening(song),
      song.tracks.map(t => if (t.index == 0) TrackMode.Practice else TrackMode.Auto),
      EffectTheme.parse(None, reducedMotion),
      EffectIntensity.Medium,
      LoopStart.Auto,
      false,
      graces = DefaultGraces,
      ornaments = DefaultOrnaments
    )

  def encode(state: SessionState, defaults: SessionState, song: Song): Vector[(String, String)] =
    Vector(
      Option.when(state.speed != defaults.speed)("speed" -> state.speed.toString),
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
        Option.when(state.graces != defaults.graces)("grace" -> state.graces.param),
        Option.when(state.ornaments != defaults.ornaments)("ornaments" -> state.ornaments.param)
      ).flatten

  def decode(query: Map[String, String], defaults: SessionState, song: Song): SessionState = {
    val loop = for {
      a <- query.get("from").flatMap(Bars.parse(_, song))
      b <- query.get("to").flatMap(Bars.parse(_, song))
    } yield LoopRange.clamp(math.min(a, b), math.max(a, b), song)
    val modes = defaults.modes.zipWithIndex.map { (default, i) =>
      query.get("tracks").flatMap(_.lift(i)).flatMap(modeOf.get).getOrElse(default)
    }
    SessionState(
      speedOf(query, song).getOrElse(defaults.speed),
      int(query, "zoom", MinZoom, MaxZoom).getOrElse(defaults.zoom),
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
      gracesOf(query),
      ornamentsOf(query)
    )
  }

  /** The percent of the written tempo an old `bpm` setting meant for this song, kept inside the speed range. */
  def speedFromBpm(bpm: Int, song: Song): Int =
    math.round(100.0 * bpm / math.max(song.bpm, 1)).toInt.max(MinSpeed).min(MaxSpeed)

  /** The speed a link or saved settings carry: `speed`, else an old `bpm` converted for the song. */
  def speedOf(query: Map[String, String], song: Song): Option[Int] =
    int(query, "speed", MinSpeed, MaxSpeed).orElse(int(query, "bpm", MinBpm, MaxBpm).map(speedFromBpm(_, song)))

  private def int(query: Map[String, String], key: String, low: Int, high: Int): Option[Int] =
    query.get(key).flatMap(_.toIntOption).filter(v => v >= low && v <= high)

  /** What grace notes do: required unless the settings say `grace=0` (hidden) or `grace=show`. */
  def gracesOf(query: Map[String, String]): ExtraNotes = ExtraNotes.parse(query.get("grace"), DefaultGraces)

  /** What ornaments (trills, mordents, turns, rolled chords) do: shown only unless the settings say `ornaments=0` (hidden) or `ornaments=req`. */
  def ornamentsOf(query: Map[String, String]): ExtraNotes = ExtraNotes.parse(query.get("ornaments"), DefaultOrnaments)

  /** The pitch the song's track is split at, when the settings carry a valid one. */
  def splitOf(query: Map[String, String]): Option[Int] =
    query.get("split").flatMap(_.toIntOption).filter(p => p >= 1 && p <= 127)
}
