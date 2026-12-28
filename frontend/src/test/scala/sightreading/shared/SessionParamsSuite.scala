package sightreading.shared

class SessionParamsSuite extends munit.FunSuite {

  private val notes = Vector(SongNote(60, 0, 3000, 0))
  // 4/4, 480 ppq, 2 tracks, 80 bpm; the song is 2 bars long.
  private val song = Song(480, Vector(SongTrack(0, "A", notes), SongTrack(1, "B", notes.map(_.copy(track = 1)))), 80, 4, 480)
  private val defaults = SessionParams.defaults(song, reducedMotion = false)

  test("defaults: first track practised, others play themselves, whole song") {
    assertEquals(defaults, SessionState(100, 120, LoopRange(0, 3840), Vector(TrackMode.Practice, TrackMode.Auto), EffectTheme.Neon, EffectIntensity.Medium, LoopStart.Auto, easy = false))
    assertEquals(SessionParams.defaults(song, reducedMotion = true).theme, EffectTheme.Plain)
  }

  test("nothing is written for the defaults") {
    assertEquals(SessionParams.encode(defaults, defaults, song), Vector.empty[(String, String)])
  }

  test("only what differs is written, and it round trips") {
    val changed = defaults.copy(
      speed = 95,
      loop = LoopRange(1920, 3360),
      modes = Vector(TrackMode.Auto, TrackMode.Hidden),
      theme = EffectTheme.Flames,
      intensity = EffectIntensity.High,
      loopStart = LoopStart.WaitForKey,
      easy = true
    )
    val pairs = SessionParams.encode(changed, defaults, song)
    assertEquals(pairs, Vector("speed" -> "95", "from" -> "2.1", "to" -> "2.4", "tracks" -> "ah", "fx" -> "Flames", "level" -> "High", "start" -> "wait", "easy" -> "1"))
    assertEquals(SessionParams.decode(pairs.toMap, defaults, song), changed)
  }

  test("an old bpm setting becomes the percent of the song's first tempo, so old links keep working") {
    assertEquals(SessionParams.speedFromBpm(40, song), 50)
    assertEquals(SessionParams.speedFromBpm(80, song), 100)
    assertEquals(SessionParams.speedFromBpm(95, song), 119)
    assertEquals(SessionParams.speedFromBpm(300, song), SessionParams.MaxSpeed) // 375%, kept in range
    assertEquals(SessionParams.decode(Map("bpm" -> "40"), defaults, song).speed, 50)
    assertEquals(SessionParams.decode(Map("bpm" -> "19"), defaults, song).speed, defaults.speed)
    assertEquals(SessionParams.decode(Map("speed" -> "75", "bpm" -> "40"), defaults, song).speed, 75) // the new key wins
    assertEquals(SessionParams.decode(Map("speed" -> "5", "bpm" -> "40"), defaults, song).speed, 50) // an invalid new one falls back to the old
    assertEquals(SessionParams.encode(defaults.copy(speed = 50), defaults, song), Vector("speed" -> "50"))
    assert(SavedSettings.parse("bpm=70&speed=60").keySet == Set("bpm", "speed"))
  }

  test("invalid or missing values fall back to the defaults") {
    val q = Map("speed" -> "9999", "zoom" -> "abc", "from" -> "2.9", "to" -> "3", "tracks" -> "x", "fx" -> "Lasers", "level" -> "Max", "start" -> "now", "easy" -> "yes")
    assertEquals(SessionParams.decode(q, defaults, song), defaults)
    assertEquals(SessionParams.decode(Map.empty, defaults, song), defaults)
  }

  test("a loop needs both ends, is snapped into the song and may be given backwards") {
    assertEquals(SessionParams.decode(Map("from" -> "2"), defaults, song).loop, defaults.loop)
    assertEquals(SessionParams.decode(Map("from" -> "9", "to" -> "1"), defaults, song).loop, defaults.loop)
    assertEquals(SessionParams.decode(Map("from" -> "2.3", "to" -> "1.2"), defaults, song).loop, LoopRange(480, 2880))
  }

  test("a short tracks string only changes the tracks it names") {
    assertEquals(SessionParams.decode(Map("tracks" -> "h"), defaults, song).modes, Vector(TrackMode.Hidden, TrackMode.Auto))
  }

  test("the split pitch is kept only when set and valid") {
    assertEquals(SessionParams.splitOf(Map("split" -> "60")), Some(60))
    assertEquals(SessionParams.splitOf(Map("split" -> "x")), None)
    assertEquals(SessionParams.splitOf(Map("split" -> "500")), None)
    assertEquals(SessionParams.splitOf(Map.empty), None)
  }

  test("fingering is shown unless the link says 0") {
    val d = SessionParams.defaults(Song(480, Vector(SongTrack(0, "t", notes)), 100, 4, 480), reducedMotion = false)
    assert(d.fingers)
    assert(!SessionParams.decode(Map("fingers" -> "0"), d, Song(480, Vector(SongTrack(0, "t", notes)), 100, 4, 480)).fingers)
    assertEquals(SessionParams.encode(d.copy(fingers = false), d, Song(480, Vector(SongTrack(0, "t", notes)), 100, 4, 480)), Vector("fingers" -> "0"))
  }

  test("defaults: grace notes required, ornaments shown only") {
    assertEquals(defaults.graces, ExtraNotes.Required)
    assertEquals(defaults.ornaments, ExtraNotes.ShownOnly)
    assertEquals(SessionParams.gracesOf(Map.empty), ExtraNotes.Required)
    assertEquals(SessionParams.ornamentsOf(Map.empty), ExtraNotes.ShownOnly)
    assertEquals(SessionParams.encode(defaults, defaults, song), Vector.empty[(String, String)])
    assert(SessionParams.Keys.contains("ornaments") && SessionParams.Keys.contains("grace"))
  }

  test("grace and ornaments values round trip, and old links keep their meaning") {
    ExtraNotes.values.foreach { v =>
      val state = defaults.copy(graces = v, ornaments = v)
      val written = SessionParams.encode(state, defaults, song).toMap
      assertEquals(SessionParams.decode(written, defaults, song).graces, v)
      assertEquals(SessionParams.decode(written, defaults, song).ornaments, v)
    }
    assertEquals(SessionParams.encode(defaults.copy(graces = ExtraNotes.Hidden), defaults, song), Vector("grace" -> "0"))
    assertEquals(SessionParams.encode(defaults.copy(graces = ExtraNotes.ShownOnly), defaults, song), Vector("grace" -> "show"))
    assertEquals(SessionParams.encode(defaults.copy(ornaments = ExtraNotes.Required), defaults, song), Vector("ornaments" -> "req"))
    assertEquals(SessionParams.encode(defaults.copy(ornaments = ExtraNotes.Hidden), defaults, song), Vector("ornaments" -> "0"))
    // old links: 0 hides, 1 and anything unknown mean the default
    assertEquals(SessionParams.gracesOf(Map("grace" -> "0")), ExtraNotes.Hidden)
    assertEquals(SessionParams.ornamentsOf(Map("ornaments" -> "0")), ExtraNotes.Hidden)
    assertEquals(SessionParams.gracesOf(Map("grace" -> "1")), ExtraNotes.Required)
    assertEquals(SessionParams.ornamentsOf(Map("ornaments" -> "1")), ExtraNotes.ShownOnly)
    assertEquals(SessionParams.gracesOf(Map("grace" -> "x")), ExtraNotes.Required)
    assertEquals(SessionParams.ornamentsOf(Map("ornaments" -> "x")), ExtraNotes.ShownOnly)
  }

  test("the sound output is written only when it is not the speakers, and invalid values fall back") {
    assertEquals(SessionParams.encode(defaults, defaults, song), Vector.empty[(String, String)])
    assertEquals(defaults.output, SoundOutput.Speakers)
    SoundOutput.values.filter(_ != SoundOutput.Speakers).foreach { o =>
      val pairs = SessionParams.encode(defaults.copy(output = o), defaults, song)
      assertEquals(pairs, Vector("out" -> o.param))
      assertEquals(SessionParams.decode(pairs.toMap, defaults, song).output, o)
    }
    assertEquals(SessionParams.decode(Map("out" -> "bluetooth"), defaults, song).output, SoundOutput.Speakers)
    assertEquals(SavedSettings.parse("out=both&x=1"), Map("out" -> "both"))
  }
}
