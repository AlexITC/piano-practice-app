package sightreading.shared

class LoopAndLibrarySuite extends munit.FunSuite {

  // 4/4 at 480 ppq: a bar is 1920 ticks, a beat 480. The last note ends in bar 3, so the song is 3 bars.
  private val song = Song(480, Vector(SongTrack(0, "A", Vector(SongNote(60, 0, 4000, 0)))), 100, 4, 480)

  test("song length is the last note rounded up to a bar") {
    assertEquals(song.barTicks, 1920)
    assertEquals(song.lengthTicks, 5760)
  }

  test("bars and beats round trip") {
    assertEquals(Bars.format(0, song), "1.1")
    assertEquals(Bars.format(1920 + 480, song), "2.2")
    assertEquals(Bars.parse("2.2", song), Some(2400))
    assertEquals(Bars.parse(" 3 ", song), Some(3840))
    assertEquals(Bars.parse("2.5", song), None) // only four beats in a bar
    assertEquals(Bars.parse("0", song), None)
    assertEquals(Bars.parse("x", song), None)
    assertEquals(Bars.parse("1.2.3", song), None)
  }

  test("time follows the tempo, never negative") {
    assertEquals(Bars.formatTime(480 * 100, song, 100), "1:00") // 100 beats at 100 bpm
    assertEquals(Bars.formatTime(-500, song, 100), "0:00")
    assertEquals(Bars.formatTime(480 * 5, song, 60), "0:05")
  }

  test("loop range snaps to beats and stays inside the song") {
    assertEquals(LoopRange.full(song), LoopRange(0, 5760))
    assertEquals(LoopRange.clamp(500, 2000, song), LoopRange(480, 1920))
    assertEquals(LoopRange.clamp(-100, 99999, song), LoopRange(0, 5760))
    assertEquals(LoopRange.clamp(2000, 2000, song), LoopRange(1920, 2400)) // at least one beat
    assertEquals(LoopRange.clamp(5760, 5760, song), LoopRange(5280, 5760))
  }

  test("auto-play fires what falls inside the step, releases first") {
    val notes = Seq(SongNote(60, 0, 100, 0), SongNote(60, 100, 200, 0), SongNote(62, 150, 400, 0))
    import PitchEvent.*
    assertEquals(AutoPlay.events(notes, 50, 160), List(Off(60), On(60), On(62)))
    assertEquals(AutoPlay.events(notes, -1, 0), List(On(60)))
    assertEquals(AutoPlay.events(notes, 160, 160), Nil)
    assertEquals(AutoPlay.events(notes, 300, 100), Nil) // a jump back plays nothing
    assertEquals(AutoPlay.sounding(notes, 160), Map(60 -> 0, 62 -> 0))
    assertEquals(AutoPlay.sounding(notes, 400), Map.empty[Int, Int])
    assertEquals(AutoPlay.starts(notes, 50, 160), Seq(notes(1), notes(2)))
    assertEquals(AutoPlay.starts(notes, 160, 50), Nil)
  }

  test("wake lock is held while playing, and for a minute after the last key") {
    assert(!WakeLockPolicy.shouldHold(None, 5.0, playing = false))
    assert(WakeLockPolicy.shouldHold(Some(1000.0), 60999.0, playing = false))
    assert(!WakeLockPolicy.shouldHold(Some(1000.0), 61000.0, playing = false))
    assert(WakeLockPolicy.shouldHold(None, 5.0, playing = true))
    assert(WakeLockPolicy.shouldHold(Some(1000.0), 900000.0, playing = true))
  }

  test("wake lock is asked again on return to a visible tab only while something holds it") {
    assert(WakeLockPolicy.shouldReacquire(Some(1000.0), 30000.0, playing = false, holding = false, visible = true))
    assert(!WakeLockPolicy.shouldReacquire(Some(1000.0), 30000.0, playing = false, holding = true, visible = true))
    assert(!WakeLockPolicy.shouldReacquire(Some(1000.0), 30000.0, playing = false, holding = false, visible = false))
    assert(!WakeLockPolicy.shouldReacquire(Some(1000.0), 61000.0, playing = false, holding = false, visible = true))
    assert(!WakeLockPolicy.shouldReacquire(None, 5.0, playing = false, holding = false, visible = true))
    assert(WakeLockPolicy.shouldReacquire(None, 5.0, playing = true, holding = false, visible = true))
    assert(!WakeLockPolicy.shouldReacquire(None, 5.0, playing = true, holding = true, visible = true))
    assert(!WakeLockPolicy.shouldReacquire(None, 5.0, playing = true, holding = false, visible = false))
  }

  test("library pairs a cover with the same name, in any extension case") {
    val items = LibraryScan.scan(Seq("b.mid", "A Song.MID", "a song.PNG", "b.jpg", "b.png", "notes.txt", "c.midi", "x/y.mid"))
    assertEquals(
      items,
      Vector(
        LibraryItem("A Song", "A Song.MID", Some("a song.PNG")),
        LibraryItem("b", "b.mid", Some("b.jpg")), // jpg is preferred over png
        LibraryItem("c", "c.midi", None)
      )
    )
  }

  test("library caps the items and rejects path-like names") {
    assertEquals(LibraryScan.scan((1 to 300).map(i => s"s$i.mid")).size, LibraryScan.MaxItems)
    assert(!LibraryScan.isSafeName("../a.mid"))
    assert(!LibraryScan.isSafeName("a\\b.mid"))
    assert(!LibraryScan.isSafeName(".."))
    assert(LibraryScan.isSafeName("Moonlight Sonata.mid"))
    assertEquals(LibraryScan.scan(Seq("a.musicxml", "b.MXL", "c.xml")).map(_.midi), Vector("a.musicxml", "b.MXL"))
  }
}

class LoopShiftSuite extends munit.FunSuite {
  // 4/4 at 480 ppq: a beat is 480 ticks, a bar 1920, and the song is 10 bars.
  private val song = Song(480, Vector(SongTrack(0, "A", Vector(SongNote(60, 0, 19200, 0)))), 80, 4, 480)

  test("a shifted loop keeps its length") {
    assertEquals(LoopRange.shifted(LoopRange(1920, 5760), 3840, song), LoopRange(5760, 9600))
    assertEquals(LoopRange.shifted(LoopRange(5760, 9600), -3840, song), LoopRange(1920, 5760))
  }

  test("it stops at the ends of the song instead of shrinking") {
    assertEquals(LoopRange.shifted(LoopRange(1920, 5760), -10000, song), LoopRange(0, 3840))
    assertEquals(LoopRange.shifted(LoopRange(13440, 17280), 10000, song), LoopRange(15360, 19200))
  }

  test("the whole song cannot move") {
    assertEquals(LoopRange.shifted(LoopRange.full(song), 1920, song), LoopRange.full(song))
  }
}

class DefaultCoverSuite extends munit.FunSuite {
  test("the default cover is an SVG data URI, the same for one title, and has no markup from the title") {
    val uri = DefaultCover.dataUri("Moon <script>")
    assert(uri.startsWith("data:image/svg+xml,<svg"))
    assertEquals(uri, DefaultCover.dataUri("Moon <script>"))
    assert(!uri.contains("script"))
    assert(!uri.contains("#"), "a raw # would end the data URI")
  }

  test("titles get different tints") {
    assert(Set("a", "b", "c", "d", "e", "f", "g").map(DefaultCover.svg).size > 1)
  }
}

class BarSnapSuite extends munit.FunSuite {
  // 4/4 at 480 ppq: a bar is 1920 ticks, a beat 480; 10 bars long.
  private val song = Song(480, Vector(SongTrack(0, "t", Vector(SongNote(60, 0, 19200, 0)))), 120, 4, 480)

  test("a drag selects whole bars, in either direction") {
    assertEquals(LoopRange.wholeBars(2500, 5000, song), LoopRange(1920, 5760))
    assertEquals(LoopRange.wholeBars(5000, 2500, song), LoopRange(1920, 5760))
    assertEquals(LoopRange.wholeBars(2500, 2600, song), LoopRange(1920, 3840))
  }

  test("a handle snaps to the nearest bar line, and to the end of the song near it") {
    assertEquals(LoopRange.nearestBar(2800, song), 1920)
    assertEquals(LoopRange.nearestBar(3000, song), 3840)
    assertEquals(LoopRange.nearestBar(19100, song), 19200)
  }

  test("nudging moves one end by bars and keeps a beat between them") {
    val r = LoopRange(1920, 5760)
    assertEquals(LoopRange.nudgeStart(r, -1, song), LoopRange(0, 5760))
    assertEquals(LoopRange.nudgeStart(r, 1, song), LoopRange(3840, 5760))
    assertEquals(LoopRange.nudgeStart(r, 5, song), LoopRange(5280, 5760))
    assertEquals(LoopRange.nudgeEnd(r, 1, song), LoopRange(1920, 7680))
    assertEquals(LoopRange.nudgeEnd(r, -5, song), LoopRange(1920, 2400))
    assertEquals(LoopRange.nudgeEnd(r, 50, song), LoopRange(1920, 19200))
  }
}

class SavedSettingsSuite extends munit.FunSuite {
  test("a settings file applies to the same content only, and trusts the name without a hash") {
    assert(SavedSettings.applies(Some("a"), Some("a")))
    assert(!SavedSettings.applies(Some("a"), Some("b")))
    assert(SavedSettings.applies(None, Some("b")))
    assert(SavedSettings.applies(Some("a"), None))
  }

  test("saved text round-trips and drops anything that is not a setting") {
    val text = SavedSettings.render(Vector("bpm" -> "90", "from" -> "5.1", "to" -> "9.1"))
    assertEquals(text, "bpm=90&from=5.1&to=9.1")
    assertEquals(SavedSettings.parse(text), Map("bpm" -> "90", "from" -> "5.1", "to" -> "9.1"))
    assertEquals(SavedSettings.parse("evil=1&bpm=70&junk&easy=1"), Map("bpm" -> "70", "easy" -> "1"))
    assertEquals(SavedSettings.parse(""), Map.empty[String, String])
  }

  test("the browser remembers the latest songs only") {
    val (index, dropped) = SavedSettings.touch(Vector("a", "b", "c"), "c", 3)
    assertEquals(index, Vector("c", "a", "b"))
    assertEquals(dropped, Vector.empty[String])
    val (index2, dropped2) = SavedSettings.touch(Vector("a", "b", "c"), "d", 3)
    assertEquals(index2, Vector("d", "a", "b"))
    assertEquals(dropped2, Vector("c"))
  }

  test("the settings file name follows the song") {
    assertEquals(LibraryScan.settingsName("Moonlight Sonata.mid"), "Moonlight Sonata.settings.json")
  }
}

class LoopStepsSuite extends munit.FunSuite {
  // 4/4 at 480 ppq: a bar is 1920 ticks. 16 bars long.
  private val bar = 1920
  private val song = Song(480, Vector(SongTrack(0, "t", Vector(SongNote(60, 0, 16 * bar, 0)))), 120, 4, 480)
  private def bars(a: Int, b: Int) = LoopRange((a - 1) * bar, b * bar)

  test("a song opens on its first four bars, or whole when it is short") {
    assertEquals(LoopRange.opening(song), bars(1, 4))
    val short = Song(480, Vector(SongTrack(0, "t", Vector(SongNote(60, 0, 3 * bar, 0)))), 120, 4, 480)
    assertEquals(LoopRange.opening(short), LoopRange.full(short))
  }

  test("neighbours keep the length and stop at the edges") {
    assertEquals(LoopRange.neighbour(bars(1, 4), 1, song), Some(bars(5, 8)))
    assertEquals(LoopRange.neighbour(bars(5, 8), -1, song), Some(bars(1, 4)))
    assertEquals(LoopRange.neighbour(bars(1, 4), -1, song), None)
    assertEquals(LoopRange.neighbour(bars(13, 16), 1, song), None)
  }

  test("half keeps the first half, in bars, then in beats") {
    assertEquals(LoopRange.half(bars(9, 16), song), Some(bars(9, 12)))
    assertEquals(LoopRange.half(bars(1, 4), song), Some(bars(1, 2)))
    assertEquals(LoopRange.half(bars(1, 2), song), Some(LoopRange(0, bar)))
    assertEquals(LoopRange.half(bars(1, 1), song), Some(LoopRange(0, 2 * 480)))
    assertEquals(LoopRange.half(LoopRange(0, 480), song), None)
  }

  test("double keeps the start and grows to the right, up to the end of the song") {
    assertEquals(LoopRange.doubled(bars(9, 12), song), Some(bars(9, 16)))
    assertEquals(LoopRange.doubled(bars(5, 8), song), Some(bars(5, 12)))
    assertEquals(LoopRange.doubled(bars(2, 3), song), Some(bars(2, 5)))
    assertEquals(LoopRange.doubled(bars(1, 16), song), None)
    assertEquals(LoopRange.doubled(bars(13, 16), song), None) // at the end: never goes left
    assertEquals(LoopRange.doubled(bars(9, 16), song), None)
    assertEquals(LoopRange.doubled(bars(7, 12), song), Some(bars(7, 16))) // clamped at the end
  }

  test("the practice sequence: first four bars, next, double, double") {
    val s1 = bars(1, 4)
    val s2 = LoopRange.neighbour(s1, 1, song).get
    assertEquals(s2, bars(5, 8))
    val s3 = LoopRange.doubled(s2, song).get
    assertEquals(s3, bars(5, 12))
    assertEquals(LoopRange.doubled(s3, song), Some(bars(5, 16)))
  }

  test("a loop is described the way it is said") {
    assertEquals(Bars.describe(0, 4 * bar, song), "bars 1 to 4")
    assertEquals(Bars.describe(bar, 2 * bar, song), "bar 2")
    assertEquals(Bars.describe(0, 480 + bar, song), "1.1 to 2.2")
    assertEquals(Bars.describe(0, song.lengthTicks, song), "bars 1 to 16")
  }
}

class TempoAndMeterChangeSuite extends munit.FunSuite {

  // 480 ppq: 4/4 for two bars, then 3/4; 120 bpm for the first bar, then 60. The last note ends inside bar 4.
  private val song = Song.of(
    480,
    Vector(SongTrack(0, "A", Vector(SongNote(60, 0, 6000, 0)))),
    TempoMap.of(480, Vector(TempoChange(0, 120), TempoChange(1920, 60))),
    MeterMap.of(480, Vector(MeterChange(0, 4, 480), MeterChange(3840, 3, 480)))
  )

  test("bar numbers and positions follow the time signature") {
    assertEquals(song.lengthTicks, 6720)
    assertEquals(Bars.format(5280 + 480, song), "4.2")
    assertEquals(Bars.parse("3.3", song), Some(3840 + 960))
    assertEquals(Bars.parse("3.4", song), None) // three beats in a 3/4 bar
    assertEquals(Bars.parse("2.4", song), Some(1920 + 1440))
    assertEquals(Bars.describe(3840, 6720, song), "bars 3 to 4")
    assertEquals(Bars.describe(0, 3840, song), "bars 1 to 2")
  }

  test("loops move and snap by the bars of the signature they are in") {
    assertEquals(LoopRange.opening(song), LoopRange(0, 6720)) // four bars of 4/4, 4/4, 3/4, 3/4 is the whole song
    assertEquals(LoopRange.wholeBars(4000, 6000, song), LoopRange(3840, 6720))
    assertEquals(LoopRange.nudgeEnd(LoopRange(0, 3840), 1, song), LoopRange(0, 5280))
    assertEquals(LoopRange.nudgeStart(LoopRange(0, 6720), 2, song), LoopRange(3840, 6720))
    assertEquals(LoopRange.half(LoopRange(0, 5280), song), Some(LoopRange(0, 1920)))
    assertEquals(LoopRange.half(LoopRange(1920, 5280), song), Some(LoopRange(1920, 3840)))
    assertEquals(LoopRange.nearestBar(5000, song), 5280)
    assertEquals(LoopRange.clamp(3500, 3900, song), LoopRange(3360, 3840))
  }

  test("time follows the tempo changes and the speed percent") {
    // Four beats at 120 bpm are 2 s, then four beats at 60 bpm are 4 s.
    assertEquals(Bars.formatTime(3840, song, 100), "0:06")
    assertEquals(Bars.formatTime(3840, song, 50), "0:12")
    assertEquals(Bars.tempoLabel(120, 100), "♩=120")
    assertEquals(Bars.tempoLabel(120, 50), "♩=120 · 50% = 60")
  }
}
