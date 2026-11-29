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

  test("wake lock is held for a minute after the last key") {
    assert(!WakeLockPolicy.shouldHold(None, 5.0))
    assert(WakeLockPolicy.shouldHold(Some(1000.0), 60999.0))
    assert(!WakeLockPolicy.shouldHold(Some(1000.0), 61000.0))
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
