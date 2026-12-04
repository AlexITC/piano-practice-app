package sightreading.shared

class HandSplitSuite extends munit.FunSuite {

  private def song(notes: SongNote*) = Song(480, Vector(SongTrack(0, "Piano", notes.toVector)), 100, 4, 480)

  test("a single track becomes right hand (pitch and above) then left hand") {
    val s = HandSplit(song(SongNote(72, 0, 480, 0), SongNote(48, 0, 480, 0), SongNote(60, 480, 960, 0)), Some(60))
    assertEquals(s.tracks.map(_.name), Vector("Right hand", "Left hand"))
    assertEquals(s.tracks(0).notes.map(n => (n.pitch, n.track)), Vector((72, 0), (60, 0)))
    assertEquals(s.tracks(1).notes.map(n => (n.pitch, n.track)), Vector((48, 1)))
  }

  test("no split, several tracks, or an empty hand leave the song as it is") {
    val one = song(SongNote(72, 0, 480, 0), SongNote(48, 0, 480, 0))
    assertEquals(HandSplit(one, None), one)
    assertEquals(HandSplit(one, Some(100)), one)
    val two = one.copy(tracks = one.tracks ++ one.tracks)
    assertEquals(HandSplit(two, Some(60)), two)
  }
}
