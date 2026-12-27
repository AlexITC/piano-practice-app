package sightreading.shared

class MidiFileSuite extends munit.FunSuite {

  private def be(n: Long, bytes: Int): Seq[Int] = (bytes - 1 to 0 by -1).map(i => ((n >> (8 * i)) & 0xff).toInt)
  private def ascii(s: String): Seq[Int] = s.map(_.toInt)

  private def track(events: Seq[Int]): Seq[Int] = ascii("MTrk") ++ be(events.size, 4) ++ events

  private def file(format: Int, division: Int, tracks: Seq[Seq[Int]]): Array[Byte] =
    (ascii("MThd") ++ be(6, 4) ++ be(format, 2) ++ be(tracks.size, 2) ++ be(division, 2) ++ tracks.flatMap(track)).map(_.toByte).toArray

  private def nameEvent(n: String) = Seq(0, 0xff, 0x03, n.length) ++ ascii(n)
  private def tempo(delta: Seq[Int], micros: Int) = delta ++ Seq(0xff, 0x51, 3) ++ be(micros, 3)
  private val end = Seq(0, 0xff, 0x2f, 0)

  test("reads notes, names and ppq from a format 1 file") {
    val conductor = tempo(Seq(0), 500000) ++ end
    val right = nameEvent("Right Hand") ++ Seq(0, 0x90, 60, 64, 120, 0x80, 60, 0, 0, 0x90, 64, 64, 120, 0x80, 64, 0) ++ end
    val left = nameEvent("Left Hand") ++ Seq(0, 0x91, 40, 64, 0x81, 0x70, 0x81, 40, 0) ++ end
    val song = MidiFile.parse(file(1, 480, Seq(conductor, right, left))).toOption.get
    assertEquals(song.ppq, 480)
    assertEquals(song.bpm, 120)
    assertEquals(song.tracks.map(_.name), Vector("Right Hand", "Left Hand"))
    assertEquals(song.tracks(0).notes, Vector(SongNote(60, 0, 120, 0), SongNote(64, 120, 240, 0)))
    assertEquals(song.tracks(1).notes, Vector(SongNote(40, 0, 240, 1)))
  }

  test("note-on with velocity 0 ends the note, and running status is honoured") {
    val t = Seq(0, 0x90, 60, 64, 100, 60, 0, 0, 62, 64, 50, 62, 0) ++ end
    val song = MidiFile.parse(file(0, 96, Seq(t))).toOption.get
    assertEquals(song.tracks.head.notes, Vector(SongNote(60, 0, 100, 0), SongNote(62, 100, 150, 0)))
  }

  test("a track that mixes channels is split per channel") {
    val t = nameEvent("Piano") ++ Seq(0, 0x90, 60, 64, 0, 0x91, 30, 64, 10, 0x80, 60, 0, 0, 0x81, 30, 0) ++ end
    val song = MidiFile.parse(file(0, 96, Seq(t))).toOption.get
    assertEquals(song.tracks.map(_.name), Vector("Piano (channel 1)", "Piano (channel 2)"))
  }

  test("a note that is never released ends with the track; unnamed tracks get a number") {
    val t = Seq(0, 0x90, 60, 64, 50, 0xff, 0x2f, 0)
    val song = MidiFile.parse(file(1, 96, Seq(t))).toOption.get
    assertEquals(song.tracks.head.name, "Track 1")
    assertEquals(song.tracks.head.notes, Vector(SongNote(60, 0, 50, 0)))
  }

  test("every tempo event is kept at its tick, the first one is the song's bpm, 120 without tempo events") {
    val conductor = tempo(Seq(0), 1000000) ++ tempo(Seq(0x82, 0x2c), 500000) ++ end // 60 bpm for 300 ticks, then 120
    val t = Seq(0, 0x90, 60, 64, 0x83, 0x00, 0x80, 60, 0) ++ end // delta 0x83 0x00 = 384; last tick 384
    val withTempo = MidiFile.parse(file(1, 96, Seq(conductor, t))).toOption.get
    assertEquals(withTempo.bpm, 60)
    assertEquals(withTempo.tempos.changes, Vector(TempoChange(0, 60), TempoChange(300, 120)))
    // 300 ticks of 96 per quarter at 60 bpm is 3.125 s, the other 84 ticks at 120 bpm are 0.4375 s.
    assertEqualsDouble(withTempo.tempos.secondsAt(384), 3.5625, 1e-9)
    assertEquals(MidiFile.parse(file(1, 96, Seq(t))).toOption.get.bpm, 120)
  }

  test("every time signature event is kept at its tick") {
    val changes = Seq(0, 0xff, 0x58, 4, 4, 2, 24, 8) ++ Seq(0x83, 0x00, 0xff, 0x58, 4, 3, 2, 24, 8) // 4/4, then 3/4 at tick 384
    val t = Seq(0, 0x90, 60, 64, 0x83, 0x00, 0x80, 60, 0) ++ end
    val song = MidiFile.parse(file(1, 96, Seq(changes ++ end, t))).toOption.get
    assertEquals(song.meters.changes, Vector(MeterChange(0, 4, 96), MeterChange(384, 3, 96)))
  }

  test("reads the first time signature, 4/4 when absent") {
    val sixEight = Seq(0, 0xff, 0x58, 4, 6, 3, 24, 8) ++ Seq(0, 0x90, 60, 64, 10, 0x80, 60, 0) ++ end
    val song = MidiFile.parse(file(1, 96, Seq(sixEight))).toOption.get
    assertEquals((song.beatsPerBar, song.beatTicks, song.barTicks), (6, 48, 288)) // eighth-note beats
    val plain = MidiFile.parse(file(1, 96, Seq(Seq(0, 0x90, 60, 64, 10, 0x80, 60, 0) ++ end))).toOption.get
    assertEquals((plain.beatsPerBar, plain.beatTicks), (4, 96))
  }

  test("rejects what is not a usable MIDI file") {
    assert(MidiFile.parse(Array[Byte](1, 2, 3)).isLeft)
    assert(MidiFile.parse(file(1, 0x8000 | 25, Seq(end))).isLeft) // SMPTE
    assert(MidiFile.parse(file(1, 96, Seq(end))).isLeft) // no notes
    assert(MidiFile.parse(file(1, 96, Seq(Seq(0, 0x90, 60)))).isLeft) // truncated
    assert(MidiFile.parse(new Array[Byte](MidiFile.MaxBytes + 1)).isLeft)
  }
}
