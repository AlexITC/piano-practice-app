package sightreading.shared

class TakeSuite extends munit.FunSuite {
  import Played.*

  private def record(ignoring: Set[Int], steps: (Double, Played)*): Recorder =
    steps.foldLeft(Recorder(ignoring))((r, s) => r.add(s._2, s._1))

  test("a take starts at the first key, so waiting before it costs nothing") {
    val r = record(Set.empty, 1000.0 -> NoteOn(60, 90), 1500.0 -> NoteOff(60))
    val take = r.finish(9000.0).get
    assertEquals(take.events.map(_.ms), Vector(0.0, 500.0))
    assertEquals(take.lengthMs, 500.0) // the silence before stopping is not kept
  }

  test("nothing played is no take; a release or pedal before any key is ignored") {
    assertEquals(Recorder(Set.empty).finish(100.0), None)
    assertEquals(record(Set.empty, 10.0 -> NoteOff(60), 20.0 -> Pedal(true)).finish(100.0), None)
  }

  test("the control keys are left out, so the start and stop chords are not in the take") {
    val ignoring = ControlKeys.Zone
    val r = record(ignoring, 0.0 -> NoteOn(105, 80), 5.0 -> NoteOn(60, 80), 100.0 -> NoteOff(60), 120.0 -> NoteOff(105))
    assertEquals(r.finish(200.0).get.events.map(_.played), Vector(NoteOn(60, 80), NoteOff(60)))
  }

  test("keys and the pedal still down when it stops are released at the stop") {
    val r = record(Set.empty, 0.0 -> NoteOn(60, 70), 100.0 -> Pedal(true), 200.0 -> NoteOn(64, 70))
    val take = r.finish(1000.0).get
    assertEquals(take.events.takeRight(3).map(_.played), Vector(NoteOff(60), NoteOff(64), Pedal(false)))
    assertEquals(take.lengthMs, 1000.0)
  }

  test("repeated pedal states and releases of keys that were never down add nothing") {
    val r = record(Set.empty, 0.0 -> NoteOn(60, 70), 10.0 -> Pedal(true), 20.0 -> Pedal(true), 30.0 -> NoteOff(61))
    assertEquals(r.events.size, 2)
  }

  test("a recording stops growing when it is full") {
    val full = Recorder(Set.empty, events = Vector.fill(Recorder.MaxEvents)(TakeEvent(0.0, NoteOff(60))), startedAt = Some(0.0))
    assert(full.isFull)
    assertEquals(full.add(NoteOn(60, 1), 5.0), full)
  }

  test("lengths read as minutes and seconds") {
    assertEquals(Take.formatLength(0.0), "0:00")
    assertEquals(Take.formatLength(7999.0), "0:07")
    assertEquals(Take.formatLength(750_000.0), "12:30")
  }

  test("the file name carries the date and time") {
    assertEquals(Take.fileName(2026, 1, 5, 9, 3, 7), "take-20260105-090307.mid")
  }

  test("a written take reads back as the same notes, at the tempo it was written with") {
    val take = record(Set.empty, 0.0 -> NoteOn(60, 90), 500.0 -> NoteOff(60), 500.0 -> NoteOn(64, 50), 1500.0 -> NoteOff(64)).finish(2000.0).get
    val bytes = MidiWriter.write(take, 120, 3, 480)
    val song = MidiFile.parse(bytes).toOption.get
    assertEquals(song.bpm, 120)
    assertEquals(song.beatsPerBar, 3)
    assertEquals(song.beatTicks, 480)
    val notes = song.tracks.flatMap(_.notes)
    // 120 bpm and 480 ticks per beat: one second is 960 ticks.
    assertEquals(notes.map(n => (n.pitch, n.start, n.end)), Vector((60, 0, 480), (64, 480, 1440)))
  }

  test("a repeated key is released before it is struck again at the same moment") {
    val take = Take(Vector(
      TakeEvent(0.0, NoteOn(60, 80)), TakeEvent(500.0, NoteOn(60, 80)), TakeEvent(500.0, NoteOff(60)), TakeEvent(900.0, NoteOff(60))
    ))
    val notes = MidiFile.parse(MidiWriter.write(take, 120, 4, 480)).toOption.get.tracks.flatMap(_.notes)
    assertEquals(notes.size, 2)
  }

  test("the pedal and velocity are written") {
    val take = Take(Vector(TakeEvent(0.0, Pedal(true)), TakeEvent(0.0, NoteOn(60, 33)), TakeEvent(100.0, NoteOff(60)), TakeEvent(100.0, Pedal(false))))
    val bytes = MidiWriter.write(take, 120, 4, 480).map(_ & 0xff).toVector
    assert(bytes.containsSlice(Vector(0xb0, 64, 127)))
    assert(bytes.containsSlice(Vector(0x90, 60, 33)))
    assert(bytes.containsSlice(Vector(0xb0, 64, 0)))
  }

  test("long gaps are written as multi-byte delta times") {
    val take = Take(Vector(TakeEvent(0.0, NoteOn(60, 80)), TakeEvent(600_000.0, NoteOff(60))))
    val notes = MidiFile.parse(MidiWriter.write(take, 100, 4, 480)).toOption.get.tracks.flatMap(_.notes)
    assertEquals(notes.map(_.end), Vector(480_000)) // 10 minutes at 100 bpm
  }
}
