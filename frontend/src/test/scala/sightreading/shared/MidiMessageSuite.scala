package sightreading.shared

class MidiMessageSuite extends munit.FunSuite {
  import PitchEvent.*

  test("note on with velocity is On") {
    assertEquals(MidiMessage.parse(Seq(0x90, 60, 100)), Some(On(60)))
  }

  test("note off is Off") {
    assertEquals(MidiMessage.parse(Seq(0x80, 60, 0)), Some(Off(60)))
    assertEquals(MidiMessage.parse(Seq(0x80, 60, 64)), Some(Off(60)))
  }

  test("note on with velocity 0 is Off") {
    assertEquals(MidiMessage.parse(Seq(0x90, 60, 0)), Some(Off(60)))
  }

  test("every channel works") {
    for (ch <- 0 to 15) {
      assertEquals(MidiMessage.parse(Seq(0x90 | ch, 64, 1)), Some(On(64)))
      assertEquals(MidiMessage.parse(Seq(0x80 | ch, 64, 1)), Some(Off(64)))
    }
  }

  test("boundary notes 0 and 127") {
    assertEquals(MidiMessage.parse(Seq(0x90, 0, 1)), Some(On(0)))
    assertEquals(MidiMessage.parse(Seq(0x90, 127, 1)), Some(On(127)))
  }

  test("played keeps the velocity and reads the sustain pedal") {
    assertEquals(MidiMessage.played(Seq(0x90, 60, 100)), Some(Played.NoteOn(60, 100)))
    assertEquals(MidiMessage.played(Seq(0x90, 60, 0)), Some(Played.NoteOff(60)))
    assertEquals(MidiMessage.played(Seq(0xb0, 64, 127)), Some(Played.Pedal(true)))
    assertEquals(MidiMessage.played(Seq(0xb3, 64, 63)), Some(Played.Pedal(false)))
    assertEquals(MidiMessage.played(Seq(0xb0, 7, 100)), None) // another controller
  }

  test("other messages are ignored") {
    assertEquals(MidiMessage.parse(Seq(0xb0, 64, 127)), None) // control change (sustain pedal)
    assertEquals(MidiMessage.parse(Seq(0xa0, 60, 50)), None) // polyphonic aftertouch
    assertEquals(MidiMessage.parse(Seq(0xe0, 0, 64)), None) // pitch bend
    assertEquals(MidiMessage.parse(Seq(0xc0, 5)), None) // program change
    assertEquals(MidiMessage.parse(Seq(0xf8)), None) // clock
    assertEquals(MidiMessage.parse(Seq(0xfe)), None) // active sensing
    assertEquals(MidiMessage.parse(Seq(0xf0, 0x7e, 0x7f, 0xf7)), None) // sysex
  }

  test("truncated or malformed input is ignored") {
    assertEquals(MidiMessage.parse(Nil), None)
    assertEquals(MidiMessage.parse(Seq(0x90)), None)
    assertEquals(MidiMessage.parse(Seq(0x90, 60)), None)
    assertEquals(MidiMessage.parse(Seq(0x90, 200, 100)), None) // data byte with the high bit set
    assertEquals(MidiMessage.parse(Seq(60, 60, 100)), None) // not a status byte
  }
}
