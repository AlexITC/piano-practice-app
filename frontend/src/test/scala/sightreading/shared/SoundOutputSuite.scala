package sightreading.shared

class SoundOutputSuite extends munit.FunSuite {

  private val piano = MidiDevice("1", "Digital Piano")
  private val synth = MidiDevice("2", "Other Synth")

  test("parse reads the four modes and falls back to the speakers") {
    assertEquals(SoundOutput.parse(Some("midi")), SoundOutput.Midi)
    assertEquals(SoundOutput.parse(Some("both")), SoundOutput.Both)
    assertEquals(SoundOutput.parse(Some("none")), SoundOutput.Silent)
    assertEquals(SoundOutput.parse(Some("speakers")), SoundOutput.Speakers)
    assertEquals(SoundOutput.parse(Some("MIDI ")), SoundOutput.Speakers)
    assertEquals(SoundOutput.parse(None), SoundOutput.Speakers)
  }

  test("which modes use the speakers and which the piano") {
    assertEquals(SoundOutput.values.toList.map(o => (o.speakers, o.midi)), List((true, false), (false, true), (true, true), (false, false)))
  }

  test("message bytes") {
    assertEquals(MidiOut.noteOn(60, 90), Vector(0x90, 60, 90))
    assertEquals(MidiOut.noteOn(60, 0), Vector(0x90, 60, 1)) // velocity 0 would be a note off
    assertEquals(MidiOut.noteOn(60, 200), Vector(0x90, 60, 127))
    assertEquals(MidiOut.noteOff(60), Vector(0x80, 60, 0))
    assertEquals(MidiOut.sustain(true), Vector(0xb0, 64, 127))
    assertEquals(MidiOut.sustain(false), Vector(0xb0, 64, 0))
    assertEquals(MidiOut.allNotesOff, Vector(0xb0, 123, 0))
  }

  test("what is sent is read back the same way by the input parser") {
    assertEquals(MidiMessage.played(MidiOut.noteOn(61, 77)), Some(Played.NoteOn(61, 77)))
    assertEquals(MidiMessage.played(MidiOut.noteOff(61)), Some(Played.NoteOff(61)))
    assertEquals(MidiMessage.played(MidiOut.sustain(true)), Some(Played.Pedal(true)))
  }

  test("the output is picked by the input's name, else the first") {
    assertEquals(MidiOut.choose(Some(" digital piano "), List(synth, piano), None), Some("1"))
    assertEquals(MidiOut.choose(Some("Unknown"), List(synth, piano), None), Some("2"))
    assertEquals(MidiOut.choose(None, List(synth, piano), None), Some("2"))
    assertEquals(MidiOut.choose(Some("Digital Piano"), Nil, None), None)
  }

  test("a picked output wins while it is there") {
    assertEquals(MidiOut.choose(Some("Digital Piano"), List(synth, piano), Some("2")), Some("2"))
    assertEquals(MidiOut.choose(Some("Digital Piano"), List(synth, piano), Some("gone")), Some("1"))
  }
}
