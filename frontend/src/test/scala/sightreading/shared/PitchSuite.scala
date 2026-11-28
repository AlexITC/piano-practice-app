package sightreading.shared

class PitchSuite extends munit.FunSuite {

  test("A4 is 440 Hz") {
    assertEqualsDouble(Pitch.frequency(69), 440.0, 1e-9)
  }

  test("middle C is about 261.63 Hz") {
    assertEqualsDouble(Pitch.frequency(60), 261.6256, 1e-3)
  }

  test("an octave doubles the frequency") {
    assertEqualsDouble(Pitch.frequency(81), 2 * Pitch.frequency(69), 1e-9)
    assertEqualsDouble(Pitch.frequency(48), Pitch.frequency(60) / 2, 1e-9)
  }

  test("low keyboard notes stay positive and ordered") {
    assert(Pitch.frequency(41) > 0)
    assert(Pitch.frequency(41) < Pitch.frequency(42))
  }
}
