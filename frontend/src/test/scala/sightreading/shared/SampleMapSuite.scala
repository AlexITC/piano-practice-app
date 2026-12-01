package sightreading.shared

class SampleMapSuite extends munit.FunSuite {

  test("there is a recording every three semitones from A0 to C8") {
    assertEquals(SampleMap.roots.size, 30)
    assertEquals(SampleMap.roots.head, 21)
    assertEquals(SampleMap.roots.last, 108)
    assert(SampleMap.roots.zip(SampleMap.roots.tail).forall((a, b) => b - a == 3))
  }

  test("a key plays the nearest recording") {
    assertEquals(SampleMap.rootFor(21), 21)
    assertEquals(SampleMap.rootFor(22), 21)
    assertEquals(SampleMap.rootFor(23), 24)
    assertEquals(SampleMap.rootFor(60), 60)
    assertEquals(SampleMap.rootFor(108), 108)
    assert((21 to 108).forall(p => SampleMap.roots.contains(SampleMap.rootFor(p)) && math.abs(SampleMap.rootFor(p) - p) <= 1))
  }

  test("keys outside the piano use its ends") {
    assertEquals(SampleMap.rootFor(10), 21)
    assertEquals(SampleMap.rootFor(120), 108)
  }

  test("file names follow the recordings") {
    assertEquals(SampleMap.roots.map(SampleMap.fileName).take(5), Vector("A0.mp3", "C1.mp3", "Ds1.mp3", "Fs1.mp3", "A1.mp3"))
    assertEquals(SampleMap.fileName(60), "C4.mp3")
    assertEquals(SampleMap.fileName(108), "C8.mp3")
    assertEquals(SampleMap.roots.map(SampleMap.fileName).distinct.size, 30)
  }

  test("a key a semitone up plays one semitone faster") {
    assertEqualsDouble(SampleMap.rate(60, 60), 1.0, 1e-9)
    assertEqualsDouble(SampleMap.rate(72, 60), 2.0, 1e-9)
    assertEqualsDouble(SampleMap.rate(61, 60), math.pow(2.0, 1.0 / 12.0), 1e-9)
    assert(SampleMap.rate(59, 60) < 1.0)
  }

  test("a stronger key is louder and brighter, within bounds") {
    val gains = (1 to 127).map(Velocity.gain)
    assert(gains.zip(gains.tail).forall((a, b) => a < b))
    assert(gains.head >= 0.1 && gains.last <= 1.0)
    val cutoffs = (1 to 127).map(Velocity.cutoffHz)
    assert(cutoffs.zip(cutoffs.tail).forall((a, b) => a < b))
    assert(cutoffs.last < 22000.0)
    assertEquals(Velocity.gain(0), Velocity.gain(1))
    assertEquals(Velocity.gain(200), Velocity.gain(127))
  }
}
