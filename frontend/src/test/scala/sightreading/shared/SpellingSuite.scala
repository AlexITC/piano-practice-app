package sightreading.shared

class SpellingSuite extends munit.FunSuite {

  test("natural notes C4..G5 spell as VexFlow keys") {
    val expected = List("c/4", "d/4", "e/4", "f/4", "g/4", "a/4", "b/4", "c/5", "d/5", "e/5", "f/5", "g/5")
    val naturals = (60 to 79).filter(p => Set(0, 2, 4, 5, 7, 9, 11)(p % 12))
    assertEquals(naturals.map(Spelling.key).toList, expected)
  }

  test("low notes use the right octave") {
    assertEquals(Spelling.key(41), "f/2")
  }

  test("accidentals are rejected") {
    intercept[IllegalArgumentException](Spelling.key(61))
  }
}
