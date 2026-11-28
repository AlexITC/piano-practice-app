package sightreading.shared

class NoteNamesSuite extends munit.FunSuite {

  private val naturals = List(60, 62, 64, 65, 67, 69, 71)

  test("English naturals") {
    assertEquals(naturals.map(NoteNames.name(_, NoteLanguage.English)), List("C4", "D4", "E4", "F4", "G4", "A4", "B4"))
  }

  test("Spanish naturals are fixed-do") {
    assertEquals(naturals.map(NoteNames.name(_, NoteLanguage.Spanish)), List("Do4", "Re4", "Mi4", "Fa4", "Sol4", "La4", "Si4"))
  }

  test("sharps use #") {
    assertEquals(NoteNames.name(61, NoteLanguage.English), "C#4")
    assertEquals(NoteNames.name(70, NoteLanguage.English), "A#4")
    assertEquals(NoteNames.name(61, NoteLanguage.Spanish), "Do#4")
    assertEquals(NoteNames.name(70, NoteLanguage.Spanish), "La#4")
    assertEquals(NoteNames.name(66, NoteLanguage.Spanish), "Fa#4")
  }

  test("octave numbers are kept") {
    assertEquals(NoteNames.name(41, NoteLanguage.English), "F2")
    assertEquals(NoteNames.name(41, NoteLanguage.Spanish), "Fa2")
    assertEquals(NoteNames.name(0, NoteLanguage.Spanish), "Do-1")
    assertEquals(NoteNames.name(127, NoteLanguage.English), "G9")
  }

  test("every pitch has a name in both languages") {
    NoteLanguage.values.foreach { l =>
      assert((0 to 127).forall(p => NoteNames.name(p, l).nonEmpty && !NoteNames.name(p, l).contains("?")))
    }
  }
}
