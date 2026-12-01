package sightreading.shared

class StoredSettingsSuite extends munit.FunSuite {

  test("valid hand names are parsed") {
    assertEquals(StoredSettings.parseHand(Some("Left")), Hand.Left)
    assertEquals(StoredSettings.parseHand(Some("Right")), Hand.Right)
    assertEquals(StoredSettings.parseHand(Some("Both")), Hand.Both)
  }

  test("missing or invalid hand falls back to Right") {
    List(None, Some(""), Some("right"), Some("Both "), Some("xyz"), Some("\u0000"), Some("Left" * 1000)).foreach { raw =>
      assertEquals(StoredSettings.parseHand(raw), Hand.Right, s"for $raw")
    }
  }

  test("hand round-trips") {
    Hand.values.foreach { h =>
      assertEquals(StoredSettings.parseHand(Some(StoredSettings.encodeHand(h))), h)
    }
  }

  test("valid languages are parsed") {
    assertEquals(StoredSettings.parseLanguage(Some("English")), NoteLanguage.English)
    assertEquals(StoredSettings.parseLanguage(Some("Spanish")), NoteLanguage.Spanish)
  }

  test("missing or invalid language falls back to English") {
    List(None, Some(""), Some("spanish"), Some("Spanish "), Some("xyz"), Some("\u0000"), Some("Spanish" * 1000)).foreach { raw =>
      assertEquals(StoredSettings.parseLanguage(raw), NoteLanguage.English, s"for $raw")
    }
  }

  test("language round-trips") {
    NoteLanguage.values.foreach { l =>
      assertEquals(StoredSettings.parseLanguage(Some(StoredSettings.encodeLanguage(l))), l)
    }
  }

  test("muted is true only for the text true") {
    assert(StoredSettings.parseMuted(Some("true")))
    List(None, Some(""), Some("false"), Some("True"), Some("1"), Some("true ")).foreach { raw =>
      assert(!StoredSettings.parseMuted(raw), s"for $raw")
    }
    assert(StoredSettings.parseMuted(Some(StoredSettings.encodeMuted(true))))
    assert(!StoredSettings.parseMuted(Some(StoredSettings.encodeMuted(false))))
  }

  test("the piano sound is on unless stored as false") {
    assert(StoredSettings.parsePianoSamples(None))
    assert(StoredSettings.parsePianoSamples(Some("true")))
    assert(StoredSettings.parsePianoSamples(Some("junk")))
    assert(!StoredSettings.parsePianoSamples(Some("false")))
    assert(!StoredSettings.parsePianoSamples(Some(StoredSettings.encodePianoSamples(false))))
    assert(StoredSettings.parsePianoSamples(Some(StoredSettings.encodePianoSamples(true))))
  }

  test("stored literals and keys are pinned") {
    assertEquals(StoredSettings.HandKey, "sightreading.hand")
    assertEquals(StoredSettings.MutedKey, "sightreading.muted")
    assertEquals(Hand.values.toList.map(StoredSettings.encodeHand), List("Left", "Right", "Both"))
    assertEquals(StoredSettings.encodeMuted(true), "true")
    assertEquals(StoredSettings.encodeMuted(false), "false")
  }

  test("record parses only a non-negative integer") {
    assertEquals(StoredSettings.parseRecord(Some("0")), 0)
    assertEquals(StoredSettings.parseRecord(Some("42")), 42)
    assertEquals(StoredSettings.parseRecord(Some("2147483647")), Int.MaxValue)
    List(None, Some(""), Some("-1"), Some("abc"), Some("1.5"), Some("1e3"), Some(" 5"), Some("+5"),
      Some("2147483648"), Some("99999999999999999999")).foreach { raw =>
      assertEquals(StoredSettings.parseRecord(raw), 0, s"for $raw")
    }
  }

  test("record round-trips and keys are pinned") {
    assertEquals(StoredSettings.parseRecord(Some(StoredSettings.encodeRecord(137))), 137)
    assertEquals(StoredSettings.encodeRecord(0), "0")
    assertEquals(StoredSettings.RecordSingleKey, "sightreading.record.single")
    assertEquals(StoredSettings.RecordBothKey, "sightreading.record.both")
  }
}
