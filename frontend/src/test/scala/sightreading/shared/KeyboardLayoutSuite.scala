package sightreading.shared

class KeyboardLayoutSuite extends munit.FunSuite {

  private val d = PracticeSettings.default

  test("range per hand with defaults") {
    assertEquals(KeyboardLayout.range(d.copy(hand = Hand.Right)), PitchRange(60, 79))
    assertEquals(KeyboardLayout.range(d.copy(hand = Hand.Left)), PitchRange(41, 60))
    assertEquals(KeyboardLayout.range(d.copy(hand = Hand.Both)), PitchRange(41, 79))
  }

  test("whiteKeys counts") {
    assertEquals(KeyboardLayout.whiteKeys(PitchRange(60, 79)).size, 12)
    assertEquals(KeyboardLayout.whiteKeys(PitchRange(41, 79)).size, 23)
  }

  test("whiteKeys are ascending naturals") {
    val w = KeyboardLayout.whiteKeys(PitchRange(41, 79))
    assertEquals(w, w.sorted)
    assert(w.forall(p => NoteGenerator.naturalPitchClasses(p % 12)))
  }

  private val right = PitchRange(60, 79)
  private val both = PitchRange(41, 79)

  test("assign is injective and covers every white key of the widest default range") {
    val m = KeyboardLayout.assign(both)
    assertEquals(m.size, m.values.toSet.size)
    assert(KeyboardLayout.whiteKeys(both).forall(m.values.toSet))
  }

  test("both-hands range: all 23 whites mapped, exactly F#5 unmapped") {
    val m = KeyboardLayout.assign(both)
    val mapped = m.values.toSet
    val all = KeyboardLayout.keys(both).map(_.pitch)
    assertEquals(all.filterNot(mapped), Vector(78))
  }

  test("explicit mapping from middle C") {
    val m = KeyboardLayout.assign(right)
    assertEquals(m("KeyZ"), 60)
    assertEquals(m("KeyS"), 61)
    assertEquals(m("KeyX"), 62)
    assertEquals(m("KeyD"), 63)
    assertEquals(m("KeyC"), 64)
    assertEquals(m("KeyV"), 65)
    assertEquals(m("KeyG"), 66)
  }

  test("assign leaves extra keys click-only") {
    val m = KeyboardLayout.assign(PitchRange(0, 127))
    val whites = m.values.count(p => NoteGenerator.naturalPitchClasses(p % 12))
    // Every white code is used; black codes only where a black key exists (not at E-F or B-C): 15 of the first 21 slots.
    assertEquals(whites, KeyboardLayout.whiteCodes.size)
    assertEquals(m.size - whites, 15)
    assertEquals(m.size, m.values.toSet.size)
  }

  test("computer keys are distinct across white and black tables, labels unique") {
    val all = KeyboardLayout.whiteCodes ++ KeyboardLayout.blackCodes
    assertEquals(all.distinct.size, all.size)
    val labels = all.map(KeyboardLayout.label)
    assertEquals(labels.distinct.size, labels.size)
    assertEquals(KeyboardLayout.label("KeyZ"), "Z")
    assertEquals(KeyboardLayout.label("Semicolon"), ";")
    assertEquals(KeyboardLayout.label("Digit2"), "2")
    assertEquals(KeyboardLayout.label("Minus"), "-")
    assertEquals(KeyboardLayout.label("Equal"), "=")
    assertEquals(KeyboardLayout.label("BracketLeft"), "[")
    assertEquals(KeyboardLayout.label("BracketRight"), "]")
    assertEquals(KeyboardLayout.label("Backslash"), "\\")
    assertEquals(KeyboardLayout.label("Quote"), "'")
  }

  test("black key counts") {
    assertEquals(KeyboardLayout.blackKeys(right), Vector(61, 63, 66, 68, 70, 73, 75, 78))
    assertEquals(KeyboardLayout.blackKeys(both).size, 16)
    assertEquals(KeyboardLayout.keys(both).size, 39)
  }

  test("black keys sit between two whites, never at E-F or B-C, never as a half key") {
    val ks = KeyboardLayout.keys(both)
    val pitches = ks.map(_.pitch).toSet
    ks.filter(_.isBlack).foreach { k =>
      assert(pitches(k.pitch - 1) && pitches(k.pitch + 1))
      assert(!Set(4, 11)(k.pitch % 12))
    }
    assertEquals(KeyboardLayout.keys(PitchRange(60, 61)).map(_.pitch), Vector(60))
    assert(!KeyboardLayout.keys(right).exists(_.pitch == 80))
    assertEquals(ks, ks.sortBy(_.pitch))
  }

  test("positions are within the keyboard and black keys are centred on a boundary") {
    val n = KeyboardLayout.whiteCount(both)
    assertEquals(n, 23)
    KeyboardLayout.keys(both).foreach { k =>
      val l = KeyboardLayout.leftPercent(k, n)
      val w = KeyboardLayout.widthPercent(k, n)
      assert(l >= 0 && l + w <= 100.0001, s"${k.pitch}: $l + $w")
      if (k.isBlack) assertEqualsDouble(l + w / 2, (k.slot + 1).toDouble / n * 100, 1e-9)
    }
    val k = KeyboardLayout.Key(61, isBlack = true, slot = 0)
    assertEqualsDouble(KeyboardLayout.leftPercent(k, 20) * 2, KeyboardLayout.leftPercent(k, 10), 1e-9)
  }

  test("default ranges start and end on white keys") {
    Seq(PitchRange(60, 79), PitchRange(41, 60), PitchRange(41, 79)).foreach { r =>
      assert(NoteGenerator.naturalPitchClasses(r.low % 12))
      assert(NoteGenerator.naturalPitchClasses(r.high % 12))
    }
  }

  test("black neighbours of white keys follow the drawn black keys") {
    val r = PitchRange(60, 79)
    assertEquals((KeyboardLayout.hasBlackBelow(65, r), KeyboardLayout.hasBlackAbove(65, r)), (false, true))
    assertEquals((KeyboardLayout.hasBlackBelow(64, r), KeyboardLayout.hasBlackAbove(64, r)), (true, false))
    assertEquals((KeyboardLayout.hasBlackBelow(62, r), KeyboardLayout.hasBlackAbove(62, r)), (true, true))
    assertEquals((KeyboardLayout.hasBlackBelow(60, r), KeyboardLayout.hasBlackAbove(60, r)), (false, true))
    assertEquals((KeyboardLayout.hasBlackBelow(79, r), KeyboardLayout.hasBlackAbove(79, r)), (true, false))
    // The black key at 61 is not drawn when its lower white neighbour is out of range.
    val edge = PitchRange(62, 72)
    assert(!KeyboardLayout.hasBlackBelow(62, edge))
    // A black key beyond the top edge is not drawn either.
    assert(!KeyboardLayout.hasBlackAbove(65, PitchRange(60, 65)))
  }

  test("FullRange is F2 - G5 with 23 white keys, whatever the hand") {
    assertEquals(KeyboardLayout.FullRange, PitchRange(41, 79))
    assertEquals(KeyboardLayout.whiteCount(KeyboardLayout.FullRange), 23)
    assertEquals(KeyboardLayout.FullRange, KeyboardLayout.range(PracticeSettings.default.copy(hand = Hand.Both)))
  }

  test("content width: 23 white keys at 40 px is 920 px") {
    assertEquals(sightreading.frontend.ui.Layout.ContentWidthPx, 920)
  }
}
