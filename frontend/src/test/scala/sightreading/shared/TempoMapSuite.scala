package sightreading.shared

class TempoMapSuite extends munit.FunSuite {

  // 100 ticks per quarter: 120 bpm for the first 400 ticks (2 s), then 60 bpm.
  private val map = TempoMap.of(100, Vector(TempoChange(0, 120), TempoChange(400, 60)))

  test("seconds sum the spans of each tempo") {
    assertEqualsDouble(map.secondsAt(0), 0.0, 1e-9)
    assertEqualsDouble(map.secondsAt(200), 1.0, 1e-9)
    assertEqualsDouble(map.secondsAt(400), 2.0, 1e-9)
    assertEqualsDouble(map.secondsAt(500), 3.0, 1e-9) // 100 ticks at 60 bpm is one second
  }

  test("the speed factor scales every section") {
    assertEqualsDouble(map.secondsAt(500, 0.5), 6.0, 1e-9)
    assertEqualsDouble(map.secondsAt(500, 2.0), 1.5, 1e-9)
  }

  test("ticks and seconds round trip with changes and a speed factor") {
    for (speed <- Seq(0.25, 0.5, 1.0, 1.5); tick <- Seq(0.0, 1.0, 399.0, 400.0, 401.0, 777.0, 5000.0)) {
      assertEqualsDouble(map.tickAt(map.secondsAt(tick, speed), speed), tick, 1e-6, s"speed $speed tick $tick")
    }
  }

  test("advancing from a tick crosses a change") {
    assertEqualsDouble(map.advance(300, 1.0, 1.0), 400 + 50.0, 1e-9) // 0.5 s to the change, then 0.5 s at 60 bpm
    assertEqualsDouble(map.advance(300, 2.0, 0.5), 450.0, 1e-9) // half speed: the same song seconds take twice as long
  }

  test("before the start and after the last change the nearest tempo goes on; the tempo at a tick") {
    assertEqualsDouble(map.secondsAt(-200), -1.0, 1e-9)
    assertEqualsDouble(map.tickAt(-1.0), -200.0, 1e-9)
    assertEquals((map.bpmAt(-5), map.bpmAt(399), map.bpmAt(400), map.bpmAt(9999)), (120.0, 120.0, 60.0, 60.0))
  }

  test("the lane layout keeps the first tempo's scale and is the tick itself for one tempo") {
    assertEqualsDouble(map.layout(400), 400.0, 1e-9)
    assertEqualsDouble(map.layout(500), 600.0, 1e-9) // the slower section is drawn twice as long
    assertEqualsDouble(map.unlayout(600), 500.0, 1e-9)
    val constant = TempoMap.of(100, Vector(TempoChange(0, 90)))
    assertEquals(constant.layout(123.0), 123.0)
  }

  test("changes are tidied: ordered, kept in range, repeats dropped, the first goes back to tick 0") {
    val tidy = TempoMap.of(100, Vector(TempoChange(800, 90), TempoChange(300, 500), TempoChange(900, 90), TempoChange(300, 10)))
    assertEquals(tidy.changes, Vector(TempoChange(0, 300), TempoChange(800, 90)))
    assertEquals(TempoMap.of(100, Vector.empty).changes, Vector(TempoChange(0, 120)))
  }
}

class MeterMapSuite extends munit.FunSuite {

  // 4/4 for 2 bars (3840 ticks at 480 per quarter), then 3/4 from tick 3840.
  private val meters = MeterMap.of(480, Vector(MeterChange(0, 4, 480), MeterChange(3840, 3, 480)))

  test("bars are numbered across a change") {
    assertEquals((0 to 4).map(meters.barStart), Vector(0, 1920, 3840, 5280, 6720))
    assertEquals(Vector(0, 1919, 1920, 3839, 3840, 5279, 5280).map(meters.barOf), Vector(0, 0, 1, 1, 2, 2, 3))
  }

  test("beats follow the bar they are in") {
    assertEquals(meters.beatInBar(3840 + 480 * 2), 2)
    assertEquals(meters.beatsPerBarAt(5000), 3)
    assertEquals(meters.isBarLine(5280), true)
    assertEquals(meters.isBarLine(5000), false)
    assertEquals(meters.nearestBar(5000), 5280)
    assertEquals(meters.beatAfter(3840), 4320)
    assertEquals(meters.beatBefore(3840), 3360)
  }

  test("a bar cut short by the next change still counts, and the lengths round up to a bar line") {
    val cut = MeterMap.of(100, Vector(MeterChange(0, 4, 100), MeterChange(500, 3, 100)))
    assertEquals(cut.barStart(1), 400)
    assertEquals(cut.barStart(2), 500) // the 4/4 bar that starts at 400 ends where 3/4 begins
    assertEquals(cut.barOf(500), 2)
    assertEquals(meters.ceilBar(5300), 6720)
    assertEquals(meters.ceilBar(0), 1920)
  }

  test("moving by bars and beats crosses a change") {
    assertEquals(meters.moveBars(1920 + 480, 1), 3840 + 480)
    assertEquals(meters.moveBars(3840, -1), 1920)
    assertEquals(meters.moveBeats(3840 - 480, 2), 3840 + 480)
    assertEquals(meters.moveBars(10, -3), 10) // never before the start; the offset in the bar is kept
  }

  test("repeated signatures are dropped and a missing one is 4/4") {
    assertEquals(MeterMap.of(96, Vector(MeterChange(0, 3, 96), MeterChange(960, 3, 96))).changes, Vector(MeterChange(0, 3, 96)))
    assertEquals(MeterMap.of(96, Vector.empty).changes, Vector(MeterChange(0, 4, 96)))
  }
}
