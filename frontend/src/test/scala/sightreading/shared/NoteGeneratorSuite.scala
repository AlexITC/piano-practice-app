package sightreading.shared

import scala.util.Random

class NoteGeneratorSuite extends munit.FunSuite {

  private val naturals = Set(0, 2, 4, 5, 7, 9, 11)

  test("right hand only produces right-hand natural notes inside the range") {
    val s     = PracticeSettings.default.copy(hand = Hand.Right)
    val steps = NoteGenerator.stream(s, new Random(1)).take(500).toList
    assert(steps.forall(_.left.isEmpty))
    assert(steps.forall(st => st.right.exists(p => p >= s.rightRange.low && p <= s.rightRange.high && naturals(p % 12))))
  }

  test("left hand only produces left-hand notes") {
    val s     = PracticeSettings.default.copy(hand = Hand.Left)
    val steps = NoteGenerator.stream(s, new Random(2)).take(500).toList
    assert(steps.forall(_.right.isEmpty))
    assert(steps.forall(st => st.left.exists(p => p >= s.leftRange.low && p <= s.leftRange.high)))
  }

  private val bothSettings = PracticeSettings.default.copy(hand = Hand.Both)

  test("both hands: every step has a pitch, each inside its range, and all three shapes occur") {
    val steps = NoteGenerator.stream(bothSettings, new Random(3)).take(2000).toList
    assert(steps.forall(_.pitches.nonEmpty))
    assert(steps.forall(_.right.forall(p => bothSettings.rightRange.low <= p && p <= bothSettings.rightRange.high)))
    assert(steps.forall(_.left.forall(p => bothSettings.leftRange.low <= p && p <= bothSettings.leftRange.high)))
    assert(steps.exists(st => st.right.nonEmpty && st.left.isEmpty))
    assert(steps.exists(st => st.right.isEmpty && st.left.nonEmpty))
    assert(steps.exists(st => st.right.nonEmpty && st.left.nonEmpty))
  }

  test("step weights are named constants summing to the total") {
    assertEquals(StepWeights.RightOnly, 50)
    assertEquals(StepWeights.LeftOnly, 35)
    assertEquals(StepWeights.Both, 15)
    assertEquals(StepWeights.RightOnly + StepWeights.LeftOnly + StepWeights.Both, StepWeights.Total)
    assertEquals(StepWeights.Total, 100)
  }

  test("both hands: seeded proportions are about 50 / 35 / 15") {
    val n     = 100000
    val steps = NoteGenerator.stream(bothSettings, new Random(42)).take(n).toList
    def pct(f: Step => Boolean): Double = steps.count(f) * 100.0 / n
    val rightOnly = pct(st => st.right.nonEmpty && st.left.isEmpty)
    val leftOnly  = pct(st => st.right.isEmpty && st.left.nonEmpty)
    val both      = pct(st => st.right.nonEmpty && st.left.nonEmpty)
    assertEqualsDouble(rightOnly, 50.0, 1.5)
    assertEqualsDouble(leftOnly, 35.0, 1.5)
    assertEqualsDouble(both, 15.0, 1.5)
  }

  test("the same seed gives the same sequence") {
    val a = NoteGenerator.stream(bothSettings, new Random(7)).take(200).toList
    val b = NoteGenerator.stream(bothSettings, new Random(7)).take(200).toList
    assertEquals(a, b)
  }

  test("single-hand modes never produce two notes or the other hand") {
    val r = NoteGenerator.stream(PracticeSettings.default.copy(hand = Hand.Right), new Random(5)).take(5000).toList
    val l = NoteGenerator.stream(PracticeSettings.default.copy(hand = Hand.Left), new Random(6)).take(5000).toList
    assert(r.forall(st => st.right.nonEmpty && st.left.isEmpty))
    assert(l.forall(st => st.right.isEmpty && st.left.nonEmpty))
  }

  test("the stream does not run out and is not constant") {
    val s = PracticeSettings.default
    assert(NoteGenerator.stream(s, new Random(4)).take(100).toSet.size > 1)
  }

  test("the default ranges are pinned") {
    assertEquals(PracticeSettings.DefaultRightRange, PitchRange(60, 79))
    assertEquals(PracticeSettings.DefaultLeftRange, PitchRange(41, 60))
    assertEquals(PracticeSettings.default.rightRange, PracticeSettings.DefaultRightRange)
    assertEquals(PracticeSettings.default.leftRange, PracticeSettings.DefaultLeftRange)
  }
}
