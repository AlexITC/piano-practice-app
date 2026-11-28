package sightreading.shared

class ProgressSuite extends munit.FunSuite {

  import Outcome.*
  import RecordGroup.*

  private def run(p: Progress, g: RecordGroup, outs: Outcome*): Progress =
    outs.foldLeft(p)((acc, o) => acc.onOutcome(o, g))

  private val zero = Progress.fromStored(0, 0)

  test("RecordGroup.of: left and right share the single group") {
    assertEquals(RecordGroup.of(Hand.Left), Single)
    assertEquals(RecordGroup.of(Hand.Right), Single)
    assertEquals(RecordGroup.of(Hand.Both), Both)
  }

  test("each Partial or Advanced adds one; two accepted notes add two") {
    assertEquals(run(zero, Both, Partial, Advanced).streak, 2)
    assertEquals(run(zero, Single, Advanced).streak, 1)
  }

  test("wrong resets the streak but not the records") {
    val p = run(zero, Single, Advanced, Advanced, Advanced, Wrong)
    assertEquals(p.streak, 0)
    assertEquals(p.single, 3)
  }

  test("record only rises when beaten") {
    val p = run(Progress.fromStored(5, 0), Single, Advanced, Advanced)
    assertEquals(p.single, 5)
    assertEquals(run(p, Single, Advanced, Advanced, Advanced, Advanced).single, 6)
  }

  test("records are kept per group") {
    val p = run(zero, Single, Advanced, Advanced)
    assertEquals(p.record(Single), 2)
    assertEquals(p.record(Both), 0)
  }

  test("streak carries across a group switch and updates the new group's record") {
    val p = run(zero, Single, Advanced, Advanced).onOutcome(Advanced, Both)
    assertEquals(p.streak, 3)
    assertEquals(p.both, 3)
    assertEquals(p.single, 2)
  }

  test("resetRecords zeroes both records and keeps the streak") {
    val p = run(Progress.fromStored(4, 6), Single, Advanced, Advanced).resetRecords
    assertEquals(p, Progress(2, 0, 0))
  }

  test("fromStored starts with streak 0") {
    assertEquals(Progress.fromStored(3, 9), Progress(0, 3, 9))
  }

  test("an accepted press of an already counted pitch does not add to the streak") {
    val p = zero.onOutcome(Partial, Single).onOutcome(Partial, Single, isNew = false)
    assertEquals(p, Progress(1, 1, 0))
  }
}
