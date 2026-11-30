package sightreading.shared

class PlayOrderSuite extends munit.FunSuite {

  private def plain(n: Int): Vector[MeasureMarks] = Vector.fill(n)(MeasureMarks())
  private def order(marks: Vector[MeasureMarks]): Vector[Int] = PlayOrder.of(marks)

  test("no marks: the measures in order") {
    assertEquals(order(plain(4)), Vector(0, 1, 2, 3))
    assertEquals(order(Vector.empty), Vector.empty[Int])
  }

  test("a repeat with a start sign plays its section twice") {
    val m = plain(4).updated(1, MeasureMarks(forward = true)).updated(2, MeasureMarks(backward = Some(2)))
    assertEquals(order(m), Vector(0, 1, 2, 1, 2, 3))
  }

  test("a repeat without a start sign goes back to the beginning") {
    assertEquals(order(plain(3).updated(1, MeasureMarks(backward = Some(2)))), Vector(0, 1, 0, 1, 2))
  }

  test("a repeat can be taken more than twice") {
    assertEquals(order(plain(2).updated(1, MeasureMarks(backward = Some(3)))), Vector(0, 1, 0, 1, 0, 1))
  }

  test("two repeats in a row each go back to their own start") {
    val m = Vector(MeasureMarks(forward = true), MeasureMarks(backward = Some(2)), MeasureMarks(), MeasureMarks(backward = Some(2)))
    assertEquals(order(m), Vector(0, 1, 0, 1, 2, 3, 2, 3))
  }

  test("numbered endings: the first time the first, then the second") {
    val m = Vector(
      MeasureMarks(forward = true),
      MeasureMarks(endings = Set(1), backward = Some(2)),
      MeasureMarks(endings = Set(2)),
      MeasureMarks()
    )
    assertEquals(order(m), Vector(0, 1, 0, 2, 3))
  }

  test("an ending that covers several measures, and a list of numbers") {
    val m = Vector(
      MeasureMarks(forward = true),
      MeasureMarks(endings = Set(1)),
      MeasureMarks(endings = Set(1), backward = Some(2)),
      MeasureMarks(endings = Set(2)),
      MeasureMarks(endings = Set(2)),
      MeasureMarks()
    )
    assertEquals(order(m), Vector(0, 1, 2, 0, 3, 4, 5))
    val both = plain(3).updated(1, MeasureMarks(endings = Set(1, 2)))
    assertEquals(order(both), Vector(0, 1, 2))
  }

  test("da capo al fine plays from the start to the fine, without taking repeats again") {
    val m = Vector(
      MeasureMarks(forward = true),
      MeasureMarks(backward = Some(2), fine = true),
      MeasureMarks(daCapo = true)
    )
    assertEquals(order(m), Vector(0, 1, 0, 1, 2, 0, 1))
  }

  test("dal segno goes to the sign, and to coda jumps to the coda after a jump back") {
    val m = Vector(
      MeasureMarks(),
      MeasureMarks(segno = Some("s")),
      MeasureMarks(toCoda = Some("c")),
      MeasureMarks(dalSegno = Some("s")),
      MeasureMarks(coda = Some("c")),
      MeasureMarks()
    )
    assertEquals(order(m), Vector(0, 1, 2, 3, 1, 2, 4, 5))
  }

  test("a jump to a label that is not there is ignored") {
    assertEquals(order(plain(3).updated(1, MeasureMarks(dalSegno = Some("nowhere")))), Vector(0, 1, 2))
  }

  test("a long chain stays bounded") {
    val m = Vector.fill(50)(MeasureMarks(forward = true, backward = Some(1000)))
    assert(order(m).size <= PlayOrder.MaxMeasures)
  }
}
