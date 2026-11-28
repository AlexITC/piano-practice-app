package sightreading.shared

class ScrollWindowSuite extends munit.FunSuite {

  test("constants") {
    assertEquals(ScrollWindow.Columns, 13)
    assertEquals(ScrollWindow.Middle, 6)
    assertEquals(ScrollWindow.MaxPast, 7)
    assertEquals(ScrollWindow.FutureMax, 12)
  }

  test("marker, past, future and scrolled by step count") {
    val table = List(
      (0, 0, 0, 12, 0),
      (1, 1, 1, 11, 0),
      (5, 5, 5, 7, 0),
      (6, 6, 6, 6, 0),
      (7, 6, 6, 6, 1),
      (1000, 6, 6, 6, 994)
    )
    table.foreach { case (steps, marker, past, future, scrolled) =>
      assertEquals(ScrollWindow.markerColumn(steps), marker, s"marker at $steps")
      assertEquals(ScrollWindow.pastVisible(steps), past, s"past at $steps")
      assertEquals(ScrollWindow.futureVisible(steps), future, s"future at $steps")
      assertEquals(ScrollWindow.scrolled(steps), scrolled, s"scrolled at $steps")
    }
  }

  test("past + current + future always fills the columns") {
    (0 to 50).foreach { steps =>
      assertEquals(ScrollWindow.pastVisible(steps) + 1 + ScrollWindow.futureVisible(steps), ScrollWindow.Columns)
    }
  }

  test("the marker moves until it reaches the middle, then the notes shift") {
    assertEquals(ScrollWindow.motion(5), Motion.MarkerMoves)
    assertEquals(ScrollWindow.motion(6), Motion.NotesShift)
  }
}
