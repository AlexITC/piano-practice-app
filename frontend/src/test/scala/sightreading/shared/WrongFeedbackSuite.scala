package sightreading.shared

class WrongFeedbackSuite extends munit.FunSuite {

  private val range = PitchRange(60, 79)

  test("locate: inclusive bounds are on the keyboard") {
    assertEquals(WrongFeedback.locate(60, range), KeyMark.OnKey(60))
    assertEquals(WrongFeedback.locate(79, range), KeyMark.OnKey(79))
  }

  test("locate: just outside and far outside") {
    assertEquals(WrongFeedback.locate(59, range), KeyMark.OutOfRange(Side.Below, 59))
    assertEquals(WrongFeedback.locate(80, range), KeyMark.OutOfRange(Side.Above, 80))
    assertEquals(WrongFeedback.locate(0, range), KeyMark.OutOfRange(Side.Below, 0))
    assertEquals(WrongFeedback.locate(127, range), KeyMark.OutOfRange(Side.Above, 127))
  }

  test("next: wrong sets the pitch, a second wrong replaces it") {
    assertEquals(WrongFeedback.next(None, Outcome.Wrong, 62), Some(62))
    assertEquals(WrongFeedback.next(Some(62), Outcome.Wrong, 64), Some(64))
  }

  test("next: a correct note clears") {
    assertEquals(WrongFeedback.next(Some(62), Outcome.Partial, 64), None)
    assertEquals(WrongFeedback.next(Some(62), Outcome.Advanced, 64), None)
  }

  private val step = Step(Some(72), Some(48))
  private val score = Score(Vector(step), List(72, 48), 0, 0)

  test("expected: virtual is the next pitch only, midi is everything remaining") {
    assertEquals(WrongFeedback.expected(score, InputMode.Virtual), Set(72))
    assertEquals(WrongFeedback.expected(score, InputMode.Midi), Set(72, 48))
    assertEquals(WrongFeedback.expected(score.copy(remaining = Nil), InputMode.Virtual), Set.empty[Int])
  }
}
