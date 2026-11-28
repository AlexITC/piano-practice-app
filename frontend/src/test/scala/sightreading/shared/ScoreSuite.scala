package sightreading.shared

import scala.util.Random

class ScoreSuite extends munit.FunSuite {

  private val right = PracticeSettings.default.copy(hand = Hand.Right)
  private val both  = PracticeSettings.default.copy(hand = Hand.Both)
  private def fresh(s: PracticeSettings, seed: Int = 1) = Score.start(s, rng = new Random(seed))
  private val spare = Step(Some(72), None)

  test("start fills the window and expects the head step") {
    val sc = fresh(right)
    assertEquals(sc.window.size, Score.defaultSize)
    assertEquals(sc.remaining, sc.window.head.pitches)
  }

  test("correct play advances: window size kept, head dropped, next appended") {
    val sc            = fresh(right)
    val (after, out)  = sc.play(sc.remaining.head, InputMode.Virtual, spare)
    assertEquals(out, Outcome.Advanced)
    assertEquals(after.window.size, sc.window.size)
    assertEquals(after.window.init, sc.window.tail)
    assertEquals(after.window.last, spare)
    assertEquals(after.played, 1)
    assertEquals(after.remaining, after.window.head.pitches)
  }

  test("wrong play leaves the window unchanged and counts a mistake") {
    val sc           = fresh(right)
    val (after, out) = sc.play(sc.remaining.head + 1, InputMode.Virtual, spare)
    assertEquals(out, Outcome.Wrong)
    assertEquals(after.window, sc.window)
    assertEquals(after.remaining, sc.remaining)
    assertEquals(after.mistakes, 1)
    assertEquals(after.played, 0)
  }

  test("both hands, virtual: right then left; left first is wrong") {
    val sc            = onChord
    val Step(Some(r), Some(l)) = sc.window.head: @unchecked
    val (wrong, o0)   = sc.play(l, InputMode.Virtual, spare)
    assertEquals(o0, Outcome.Wrong)
    assertEquals(wrong.mistakes, 1)
    val (half, o1)    = sc.play(r, InputMode.Virtual, spare)
    assertEquals(o1, Outcome.Partial)
    assertEquals(half.remaining, List(l))
    assertEquals(half.window, sc.window)
    val (done, o2)    = half.play(l, InputMode.Virtual, spare)
    assertEquals(o2, Outcome.Advanced)
    assertEquals(done.played, 2)
  }

  test("both hands, midi: either order") {
    val sc = onChord
    val Step(Some(r), Some(l)) = sc.window.head: @unchecked
    val (half, o1) = sc.play(l, InputMode.Midi, spare)
    assertEquals(o1, Outcome.Partial)
    val (done, o2) = half.play(r, InputMode.Midi, spare)
    assertEquals(o2, Outcome.Advanced)
    assertEquals(done.window.size, sc.window.size)
  }

  test("500 seeded correct plays never fail and the window size is constant") {
    val rng = new Random(42)
    for (settings <- List(right, both, PracticeSettings.default.copy(hand = Hand.Left))) {
      var sc = Score.start(settings, rng = rng)
      var steps = 0
      var notes = 0
      while (steps < 500) {
        val size = sc.current.pitches.size
        val (n, o) = sc.play(sc.remaining.head, InputMode.Virtual, NoteGenerator.next(settings, rng))
        assertNotEquals(o, Outcome.Wrong)
        if (o == Outcome.Advanced) {
          steps += 1
          notes += size
        }
        sc = n
        assertEquals(sc.window.size, Score.defaultSize)
      }
      assertEquals(sc.played, notes)
      assertEquals(sc.mistakes, 0)
    }
  }

  test("midi: wrong pitch leaves window and remaining unchanged, counts a mistake") {
    val sc = onChord
    val bad = Iterator.from(0).find(p => !sc.remaining.contains(p)).get
    val (after, out) = sc.play(bad, InputMode.Midi, spare)
    assertEquals(out, Outcome.Wrong)
    assertEquals(after.window, sc.window)
    assertEquals(after.remaining, sc.remaining)
    assertEquals(after.mistakes, 1)
    assertEquals(after.played, 0)
  }

  test("both hands, virtual: replaying the right-hand pitch mid-step is wrong and keeps remaining") {
    val sc = onChord
    val Step(Some(r), Some(l)) = sc.window.head: @unchecked
    val (half, _) = sc.play(r, InputMode.Virtual, spare)
    val (after, out) = half.play(r, InputMode.Virtual, spare)
    assertEquals(out, Outcome.Wrong)
    assertEquals(after.remaining, List(l))
    assertEquals(after.window, half.window)
    assertEquals(after.mistakes, 1)
    assertEquals(after.played, 0)
  }

  test("left hand only advances step by step") {
    var sc = fresh(PracticeSettings.default.copy(hand = Hand.Left))
    for (i <- 1 to 3) {
      val expected = sc.window.tail
      val (n, o) = sc.play(sc.remaining.head, InputMode.Virtual, spare)
      assertEquals(o, Outcome.Advanced)
      assertEquals(n.window.init, expected)
      assertEquals(n.played, i)
      assertEquals(n.remaining, n.window.head.pitches)
      sc = n
    }
  }

  test("start rejects a window smaller than one step") {
    intercept[IllegalArgumentException](Score.start(right, size = 0))
  }

  test("equal right and left pitches are removed one at a time") {
    val step = Step(Some(60), Some(60))
    val sc = Score(Vector(step, spare), step.pitches, 0, 0)
    assertEquals(sc.remaining, List(60, 60))
    val (half, o1) = sc.play(60, InputMode.Virtual, spare)
    assertEquals(o1, Outcome.Partial)
    assertEquals(half.remaining, List(60))
    val (done, o2) = half.play(60, InputMode.Virtual, spare)
    assertEquals(o2, Outcome.Advanced)
    assertEquals(done.played, 2)
  }

  test("pending hands: equal pitches, partial play leaves only the left pending") {
    val step = Step(Some(60), Some(60))
    val sc = Score(Vector(step, spare), step.pitches, 0, 0)
    assertEquals(sc.pending, (right = true, left = true))
    val (half, _) = sc.play(60, InputMode.Virtual, spare)
    assertEquals(half.pending, (right = false, left = true))
  }

  private val chord = Step(Some(64), Some(48))
  private def onChord = Score(Vector(chord, spare), chord.pitches, 0, 0)

  test("midi both hands: press, release, press the other does not complete") {
    val (a, o1) = onChord.play(64, InputMode.Midi, spare)
    assertEquals(o1, Outcome.Partial)
    val b = a.release(64, InputMode.Midi)
    assertEquals(b.remaining, List(64, 48))
    val (c, o2) = b.play(48, InputMode.Midi, spare)
    assertEquals(o2, Outcome.Partial)
    assertEquals(c.played, 0)
  }

  test("midi both hands: overlapping holds complete, in either order") {
    for (order <- List(List(64, 48), List(48, 64))) {
      val (a, _) = onChord.play(order.head, InputMode.Midi, spare)
      val (done, o) = a.play(order(1), InputMode.Midi, spare)
      assertEquals(o, Outcome.Advanced)
      assertEquals(done.played, 2)
    }
  }

  test("midi both hands: wrong note counts, does not advance, keeps held progress") {
    val (a, _) = onChord.play(64, InputMode.Midi, spare)
    val (w, o) = a.play(65, InputMode.Midi, spare)
    assertEquals(o, Outcome.Wrong)
    assertEquals(w.mistakes, 1)
    assertEquals(w.remaining, List(48))
  }

  test("virtual both hands: left before right is wrong") {
    val (w, o) = onChord.play(48, InputMode.Virtual, spare)
    assertEquals(o, Outcome.Wrong)
    assertEquals(w.played, 0)
  }

  test("midi: a shared pitch completes with one note") {
    val step = Step(Some(60), Some(60))
    val (done, o) = Score(Vector(step, spare), step.pitches, 0, 0).play(60, InputMode.Midi, spare)
    assertEquals(o, Outcome.Advanced)
    assertEquals(done.played, 2)
  }

  test("midi: releasing a pitch that was never counted in this step changes nothing") {
    val (a, _) = onChord.play(48, InputMode.Midi, spare)
    assertEquals(a.remaining, List(64))
    assertEquals(a.release(64, InputMode.Midi), a)
  }

  test("midi: a pitch held across a step advance must be pressed again; its release is ignored") {
    val s1 = Step(Some(64), None)
    val s2 = Step(Some(64), Some(48))
    val sc = Score(Vector(s1, s2, spare), s1.pitches, 0, 0)
    val (adv, o) = sc.play(64, InputMode.Midi, spare)
    assertEquals(o, Outcome.Advanced)
    assertEquals(adv.remaining, s2.pitches) // 64 still physically held, but not counted
    assertEquals(adv.release(64, InputMode.Midi), adv)
    val (again, o2) = adv.play(64, InputMode.Midi, spare)
    assertEquals(o2, Outcome.Partial)
    assertEquals(again.remaining, List(48))
    assertEquals(again.pending, (right = false, left = true))
  }

  test("release: virtual ignores it, unrelated pitch is a no-op") {
    val (a, _) = onChord.play(64, InputMode.Virtual, spare)
    assertEquals(a.release(64, InputMode.Virtual), a)
    assertEquals(a.release(99, InputMode.Midi), a)
  }

  test("single hand: midi plays one note per step as before") {
    val r = Step(Some(64), None)
    val sc = Score(Vector(r, spare), r.pitches, 0, 0)
    assertEquals(sc.play(64, InputMode.Midi, spare)._2, Outcome.Advanced)
    assertEquals(sc.play(65, InputMode.Midi, spare)._2, Outcome.Wrong)
  }

  test("restartStep restores the full step") {
    val (a, _) = onChord.play(64, InputMode.Midi, spare)
    assertEquals(a.restartStep.remaining, chord.pitches)
  }

  test("hint: both hands only; virtual names the next hand, midi says together") {
    val (a, _) = onChord.play(64, InputMode.Virtual, spare)
    assertEquals(onChord.hint(Hand.Both, InputMode.Virtual, NoteLanguage.English), Some("Next: right hand (E4)"))
    assertEquals(a.hint(Hand.Both, InputMode.Virtual, NoteLanguage.English), Some("Next: left hand (C3)"))
    assertEquals(onChord.hint(Hand.Both, InputMode.Virtual, NoteLanguage.Spanish), Some("Next: right hand (Mi4)"))
    assertEquals(a.hint(Hand.Both, InputMode.Virtual, NoteLanguage.Spanish), Some("Next: left hand (Do3)"))
    assertEquals(onChord.hint(Hand.Both, InputMode.Midi, NoteLanguage.English), Some("Play both notes together"))
    assertEquals(onChord.hint(Hand.Right, InputMode.Virtual, NoteLanguage.English), None)
    assertEquals(onChord.hint(Hand.Left, InputMode.Midi, NoteLanguage.English), None)
  }

  test("pending hands: distinct pitches and single-hand steps") {
    val both = Step(Some(64), Some(48))
    val sc = Score(Vector(both, spare), both.pitches, 0, 0)
    assertEquals(sc.pending, (right = true, left = true))
    assertEquals(sc.play(64, InputMode.Virtual, spare)._1.pending, (right = false, left = true))
    assertEquals(sc.play(48, InputMode.Midi, spare)._1.pending, (right = true, left = false))
    val r = Step(Some(64), None)
    assertEquals(Score(Vector(r, spare), r.pitches, 0, 0).pending, (right = true, left = false))
    val l = Step(None, Some(48))
    assertEquals(Score(Vector(l, spare), l.pitches, 0, 0).pending, (right = false, left = true))
  }

  private val rightOnly = Step(Some(64), None)
  private val leftOnly  = Step(None, Some(48))
  private def onRight   = Score(Vector(rightOnly, spare), rightOnly.pitches, 0, 0)
  private def onLeft    = Score(Vector(leftOnly, spare), leftOnly.pitches, 0, 0)

  test("played counts notes: both-hands step is 2 in midi and virtual, one-note steps are 1") {
    assertEquals(onChord.play(64, InputMode.Midi, spare)._1.play(48, InputMode.Midi, spare)._1.played, 2)
    assertEquals(onChord.play(64, InputMode.Virtual, spare)._1.play(48, InputMode.Virtual, spare)._1.played, 2)
    assertEquals(onRight.play(64, InputMode.Midi, spare)._1.played, 1)
    assertEquals(onLeft.play(48, InputMode.Virtual, spare)._1.played, 1)
    assertEquals(onRight.play(65, InputMode.Midi, spare)._1.played, 0)
  }

  test("hint: one-note steps name the hand in both input modes; two-note midi says together") {
    for (mode <- List(InputMode.Midi, InputMode.Virtual)) {
      assertEquals(onRight.hint(Hand.Both, mode, NoteLanguage.English), Some("Next: right hand (E4)"))
      assertEquals(onLeft.hint(Hand.Both, mode, NoteLanguage.English), Some("Next: left hand (C3)"))
    }
    assertEquals(onChord.hint(Hand.Both, InputMode.Midi, NoteLanguage.English), Some("Play both notes together"))
    assertEquals(onChord.hint(Hand.Both, InputMode.Virtual, NoteLanguage.English), Some("Next: right hand (E4)"))
    assertEquals(onRight.hint(Hand.Right, InputMode.Midi, NoteLanguage.English), None)
  }

  test("completion: midi one-note steps advance on one press") {
    assertEquals(onRight.play(64, InputMode.Midi, spare)._2, Outcome.Advanced)
    assertEquals(onLeft.play(48, InputMode.Midi, spare)._2, Outcome.Advanced)
  }

  test("completion: a wrong pitch on a one-note step is a mistake without advancing") {
    val (after, out) = onRight.play(48, InputMode.Midi, spare)
    assertEquals(out, Outcome.Wrong)
    assertEquals(after.mistakes, 1)
    assertEquals(after.remaining, List(64))
    assertEquals(after.window, onRight.window)
  }

  test("completion: virtual left-only step advances at once; left pitch on a right-only step is wrong") {
    assertEquals(onLeft.play(48, InputMode.Virtual, spare)._2, Outcome.Advanced)
    assertEquals(onRight.play(48, InputMode.Virtual, spare)._2, Outcome.Wrong)
  }

  test("a MIDI pitch far outside the step is wrong, counts a mistake and keeps remaining") {
    val sc = fresh(right)
    List(20, 120).foreach { bad =>
      val (after, out) = sc.play(bad, InputMode.Midi, spare)
      assertEquals(out, Outcome.Wrong)
      assertEquals(after.mistakes, sc.mistakes + 1)
      assertEquals(after.remaining, sc.remaining)
    }
  }

  test("a black pitch is wrong in both input modes and counts a mistake") {
    Seq(InputMode.Virtual, InputMode.Midi).foreach { m =>
      val sc           = fresh(right)
      val (after, out) = sc.play(61, m, spare)
      assertEquals(out, Outcome.Wrong)
      assertEquals(after.mistakes, 1)
      assertEquals(after.window, sc.window)
      assertEquals(after.remaining, sc.remaining)
    }
  }

  test("restarted builds a window for the new settings but keeps played and mistakes") {
    val old = fresh(right).copy(played = 7, mistakes = 3)
    val re  = Score.restarted(old, both, rng = new Random(2))
    assertEquals(re.played, 7)
    assertEquals(re.mistakes, 3)
    assertEquals(re.window.size, Score.defaultSize)
    assertEquals(re.remaining, re.window.head.pitches)
  }

  test("start has no past and zero steps") {
    val sc = fresh(right)
    assertEquals(sc.past, Vector.empty[Step])
    assertEquals(sc.steps, 0)
  }

  test("one advance moves the played step into past and counts a step") {
    val sc           = fresh(right)
    val (after, out) = sc.play(sc.remaining.head, InputMode.Virtual, spare)
    assertEquals(out, Outcome.Advanced)
    assertEquals(after.past, Vector(sc.current))
    assertEquals(after.steps, 1)
  }

  test("1000 advances keep past at 7 and the window at 13") {
    val end = (1 to 1000).foldLeft(fresh(right)) { (sc, _) =>
      sc.play(sc.remaining.head, InputMode.Virtual, spare)._1
    }
    assertEquals(end.steps, 1000)
    assertEquals(end.past.size, ScrollWindow.MaxPast)
    assertEquals(end.window.size, ScrollWindow.Columns)
  }

  test("past holds the most recent played steps, oldest first") {
    val start = fresh(right)
    val played = start.window.take(3)
    val end = (1 to 3).foldLeft(start) { (sc, _) => sc.play(sc.remaining.head, InputMode.Virtual, spare)._1 }
    assertEquals(end.past, played)
  }

  test("a wrong press leaves past and steps unchanged") {
    val sc           = fresh(right).play(60, InputMode.Virtual, spare)._1
    val (after, out) = sc.play(sc.remaining.head + 1, InputMode.Virtual, spare)
    assertEquals(out, Outcome.Wrong)
    assertEquals(after.past, sc.past)
    assertEquals(after.steps, sc.steps)
  }

  test("a partial step leaves past and steps unchanged") {
    val sc            = onChord.copy(past = Vector(spare), steps = 4)
    val (after, out)  = sc.play(sc.remaining.head, InputMode.Virtual, spare)
    assertEquals(out, Outcome.Partial)
    assertEquals(after.past, Vector(spare))
    assertEquals(after.steps, 4)
    assertEquals(after.restartStep.steps, 4)
  }

  test("restarted clears past and steps") {
    val old = fresh(right).copy(played = 7, mistakes = 3, past = Vector(spare), steps = 9)
    val re  = Score.restarted(old, both, rng = new Random(2))
    assertEquals(re.past, Vector.empty[Step])
    assertEquals(re.steps, 0)
  }
}
