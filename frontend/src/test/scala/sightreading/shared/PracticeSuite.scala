package sightreading.shared

class PracticeSuite extends munit.FunSuite {

  private def note(pitch: Int, start: Int) = SongNote(pitch, start, start + 100, 0)
  private val chords = Vector(Chord(0, Set(60)), Chord(480, Set(62, 65)))
  private def fresh = Practice.start(chords, 480, 0)

  test("chords group notes that start together and keep order") {
    val cs = Practice.chords(Seq(note(64, 480), note(60, 0), note(48, 0), note(65, 485), note(67, 960)), 480)
    assertEquals(
      cs,
      Vector(
        Chord(0, Set(60, 48), Map(60 -> 0, 48 -> 0)),
        Chord(480, Set(64, 65), Map(64 -> 0, 65 -> 0)),
        Chord(960, Set(67), Map(67 -> 0))
      )
    )
  }

  test("ornament notes are not steps, and a rolled chord stays one step") {
    val main = SongNote(60, 0, 40, 0, written = Some((0, 480)))
    val extra = SongNote(62, 40, 80, 0, ornament = true, optional = true)
    val roll = Seq(SongNote(64, 0, 480, 0, written = Some((0, 480))), SongNote(67, 24, 480, 0, written = Some((0, 480))), SongNote(72, 48, 480, 0, written = Some((0, 480))))
    assertEquals(Practice.chords(Seq(main, extra), 480).map(_.pitches), Vector(Set(60)))
    assertEquals(Practice.chords(roll, 480), Vector(Chord(0, Set(64, 67, 72), Map(64 -> 0, 67 -> 0, 72 -> 0))))
    val p = Practice.start(Practice.chords(Seq(main, extra), 480), 480, 0)
    assertEquals(p.press(62)._2, PracticeOutcome.Wrong)
    assertEquals(p.press(60)._2, PracticeOutcome.ChordDone)
  }

  test("a close but distinct onset (triplet) is its own chord") {
    val cs = Practice.chords(Seq(note(60, 0), note(62, 160)), 480)
    assertEquals(cs.size, 2)
  }

  test("position stops at the next chord until it is played") {
    val p = fresh.advance(10000)
    assertEquals(p.position, 0.0)
    val (done, outcome) = p.press(60)
    assertEquals(outcome, PracticeOutcome.ChordDone)
    assertEquals(done.advance(10000).position, 480.0)
  }

  test("a chord needs every note, in any order") {
    val p = fresh.press(60)._1.advance(480)
    val (p1, o1) = p.press(65)
    assertEquals(o1, PracticeOutcome.Hit)
    val (p2, o2) = p1.press(62)
    assertEquals(o2, PracticeOutcome.ChordDone)
    assert(p2.finished)
  }

  test("a note outside the chord is wrong and changes nothing") {
    val (p, o) = fresh.press(61)
    assertEquals(o, PracticeOutcome.Wrong)
    assertEquals(p, fresh)
  }

  test("an early press inside the window counts, outside it is ignored") {
    val start = Practice.start(chords, 480, 1000)
    assertEquals(start.press(60)._2, PracticeOutcome.Ignored)
    assertEquals(start.advance(800).press(60)._2, PracticeOutcome.ChordDone) // 200 ticks before, window is 240
  }

  test("after the last chord the song keeps moving and presses are ignored") {
    val done = fresh.press(60)._1.advance(480).press(62)._1.press(65)._1
    assert(done.finished)
    assertEquals(done.advance(100).position, done.position + 100)
    assertEquals(done.press(60)._2, PracticeOutcome.Ignored)
  }

  test("starting at a position counts the chords before it as done") {
    val chords = Vector(Chord(0, Set(60)), Chord(480, Set(62)), Chord(960, Set(64)))
    val p = Practice.at(chords, 480, 500.0)
    assertEquals((p.index, p.position, p.current.map(_.tick)), (2, 500.0, Some(960)))
    assertEquals(Practice.at(chords, 480, 480.0).index, 1) // a chord exactly at the position is still to play
    assert(Practice.at(chords, 480, 5000.0).finished)
  }

  test("easy mode: one needed note finishes the chord, a wrong note still does not") {
    val chords = Vector(Chord(0, Set(60, 64, 67)), Chord(480, Set(62)))
    val easy = Practice.startAt(chords, 480, 0.0, easy = true)
    assertEquals(easy.press(61)._2, PracticeOutcome.Wrong)
    val (next, outcome) = easy.press(64)
    assertEquals((outcome, next.index, next.hits), (PracticeOutcome.ChordDone, 1, Set.empty[Int]))
    val normal = Practice.startAt(chords, 480, 0.0)
    assertEquals(normal.press(64)._2, PracticeOutcome.Hit)
  }

  test("easy mode keeps the early-press window") {
    val easy = Practice.startAt(Vector(Chord(2000, Set(60, 64))), 480, 0.0, easy = true)
    assertEquals(easy.press(60)._2, PracticeOutcome.Ignored) // far too early
    assertEquals(easy.copy(position = 1900).press(60)._2, PracticeOutcome.ChordDone)
  }
}

class ControlKeysSuite extends munit.FunSuite {
  import ControlKeys.*

  test("each gesture is recognised by exactly its keys, and notes elsewhere do not matter") {
    assertEquals(recognise(Set(21, 23, 24)), Some(Gesture.Restart))
    assertEquals(recognise(Set(21, 23)), Some(Gesture.Previous))
    assertEquals(recognise(Set(23, 24)), Some(Gesture.Next))
    assertEquals(recognise(Set(21, 22)), Some(Gesture.Half))
    assertEquals(recognise(Set(22, 23)), Some(Gesture.Double))
    assertEquals(recognise(Set(105, 107, 108)), Some(Gesture.Record))
    assertEquals(recognise(Set(105, 106, 107, 108)), None)
    assertEquals(recognise(Set(21, 23, 105, 107, 108)), None) // low and high together mean nothing
    assertEquals(recognise(Set(21, 23, 24, 60, 64)), Some(Gesture.Restart))
    assertEquals(recognise(Set(21)), None)
    assertEquals(recognise(Set(21, 22, 23)), None)
    assertEquals(recognise(Set(60, 64)), None)
  }

  test("no two gestures share the same keys") {
    assertEquals(Gesture.values.map(keys).toSet.size, Gesture.values.length)
  }

  test("a bigger gesture wins: pressing the three keys never fires a pair on the way") {
    var d = Detector()
    var fired = Vector.empty[Gesture]
    def poll(now: Double): Unit = { val (next, g) = d.poll(now); d = next; fired ++= g }
    d = d.down(23, 0); poll(10)      // B0 alone
    d = d.down(24, 40); poll(60)     // B0 + C1 would be Next, but the wait has not passed
    d = d.down(21, 80); poll(100)    // all three
    poll(200)
    assertEquals(fired, Vector.empty[Gesture])
    poll(240)
    assertEquals(fired, Vector(Gesture.Restart))
  }

  test("a gesture fires once until every key is released") {
    var d = Detector().down(21, 0).down(22, 5)
    val (d1, first) = d.poll(200)
    assertEquals(first, Some(Gesture.Half))
    assertEquals(d1.poll(500)._2, None)
    val (d2, none) = d1.up(22, 600).poll(900) // still holding A0: not a new gesture
    assertEquals(none, None)
    val reset = d2.up(21, 1000)
    assertEquals(reset, Detector())
    assertEquals(reset.down(23, 1100).down(24, 1110).poll(1300)._2, Some(Gesture.Next))
  }

  test("keys outside the zone are ignored by the detector") {
    assertEquals(Detector().down(60, 0), Detector())
    assertEquals(Detector().up(60, 0), Detector())
  }

  test("the keys are controls only when the song does not play them") {
    def song(pitch: Int) = Song(480, Vector(SongTrack(0, "t", Vector(SongNote(pitch, 0, 480, 0)))), 120, 4, 480)
    assert(available(song(60)))
    Zone.foreach(p => assert(!available(song(p)), p))
  }

  test("each gesture has a picture with its keys highlighted") {
    val svg = diagram(Gesture.Half)
    assertEquals("#2f80ed".r.findAllIn(svg).size, 2)
    assertEquals("#2f80ed".r.findAllIn(diagram(Gesture.Restart)).size, 3)
    assert(diagram(Gesture.Record).contains(">C8<"))
  }
}
