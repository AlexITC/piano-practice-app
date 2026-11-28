package sightreading.shared

import scala.util.Random

class PressedKeysSuite extends munit.FunSuite {
  import PitchEvent.*

  test("down emits On") {
    val (s, ev) = PressedKeys().down("KeyA", 60)
    assertEquals(ev, List(On(60)))
    assertEquals(s.pitches, Set(60))
  }

  test("repeat emits nothing") {
    val (s1, _) = PressedKeys().down("KeyA", 60)
    val (s2, ev) = s1.down("KeyA", 60)
    assertEquals(ev, Nil)
    assertEquals(s2, s1)
  }

  test("up emits Off for the pitch at down time") {
    val (s1, _) = PressedKeys().down("mouse", 62)
    val (s2, ev) = s1.up("mouse")
    assertEquals(ev, List(Off(62)))
    assertEquals(s2.pitches, Set.empty[Int])
  }

  test("up with nothing down emits nothing") {
    assertEquals(PressedKeys().up("KeyA"), (PressedKeys(), Nil))
  }

  test("releaseAll empties") {
    val s = PressedKeys().down("KeyA", 60)._1.down("KeyS", 62)._1
    val (s2, ev) = s.releaseAll
    assertEquals(s2.pitches, Set.empty[Int])
    assertEquals(ev.toSet, Set[PitchEvent](Off(60), Off(62)))
  }

  test("mouse moving to another key releases the old one") {
    val (s1, _) = PressedKeys().down("mouse", 60)
    val (s2, ev) = s1.down("mouse", 62)
    assertEquals(ev, List(Off(60), On(62)))
    assertEquals(s2.pitches, Set(62))
  }

  test("random down/up ends empty after releasing") {
    val rng = new Random(42)
    val sources = Vector("mouse", "KeyA", "KeyS", "KeyD")
    var s = PressedKeys()
    for (_ <- 1 to 1000) {
      val src = sources(rng.nextInt(sources.size))
      s = if (rng.nextBoolean()) s.down(src, 60 + rng.nextInt(12))._1 else s.up(src)._1
    }
    sources.foreach(src => s = s.up(src)._1)
    assertEquals(s.pitches, Set.empty[Int])
    assert(s.bySource.isEmpty)
  }
}
