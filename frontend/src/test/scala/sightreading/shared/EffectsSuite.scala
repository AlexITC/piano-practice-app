package sightreading.shared

import scala.util.Random

class EffectsSuite extends munit.FunSuite {

  // Pitch 61 played four times back to back (40, 80, 40, 80 ticks), as in the song that prompted this.
  private val burst = Vector(SongNote(61, 6480, 6520, 0), SongNote(61, 6520, 6600, 0), SongNote(61, 6600, 6640, 0), SongNote(61, 6640, 6720, 0))
  private val song = Song(480, Vector(SongTrack(0, "RH", burst :+ SongNote(61, 9000, 9500, 0) :+ SongNote(63, 6480, 6520, 0))), 80, 4, 480)

  test("fast repeats of one pitch form a run, alternate notes get the lighter tone") {
    val r = Repeats.of(song)
    assertEquals(r.runs.size, 1)
    assertEquals((r.runs.head.pitch, r.runs.head.count, r.runs.head.start, r.runs.head.end), (61, 4, 6480, 6720))
    assertEquals(r.alternate, Set(burst(1), burst(3)))
  }

  test("a repeat after a real gap is not part of the run") {
    val r = Repeats.of(song)
    assert(!r.runs.head.notes.contains(SongNote(61, 9000, 9500, 0)))
  }

  test("theme parsing falls back to Neon, or Plain for reduced motion") {
    assertEquals(EffectTheme.parse(Some("Flames"), reducedMotion = false), EffectTheme.Flames)
    assertEquals(EffectTheme.parse(Some("nonsense"), reducedMotion = false), EffectTheme.Neon)
    assertEquals(EffectTheme.parse(None, reducedMotion = true), EffectTheme.Plain)
    assertEquals(EffectTheme.parse(Some("Sparks"), reducedMotion = true), EffectTheme.Sparks)
  }

  test("every theme flashes on a strike, only the richer ones add sparks") {
    def count(t: EffectTheme, kind: ParticleKind): Int = {
      val ps = new ParticleSystem(new Random(1))
      ps.strike(t, 100, 400, 20, 0)
      ps.particles.count(_.kind == kind)
    }
    EffectTheme.values.foreach(t => assertEquals(count(t, ParticleKind.Flash), 1, t.toString))
    assertEquals(count(EffectTheme.Plain, ParticleKind.Spark), 0)
    assert(count(EffectTheme.Sparks, ParticleKind.Spark) > count(EffectTheme.Neon, ParticleKind.Spark))
  }

  test("only the flames theme sustains, and a second of it emits about its rate") {
    val none = new ParticleSystem(new Random(1))
    none.sustain(EffectTheme.Neon, 100, 400, 20, 0, 1.0)
    assertEquals(none.particles.size, 0)
    val flames = new ParticleSystem(new Random(1))
    flames.sustain(EffectTheme.Flames, 100, 400, 20, 0, 1.0)
    assertEquals(flames.particles.size, 45)
    assert(flames.particles.forall(p => p.kind == ParticleKind.Flame && p.vy < 0))
  }

  test("particles move, spark falls under gravity, and the old ones are retired") {
    val ps = new ParticleSystem(new Random(2))
    ps.strike(EffectTheme.Sparks, 100, 400, 20, 0)
    val before = ps.particles.filter(_.kind == ParticleKind.Spark).head
    ps.step(0.1)
    val after = ps.particles.filter(_.kind == ParticleKind.Spark).head
    assert(after.y < before.y) // moving up
    assert(after.vy > before.vy) // gravity pulls it back
    ps.step(2.0)
    assertEquals(ps.particles, Vector.empty[Particle])
  }

  test("the particle count is capped") {
    val ps = new ParticleSystem(new Random(3))
    (0 until 100).foreach(_ => ps.strike(EffectTheme.Sparks, 100, 400, 20, 0))
    assertEquals(ps.particles.size, 600)
  }

  private def strikeOf(theme: EffectTheme, intensity: EffectIntensity = EffectIntensity.Medium): Vector[Particle] = {
    val ps = new ParticleSystem(new Random(5))
    ps.strike(theme, 100, 400, 20, 0, intensity)
    ps.particles
  }

  test("each new theme has its own signature particles") {
    assert(strikeOf(EffectTheme.Ripple).count(_.kind == ParticleKind.Ring) >= 3)
    assert(strikeOf(EffectTheme.Lightning).exists(_.kind == ParticleKind.Bolt))
    assert(strikeOf(EffectTheme.Confetti).count(_.kind == ParticleKind.Confetti) >= 10)
    val fireworks = strikeOf(EffectTheme.Fireworks).filter(_.kind == ParticleKind.Spark)
    assert(fireworks.size >= 20)
    assert(fireworks.exists(_.vx > 100) && fireworks.exists(_.vx < -100)) // a burst in all directions, not a fountain
  }

  test("intensity scales how much a strike makes") {
    def sparks(i: EffectIntensity) = strikeOf(EffectTheme.Sparks, i).count(_.kind == ParticleKind.Spark)
    assert(sparks(EffectIntensity.Low) < sparks(EffectIntensity.Medium))
    assert(sparks(EffectIntensity.Medium) < sparks(EffectIntensity.High))
    assertEquals(EffectIntensity.parse(Some("nonsense")), EffectIntensity.Medium)
  }

  test("a flame never rises far above the key, so it cannot bury the notes coming down") {
    val ps = new ParticleSystem(new Random(7))
    ps.sustain(EffectTheme.Flames, 100, 400, 20, 0, 5.0, EffectIntensity.High)
    assert(ps.particles.forall(p => p.vy * p.life >= -100), "a flame rises more than 100 px")
  }

  test("a delayed particle waits, then appears") {
    val ps = new ParticleSystem(new Random(1))
    ps.strike(EffectTheme.Ripple, 100, 400, 20, 0)
    val delayed = ps.particles.filter(_.kind == ParticleKind.Ring).find(!_.visible).get
    ps.step(0.05)
    assert(!ps.particles.filter(_.kind == ParticleKind.Ring).forall(_.visible))
    ps.step(0.3)
    assert(ps.particles.filter(_.kind == ParticleKind.Ring).exists(_.visible))
    assertEquals(delayed.y, 400.0)
  }
}
