package sightreading.shared

import scala.util.Random

/** How hits and held notes look. Plain still gets a short flash on each hit, so repeated notes stay distinct. */
enum EffectTheme {
  case Plain, Neon, Sparks, Flames
}

object EffectTheme {

  /** Anything unknown falls back to Neon, or Plain for a learner who asked for less motion. */
  def parse(raw: Option[String], reducedMotion: Boolean): EffectTheme =
    raw.flatMap(r => values.find(_.toString == r)).getOrElse(if (reducedMotion) Plain else Neon)
}

enum ParticleKind {
  case Flash, Spark, Flame
}

/** One particle; positions are canvas pixels, times are seconds. `track` picks its colour. */
final case class Particle(
    kind: ParticleKind,
    x: Double,
    y: Double,
    vx: Double,
    vy: Double,
    age: Double,
    life: Double,
    size: Double,
    track: Int
) {
  /** 0 when born, 1 when it dies. */
  def progress: Double = age / life
}

/** The simulation behind the effects: emitters add particles, [[step]] moves and retires them. Pure apart from the generator. */
final class ParticleSystem(rng: Random) {

  private val MaxParticles = 600
  private val Gravity = 420.0
  private val FlamesPerSecond = 60.0

  private var live = Vector.empty[Particle]

  def particles: Vector[Particle] = live

  def clear(): Unit = live = Vector.empty

  /** A note was just struck on the key whose top centre is (x, y). */
  def strike(theme: EffectTheme, x: Double, y: Double, keyWidth: Double, track: Int): Unit = {
    val flash = if (theme == EffectTheme.Plain) 1.6 else 3.0
    add(Particle(ParticleKind.Flash, x, y, 0, 0, 0, if (theme == EffectTheme.Plain) 0.2 else 0.3, keyWidth * flash, track))
    val sparks = theme match {
      case EffectTheme.Plain  => 0
      case EffectTheme.Neon   => 6
      case EffectTheme.Sparks => 18
      case EffectTheme.Flames => 8
    }
    (0 until sparks).foreach { _ =>
      val angle = math.toRadians(-90 + (rng.nextDouble() - 0.5) * 70)
      val speed = 180 + rng.nextDouble() * 260
      add(Particle(ParticleKind.Spark, x, y, math.cos(angle) * speed, math.sin(angle) * speed, 0, 0.5 + rng.nextDouble() * 0.5, 2.0 + rng.nextDouble() * 1.5, track))
    }
  }

  /** A held note keeps feeding flames, `dtSeconds` worth per call. Only the flames theme has them. */
  def sustain(theme: EffectTheme, x: Double, y: Double, keyWidth: Double, track: Int, dtSeconds: Double): Unit =
    if (theme == EffectTheme.Flames) {
      val expected = FlamesPerSecond * dtSeconds
      val n = expected.toInt + (if (rng.nextDouble() < expected - expected.toInt) 1 else 0)
      (0 until n).foreach { _ =>
        add(
          Particle(
            ParticleKind.Flame,
            x + (rng.nextDouble() - 0.5) * keyWidth * 0.8,
            y,
            (rng.nextDouble() - 0.5) * 30,
            -(120 + rng.nextDouble() * 120),
            0,
            0.6 + rng.nextDouble() * 0.5,
            keyWidth * (0.8 + rng.nextDouble() * 0.5),
            track
          )
        )
      }
    }

  def step(dtSeconds: Double): Unit =
    live = live.flatMap { p =>
      val aged = p.copy(age = p.age + dtSeconds)
      if (aged.age >= aged.life) None
      else {
        val vy = if (p.kind == ParticleKind.Spark) p.vy + Gravity * dtSeconds else p.vy
        Some(aged.copy(x = p.x + p.vx * dtSeconds, y = p.y + vy * dtSeconds, vy = vy))
      }
    }

  private def add(p: Particle): Unit = live = (live :+ p).takeRight(MaxParticles)
}
