package sightreading.shared

import scala.util.Random

/** How hits and held notes look. Plain still gets a short flash on each hit, so repeated notes stay distinct. */
enum EffectTheme {
  case Plain, Neon, Sparks, Flames, Fireworks, Ripple, Lightning, Confetti
}

/** How strong the effects are; it scales how many particles a strike makes and how bright they are. */
enum EffectIntensity(val scale: Double) {
  case Low extends EffectIntensity(0.6)
  case Medium extends EffectIntensity(1.0)
  case High extends EffectIntensity(1.6)
}

object EffectIntensity {
  def parse(raw: Option[String]): EffectIntensity = raw.flatMap(r => values.find(_.toString == r)).getOrElse(Medium)
}

object EffectTheme {

  /** Anything unknown falls back to Neon, or Plain for a learner who asked for less motion. */
  def parse(raw: Option[String], reducedMotion: Boolean): EffectTheme =
    raw.flatMap(r => values.find(_.toString == r)).getOrElse(if (reducedMotion) Plain else Neon)
}

enum ParticleKind {
  case Flash, Spark, Flame, Ring, Bolt, Confetti
}

/**
 * One particle; positions are canvas pixels, times are seconds. `track` picks its colour, `power` is the intensity
 * scale, `seed` is a stable random number in [0, 1) for shapes that must not change from frame to frame. A negative
 * age is a delay: the particle waits before it appears.
 */
final case class Particle(
    kind: ParticleKind,
    x: Double,
    y: Double,
    vx: Double,
    vy: Double,
    age: Double,
    life: Double,
    size: Double,
    track: Int,
    power: Double = 1.0,
    seed: Double = 0.0
) {
  /** 0 when born, 1 when it dies. */
  def progress: Double = math.max(age, 0.0) / life
  def visible: Boolean = age >= 0
}

/** The simulation behind the effects: emitters add particles, [[step]] moves and retires them. Pure apart from the generator. */
final class ParticleSystem(rng: Random) {

  private val MaxParticles = 600
  private val Gravity = 420.0
  private val ConfettiGravity = 260.0
  private val FlamesPerSecond = 45.0

  private var live = Vector.empty[Particle]

  def particles: Vector[Particle] = live

  def clear(): Unit = live = Vector.empty

  /** A note was just struck on the key whose top centre is (x, y). */
  def strike(theme: EffectTheme, x: Double, y: Double, keyWidth: Double, track: Int, intensity: EffectIntensity = EffectIntensity.Medium): Unit = {
    val power = intensity.scale
    def count(n: Int): Int = math.round(n * power).toInt
    def spray(n: Int, spread: Double, minSpeed: Double, extraSpeed: Double, minLife: Double, extraLife: Double, minSize: Double, extraSize: Double): Unit =
      (0 until count(n)).foreach { _ =>
        val angle = math.toRadians(-90 + (rng.nextDouble() - 0.5) * spread)
        val speed = minSpeed + rng.nextDouble() * extraSpeed
        add(Particle(ParticleKind.Spark, x, y, math.cos(angle) * speed, math.sin(angle) * speed, 0, minLife + rng.nextDouble() * extraLife, minSize + rng.nextDouble() * extraSize, track, power))
      }
    def ring(delay: Double, reach: Double): Unit =
      add(Particle(ParticleKind.Ring, x, y, 0, 0, -delay, 0.55, keyWidth * reach, track, power))

    val flash = if (theme == EffectTheme.Plain) 1.6 else 3.5
    add(Particle(ParticleKind.Flash, x, y, 0, 0, 0, if (theme == EffectTheme.Plain) 0.2 else 0.3, keyWidth * flash * math.sqrt(power), track, power))
    theme match {
      case EffectTheme.Plain => ()
      case EffectTheme.Neon =>
        ring(0, 4)
        spray(10, 70, 200, 260, 0.5, 0.5, 2.5, 1.5)
      case EffectTheme.Sparks => spray(28, 70, 220, 300, 0.5, 0.6, 2.5, 2.0)
      case EffectTheme.Flames => spray(8, 70, 180, 200, 0.4, 0.4, 2.0, 1.5)
      case EffectTheme.Fireworks => spray(30, 170, 260, 280, 0.8, 0.6, 2.5, 2.0)
      case EffectTheme.Ripple =>
        ring(0, 4)
        ring(0.12, 6)
        ring(0.24, 8)
      case EffectTheme.Lightning =>
        (0 until count(3)).foreach { _ =>
          add(Particle(ParticleKind.Bolt, x + (rng.nextDouble() - 0.5) * keyWidth * 0.6, y, 0, 0, 0, 0.28, 90 + rng.nextDouble() * 70, track, power, rng.nextDouble()))
        }
        spray(4, 90, 200, 200, 0.3, 0.3, 2.0, 1.0)
      case EffectTheme.Confetti =>
        (0 until count(16)).foreach { _ =>
          add(Particle(ParticleKind.Confetti, x, y, (rng.nextDouble() - 0.5) * 220, -(220 + rng.nextDouble() * 220), 0, 1.0 + rng.nextDouble() * 0.7, 6.0 + rng.nextDouble() * 4.0, track, power, rng.nextDouble()))
        }
    }
  }

  /** A held note keeps feeding flames, `dtSeconds` worth per call. Only the flames theme has them; they stay low so the notes above remain visible. */
  def sustain(theme: EffectTheme, x: Double, y: Double, keyWidth: Double, track: Int, dtSeconds: Double, intensity: EffectIntensity = EffectIntensity.Medium): Unit =
    if (theme == EffectTheme.Flames) {
      val expected = FlamesPerSecond * intensity.scale * dtSeconds
      val n = expected.toInt + (if (rng.nextDouble() < expected - expected.toInt) 1 else 0)
      (0 until n).foreach { _ =>
        add(
          Particle(
            ParticleKind.Flame,
            x + (rng.nextDouble() - 0.5) * keyWidth * 0.8,
            y,
            (rng.nextDouble() - 0.5) * 24,
            -(70 + rng.nextDouble() * 60),
            0,
            0.35 + rng.nextDouble() * 0.3,
            keyWidth * (0.6 + rng.nextDouble() * 0.4),
            track,
            intensity.scale
          )
        )
      }
    }

  def step(dtSeconds: Double): Unit =
    live = live.flatMap { p =>
      val aged = p.copy(age = p.age + dtSeconds)
      if (aged.age >= aged.life) None
      else {
        val g = p.kind match {
          case ParticleKind.Spark    => Gravity
          case ParticleKind.Confetti => ConfettiGravity
          case _                     => 0.0
        }
        val vy = p.vy + g * dtSeconds
        // A particle that is still waiting does not move.
        if (p.age < 0) Some(aged) else Some(aged.copy(x = p.x + p.vx * dtSeconds, y = p.y + vy * dtSeconds, vy = vy))
      }
    }

  private def add(p: Particle): Unit = live = (live :+ p).takeRight(MaxParticles)
}
