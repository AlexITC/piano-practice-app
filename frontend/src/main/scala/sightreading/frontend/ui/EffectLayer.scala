package sightreading.frontend.ui

import org.scalajs.dom

import sightreading.shared.{EffectTheme, Particle, ParticleKind}

/**
 * Draws the particles of a [[sightreading.shared.ParticleSystem]] with additive blending, so overlaps glow. The
 * flashes sit on the keys and go on top of everything; the rest rise into the lane and go beneath the notes.
 */
object EffectLayer {

  def drawFlashes(ctx: dom.CanvasRenderingContext2D, particles: Vector[Particle], theme: EffectTheme): Unit =
    paint(ctx, particles.filter(_.kind == ParticleKind.Flash), theme)

  def drawTall(ctx: dom.CanvasRenderingContext2D, particles: Vector[Particle], theme: EffectTheme): Unit =
    paint(ctx, particles.filter(_.kind != ParticleKind.Flash), theme)

  private def paint(ctx: dom.CanvasRenderingContext2D, particles: Vector[Particle], theme: EffectTheme): Unit = {
    ctx.save()
    ctx.globalCompositeOperation = "lighter"
    particles.filter(_.visible).foreach { p =>
      val t = p.progress
      val boost = math.min(p.power, 1.2)
      p.kind match {
        case ParticleKind.Flash =>
          val base = if (theme == EffectTheme.Plain) "#ffffff" else PracticeCanvas.color(p.track)
          glow(ctx, p.x, p.y, p.size * (0.5 + 0.5 * t), base, math.min(math.pow(1 - t, 1.3) * boost, 1.0))
        case ParticleKind.Spark =>
          ctx.strokeStyle = PracticeCanvas.rgba(PracticeCanvas.color(p.track), math.min((1 - t) * boost, 1.0))
          ctx.lineWidth = p.size
          ctx.lineCap = "round"
          ctx.beginPath()
          ctx.moveTo(p.x, p.y)
          ctx.lineTo(p.x - p.vx * 0.04, p.y - p.vy * 0.04)
          ctx.stroke()
        case ParticleKind.Flame =>
          // White-yellow at the base, orange in the middle, dark red at the tip.
          val base = if (t < 0.35) "#ffe696" else if (t < 0.7) "#ff8c1e" else "#be2314"
          glow(ctx, p.x, p.y, p.size * (1 - 0.6 * t), base, (1 - t) * 0.55 * boost)
        case ParticleKind.Ring =>
          ctx.strokeStyle = PracticeCanvas.rgba(PracticeCanvas.color(p.track), math.min((1 - t) * boost, 1.0))
          ctx.lineWidth = 3 * (1 - t) + 1
          ctx.beginPath()
          ctx.arc(p.x, p.y, p.size * (0.3 + 0.7 * t), math.Pi, 2 * math.Pi)
          ctx.stroke()
        case ParticleKind.Bolt =>
          bolt(ctx, p, PracticeCanvas.color(p.track), math.min((1 - t) * 2 * boost, 1.0))
        case ParticleKind.Confetti =>
          val hues = Array(PracticeCanvas.color(p.track), "#ffffff", "#f2c94c", PracticeCanvas.color(p.track + 1))
          ctx.save()
          ctx.translate(p.x, p.y)
          ctx.rotate(p.seed * 6.28 + p.age * (6 + 8 * p.seed))
          ctx.fillStyle = PracticeCanvas.rgba(hues((p.seed * hues.length).toInt), math.min((1 - t * t) * boost, 1.0))
          // Squashing the width as it turns makes it look like a flat piece tumbling.
          ctx.fillRect(-p.size / 2, -p.size / 4, p.size, p.size / 2 * math.abs(math.cos(p.age * 9 + p.seed * 6)) + 1)
          ctx.restore()
      }
    }
    ctx.restore()
  }

  /** A jagged line upward from the key; its shape comes from the seed, so it holds still while it fades. */
  private def bolt(ctx: dom.CanvasRenderingContext2D, p: Particle, hex: String, alpha: Double): Unit = {
    val segments = 7
    ctx.lineJoin = "round"
    def path(): Unit = {
      ctx.beginPath()
      ctx.moveTo(p.x, p.y)
      (1 to segments).foreach { i =>
        val jitter = math.sin(p.seed * 97 + i * 12.9898) * 10
        ctx.lineTo(p.x + jitter * (if (i == segments) 0.3 else 1.0), p.y - p.size * i / segments)
      }
    }
    ctx.strokeStyle = PracticeCanvas.rgba(hex, alpha * 0.5)
    ctx.lineWidth = 7
    path()
    ctx.stroke()
    ctx.strokeStyle = PracticeCanvas.rgba("#ffffff", alpha)
    ctx.lineWidth = 2
    path()
    ctx.stroke()
  }

  private def glow(ctx: dom.CanvasRenderingContext2D, x: Double, y: Double, radius: Double, hex: String, alpha: Double): Unit = {
    val g = ctx.createRadialGradient(x, y, 0, x, y, radius)
    g.addColorStop(0, PracticeCanvas.rgba(hex, alpha))
    g.addColorStop(1, PracticeCanvas.rgba(hex, 0))
    ctx.fillStyle = g
    ctx.fillRect(x - radius, y - radius, radius * 2, radius * 2)
  }
}
