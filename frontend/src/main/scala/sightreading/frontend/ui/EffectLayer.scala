package sightreading.frontend.ui

import org.scalajs.dom

import sightreading.shared.{EffectTheme, Particle, ParticleKind}

/** Draws the particles of a [[sightreading.shared.ParticleSystem]] with additive blending, so overlaps glow. */
object EffectLayer {

  def draw(ctx: dom.CanvasRenderingContext2D, particles: Vector[Particle], theme: EffectTheme): Unit = {
    ctx.save()
    ctx.globalCompositeOperation = "lighter"
    particles.foreach { p =>
      val t = p.progress
      p.kind match {
        case ParticleKind.Flash =>
          val base = if (theme == EffectTheme.Plain) "#ffffff" else PracticeCanvas.color(p.track)
          glow(ctx, p.x, p.y, p.size * (0.5 + 0.5 * t), base, math.pow(1 - t, 1.5) * 0.9)
        case ParticleKind.Spark =>
          ctx.strokeStyle = PracticeCanvas.rgba(PracticeCanvas.color(p.track), 1 - t)
          ctx.lineWidth = p.size
          ctx.beginPath()
          ctx.moveTo(p.x, p.y)
          ctx.lineTo(p.x - p.vx * 0.03, p.y - p.vy * 0.03)
          ctx.stroke()
        case ParticleKind.Flame =>
          // White-yellow at the base, orange in the middle, dark red at the tip.
          val base = if (t < 0.35) "#ffe696" else if (t < 0.7) "#ff8c1e" else "#be2314"
          glow(ctx, p.x, p.y, p.size * (1 - 0.6 * t), base, (1 - t) * 0.8)
      }
    }
    ctx.restore()
  }

  private def glow(ctx: dom.CanvasRenderingContext2D, x: Double, y: Double, radius: Double, hex: String, alpha: Double): Unit = {
    val g = ctx.createRadialGradient(x, y, 0, x, y, radius)
    g.addColorStop(0, PracticeCanvas.rgba(hex, alpha))
    g.addColorStop(1, PracticeCanvas.rgba(hex, 0))
    ctx.fillStyle = g
    ctx.fillRect(x - radius, y - radius, radius * 2, radius * 2)
  }
}
