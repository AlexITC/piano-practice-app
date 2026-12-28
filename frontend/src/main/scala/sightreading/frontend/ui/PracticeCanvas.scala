package sightreading.frontend.ui

import org.scalajs.dom

import sightreading.shared.{EffectTheme, KeyboardLayout, LoopRange, PitchRange, Repeats, Song}

/** Draws the falling notes and the 88-key keyboard on one canvas, so lane and keys always line up. */
object PracticeCanvas {

  val Range: PitchRange = PitchRange(21, 108) // A0 - C8
  /** The lane fills what the window leaves under the controls (so the piano sits at the bottom), within these limits. */
  val MinLaneHeight = 240
  val MaxLaneHeight = 1200
  val KeyboardHeight = 110
  private val NoteGapPx = 2.0

  val TrackColors: Vector[String] = Vector("#2f80ed", "#f2994a", "#27ae60", "#bb6bd9", "#eb5757", "#56ccf2")
  def color(track: Int): String = TrackColors(track % TrackColors.size)

  private def channels(hex: String): (Int, Int, Int) =
    (Integer.parseInt(hex.substring(1, 3), 16), Integer.parseInt(hex.substring(3, 5), 16), Integer.parseInt(hex.substring(5, 7), 16))

  def rgba(hex: String, alpha: Double): String = {
    val (r, g, b) = channels(hex)
    s"rgba($r,$g,$b,$alpha)"
  }

  /** `hex` moved `t` of the way to `other` (both `#rrggbb`). */
  def mix(hex: String, other: String, t: Double): String = {
    val (r, g, b) = channels(hex)
    val (r2, g2, b2) = channels(other)
    def part(a: Int, c: Int): Int = math.round(a + (c - a) * t).toInt
    f"#${part(r, r2)}%02x${part(g, g2)}%02x${part(b, b2)}%02x"
  }

  // A finger number is drawn only on a note with room for it.
  private val FingerMinHeight = 16.0
  private val FingerMinWidth = 11.0

  private val keys = KeyboardLayout.keys(Range)
  private val keyByPitch = keys.map(k => k.pitch -> k).toMap
  private val whiteCount = KeyboardLayout.whiteCount(Range)

  /** What to draw: the song, the tracks shown, where we are and which keys are lit. */
  final case class Frame(
      song: Song,
      shown: Set[Int],
      position: Double,
      pxPerBeat: Int,
      loop: LoopRange,
      held: Set[Int],
      litTrack: Map[Int, Int], // pitch -> track, for the pitches whose note is being played
      wrong: Set[Int],
      waitingFor: Set[Int],
      theme: EffectTheme,
      repeats: Repeats,
      fingers: Boolean,
      laneHeight: Int
  )

  /** `underNotes` paints the tall effects after the lane background but before the notes, so they never hide a note. */
  def draw(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame, underNotes: dom.CanvasRenderingContext2D => Unit): Unit = {
    ctx.clearRect(0, 0, width, f.laneHeight + KeyboardHeight)
    drawLane(ctx, width, f, underNotes)
    drawKeyboard(ctx, width, f)
  }

  def keyCenter(pitch: Int, width: Double): Double = x(keyByPitch(pitch), width) + w(keyByPitch(pitch), width) / 2
  def keyWidthPx(pitch: Int, width: Double): Double = w(keyByPitch(pitch), width)

  private def x(k: KeyboardLayout.Key, width: Double): Double = KeyboardLayout.leftPercent(k, whiteCount) / 100 * width
  private def w(k: KeyboardLayout.Key, width: Double): Double = KeyboardLayout.widthPercent(k, whiteCount) / 100 * width

  private def drawLane(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame, underNotes: dom.CanvasRenderingContext2D => Unit): Unit = {
    val pxPerTick = f.pxPerBeat.toDouble / f.song.beatTicks
    // Lane positions follow the tempo map, so a faster section is shorter and notes fall at one speed.
    val tempos = f.song.tempos
    val here = tempos.layout(f.position)
    def y(tick: Double): Double = f.laneHeight - (tempos.layout(tick) - here) * pxPerTick
    ctx.save()
    ctx.beginPath()
    ctx.rect(0, 0, width, f.laneHeight)
    ctx.clip()
    ctx.fillStyle = "#15171c"
    ctx.fillRect(0, 0, width, f.laneHeight)
    // A faint line left of every C marks the octaves.
    ctx.fillStyle = "#262a33"
    keys.filter(k => !k.isBlack && k.pitch % 12 == 0).foreach(k => ctx.fillRect(x(k, width), 0, 1, f.laneHeight))
    drawBeats(ctx, width, f, pxPerTick, y)
    // Loop boundaries.
    ctx.fillStyle = "#27ae60"
    ctx.fillRect(0, y(f.loop.start.toDouble) - 1, width, 2)
    ctx.fillStyle = "#f2c94c"
    ctx.fillRect(0, y(f.loop.end.toDouble) - 1, width, 2)
    // The columns of the black keys are a shade lighter, as the black keys themselves stand out on a keyboard.
    ctx.fillStyle = "rgba(255,255,255,0.04)"
    keys.filter(_.isBlack).foreach(k => ctx.fillRect(x(k, width), 0, w(k, width), f.laneHeight))
    drawBeams(ctx, width, f)
    underNotes(ctx)
    val glow = f.theme != EffectTheme.Plain
    f.song.tracks.filter(t => f.shown(t.index)).foreach { t =>
      ctx.fillStyle = color(t.index)
      if (glow) {
        ctx.shadowColor = color(t.index)
        ctx.shadowBlur = 12
      }
      t.notes.foreach { n =>
        val top = y(n.end.toDouble)
        val bottom = y(n.start.toDouble)
        if (bottom > 0 && top < f.laneHeight) {
          ctx.globalAlpha = if (n.optional) 0.5 else 1.0 // optional notes are not asked for
          keyByPitch.get(n.pitch).foreach { k =>
            val inset = if (k.isBlack) 0.5 else 1.5
            // A gap below every note keeps repeated notes of one pitch apart, even when they are only a few pixels tall.
            val height = math.max(bottom - top - NoteGapPx, 2.0)
            val left = x(k, width) + inset
            val noteWidth = w(k, width) - 2 * inset
            // Black-key notes are a darker tone with a light outline. Neighbouring notes of one pitch alternate
            // in tone, so a fast repeat reads as separate notes.
            val base = if (k.isBlack) mix(color(t.index), "#000000", 0.4) else color(t.index)
            ctx.fillStyle = if (f.repeats.alternate(n)) mix(base, "#ffffff", 0.45) else base
            ctx.fillRect(left, bottom - NoteGapPx - height, noteWidth, height)
            if (k.isBlack) {
              ctx.strokeStyle = "rgba(255,255,255,0.85)"
              ctx.lineWidth = 1
              ctx.strokeRect(left + 0.5, bottom - NoteGapPx - height + 0.5, noteWidth - 1, height - 1)
            }
            // The bright edge is where the key is struck.
            ctx.fillStyle = "rgba(255,255,255,0.85)"
            ctx.fillRect(left, bottom - NoteGapPx - math.min(2.0, height), noteWidth, math.min(2.0, height))
            if (f.fingers && height >= FingerMinHeight && noteWidth >= FingerMinWidth) n.finger.foreach { finger =>
              ctx.shadowBlur = 0
              ctx.font = "bold 12px sans-serif"
              ctx.textAlign = "center"
              ctx.lineWidth = 3
              ctx.strokeStyle = "#15171c"
              ctx.fillStyle = "#ffffff"
              val ty = bottom - NoteGapPx - 6
              ctx.strokeText(finger.toString, left + noteWidth / 2, ty)
              ctx.fillText(finger.toString, left + noteWidth / 2, ty)
            }
          }
        }
      }
      ctx.globalAlpha = 1.0
      ctx.shadowBlur = 0
    }
    drawRunBadges(ctx, width, f, y)
    ctx.restore()
  }

  /** A light column above every key that is being played. */
  private def drawBeams(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame): Unit =
    if (f.theme == EffectTheme.Neon || f.theme == EffectTheme.Sparks) {
      val beam = 120.0
      f.litTrack.foreach { (pitch, track) =>
        keyByPitch.get(pitch).foreach { k =>
          val g = ctx.createLinearGradient(0, f.laneHeight, 0, f.laneHeight - beam)
          g.addColorStop(0, rgba(color(track), 0.75))
          g.addColorStop(1, rgba(color(track), 0))
          ctx.fillStyle = g
          ctx.fillRect(x(k, width), f.laneHeight - beam, w(k, width), beam)
        }
      }
    }

  /** "x4" above a run of repeats that is short enough to read as one block. */
  private def drawRunBadges(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame, y: Double => Double): Unit = {
    ctx.font = "bold 11px sans-serif"
    ctx.textAlign = "center"
    ctx.lineWidth = 3
    ctx.strokeStyle = "#15171c"
    ctx.fillStyle = "#ffffff"
    f.repeats.runs.filter(r => f.shown(r.track)).foreach { r =>
      val top = y(r.end.toDouble)
      val bottom = y(r.start.toDouble)
      if (bottom - top < 90 && bottom > 0 && top < f.laneHeight) {
        keyByPitch.get(r.pitch).foreach { k =>
          val label = s"×${r.count}"
          val cx = x(k, width) + w(k, width) / 2
          val ty = math.max(top - 6, 12.0)
          ctx.strokeText(label, cx, ty)
          ctx.fillText(label, cx, ty)
        }
      }
    }
  }

  /** A line on every beat, stronger with a number on every bar. */
  private def drawBeats(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame, pxPerTick: Double, y: Double => Double): Unit = {
    val meters = f.song.meters
    val top = f.song.tempos.unlayout(f.song.tempos.layout(f.position) + f.laneHeight / pxPerTick)
    val firstTick = math.max(math.ceil(f.position).toInt, 0)
    val first = if (meters.beatStart(meters.beatOf(firstTick)) == firstTick) meters.beatOf(firstTick) else meters.beatOf(firstTick) + 1
    val last = meters.beatOf(math.min(math.floor(top), Int.MaxValue.toDouble).toInt)
    ctx.font = "11px sans-serif"
    ctx.textAlign = "left"
    (first to last).foreach { i =>
      val tick = meters.beatStart(i)
      val yy = y(tick.toDouble)
      val isBar = meters.isBarLine(tick)
      ctx.fillStyle = if (isBar) "#3a4050" else "#1f232b"
      ctx.fillRect(0, yy, width, 1)
      if (isBar) {
        ctx.fillStyle = "#7d869c"
        ctx.fillText(s"${meters.barOf(tick) + 1}", 4, yy - 3)
      }
    }
  }

  private def drawKeyboard(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame): Unit = {
    ctx.save()
    ctx.translate(0, f.laneHeight)
    def fill(k: KeyboardLayout.Key): String =
      if (f.wrong(k.pitch)) "#d93025"
      else if (f.held(k.pitch)) {
        f.litTrack.get(k.pitch).filter(_ => f.theme != EffectTheme.Plain) match {
          case Some(track) => if (k.isBlack) color(track) else mix(color(track), "#ffffff", 0.55)
          case None        => if (k.isBlack) "#2f6fb0" else "#9ad0ff"
        }
      }
      else if (f.waitingFor(k.pitch)) (if (k.isBlack) "#d4a017" else "#ffe08a")
      else if (k.isBlack) "#222"
      else "#fff"
    keys.filter(!_.isBlack).foreach { k =>
      ctx.fillStyle = fill(k)
      ctx.fillRect(x(k, width), 0, w(k, width), KeyboardHeight)
      ctx.strokeStyle = "#333"
      ctx.lineWidth = 1
      ctx.strokeRect(x(k, width) + 0.5, 0.5, w(k, width) - 1, KeyboardHeight - 1)
      if (k.pitch % 12 == 0) {
        ctx.fillStyle = "#666"
        ctx.font = "10px sans-serif"
        ctx.textAlign = "center"
        ctx.fillText(s"C${k.pitch / 12 - 1}", x(k, width) + w(k, width) / 2, KeyboardHeight - 6)
      }
    }
    keys.filter(_.isBlack).foreach { k =>
      ctx.fillStyle = fill(k)
      ctx.fillRect(x(k, width), 0, w(k, width), KeyboardHeight * KeyboardLayout.BlackHeightRatio)
    }
    // The key line: where a block must be when its key is played.
    ctx.fillStyle = "#c0392b"
    ctx.fillRect(0, -1, width, 2)
    ctx.restore()
  }
}
