package sightreading.frontend.ui

import org.scalajs.dom

import sightreading.shared.{KeyboardLayout, LoopRange, PitchRange, Song}

/** Draws the falling notes and the 88-key keyboard on one canvas, so lane and keys always line up. */
object PracticeCanvas {

  val Range: PitchRange = PitchRange(21, 108) // A0 - C8
  val LaneHeight = 400
  val KeyboardHeight = 110
  val TotalHeight: Int = LaneHeight + KeyboardHeight
  val DefaultPxPerBeat = 120
  val MinPxPerBeat = 40
  val MaxPxPerBeat = 300
  private val NoteGapPx = 2.0

  val TrackColors: Vector[String] = Vector("#2f80ed", "#f2994a", "#27ae60", "#bb6bd9", "#eb5757", "#56ccf2")
  def color(track: Int): String = TrackColors(track % TrackColors.size)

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
      wrong: Set[Int],
      waitingFor: Set[Int]
  )

  def draw(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame): Unit = {
    ctx.clearRect(0, 0, width, TotalHeight)
    drawLane(ctx, width, f)
    drawKeyboard(ctx, width, f)
  }

  private def x(k: KeyboardLayout.Key, width: Double): Double = KeyboardLayout.leftPercent(k, whiteCount) / 100 * width
  private def w(k: KeyboardLayout.Key, width: Double): Double = KeyboardLayout.widthPercent(k, whiteCount) / 100 * width

  private def drawLane(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame): Unit = {
    val pxPerTick = f.pxPerBeat.toDouble / f.song.beatTicks
    def y(tick: Double): Double = LaneHeight - (tick - f.position) * pxPerTick
    ctx.save()
    ctx.beginPath()
    ctx.rect(0, 0, width, LaneHeight)
    ctx.clip()
    ctx.fillStyle = "#15171c"
    ctx.fillRect(0, 0, width, LaneHeight)
    // A faint line left of every C marks the octaves.
    ctx.fillStyle = "#262a33"
    keys.filter(k => !k.isBlack && k.pitch % 12 == 0).foreach(k => ctx.fillRect(x(k, width), 0, 1, LaneHeight))
    drawBeats(ctx, width, f, pxPerTick)
    // Loop boundaries.
    ctx.fillStyle = "#27ae60"
    ctx.fillRect(0, y(f.loop.start.toDouble) - 1, width, 2)
    ctx.fillStyle = "#f2c94c"
    ctx.fillRect(0, y(f.loop.end.toDouble) - 1, width, 2)
    f.song.tracks.filter(t => f.shown(t.index)).foreach { t =>
      ctx.fillStyle = color(t.index)
      t.notes.foreach { n =>
        val top = y(n.end.toDouble)
        val bottom = y(n.start.toDouble)
        if (bottom > 0 && top < LaneHeight) {
          keyByPitch.get(n.pitch).foreach { k =>
            val inset = if (k.isBlack) 0.5 else 1.5
            // A gap below every note keeps repeated notes of one pitch apart, even when they are only a few pixels tall.
            val height = math.max(bottom - top - NoteGapPx, 2.0)
            val left = x(k, width) + inset
            val noteWidth = w(k, width) - 2 * inset
            ctx.fillStyle = color(t.index)
            ctx.fillRect(left, bottom - NoteGapPx - height, noteWidth, height)
            // The bright edge is where the key is struck.
            ctx.fillStyle = "rgba(255,255,255,0.85)"
            ctx.fillRect(left, bottom - NoteGapPx - math.min(2.0, height), noteWidth, math.min(2.0, height))
          }
        }
      }
    }
    ctx.restore()
  }

  /** A line on every beat, stronger with a number on every bar. */
  private def drawBeats(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame, pxPerTick: Double): Unit = {
    val beat = f.song.beatTicks
    val visibleTicks = LaneHeight / pxPerTick
    val first = math.max(math.ceil(f.position / beat).toInt, 0)
    val last = math.floor((f.position + visibleTicks) / beat).toInt
    ctx.font = "11px sans-serif"
    ctx.textAlign = "left"
    (first to last).foreach { i =>
      val tick = i * beat
      val yy = LaneHeight - (tick - f.position) * pxPerTick
      val isBar = tick % f.song.barTicks == 0
      ctx.fillStyle = if (isBar) "#3a4050" else "#1f232b"
      ctx.fillRect(0, yy, width, 1)
      if (isBar) {
        ctx.fillStyle = "#7d869c"
        ctx.fillText(s"${tick / f.song.barTicks + 1}", 4, yy - 3)
      }
    }
  }

  private def drawKeyboard(ctx: dom.CanvasRenderingContext2D, width: Double, f: Frame): Unit = {
    ctx.save()
    ctx.translate(0, LaneHeight)
    def fill(k: KeyboardLayout.Key): String =
      if (f.wrong(k.pitch)) "#d93025"
      else if (f.held(k.pitch)) (if (k.isBlack) "#2f6fb0" else "#9ad0ff")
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
