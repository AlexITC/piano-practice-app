package sightreading.frontend.ui

import org.scalajs.dom

import sightreading.shared.{KeyboardLayout, PitchRange, Song}

/** Draws the falling notes and the 88-key keyboard on one canvas, so lane and keys always line up. */
object PracticeCanvas {

  val Range: PitchRange = PitchRange(21, 108) // A0 - C8
  val LaneHeight = 400
  val KeyboardHeight = 110
  val TotalHeight: Int = LaneHeight + KeyboardHeight
  private val PxPerBeat = 80.0

  val TrackColors: Vector[String] = Vector("#2f80ed", "#f2994a", "#27ae60", "#bb6bd9", "#eb5757", "#56ccf2")
  def color(track: Int): String = TrackColors(track % TrackColors.size)

  private val keys = KeyboardLayout.keys(Range)
  private val whiteCount = KeyboardLayout.whiteCount(Range)

  /** Ticks visible above the key line. */
  def visibleTicks(ppq: Int): Double = LaneHeight / PxPerBeat * ppq

  /** What to draw: the song, the selected tracks, where we are and which keys are lit. */
  final case class Frame(
      song: Song,
      selected: Set[Int],
      position: Double,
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
    ctx.save()
    ctx.beginPath()
    ctx.rect(0, 0, width, LaneHeight)
    ctx.clip()
    ctx.fillStyle = "#15171c"
    ctx.fillRect(0, 0, width, LaneHeight)
    // A faint line left of every C marks the octaves.
    ctx.fillStyle = "#262a33"
    keys.filter(k => !k.isBlack && k.pitch % 12 == 0).foreach(k => ctx.fillRect(x(k, width), 0, 1, LaneHeight))
    val pxPerTick = PxPerBeat / f.song.ppq
    val byPitch = keys.map(k => k.pitch -> k).toMap
    f.song.tracks.filter(t => f.selected(t.index)).foreach { t =>
      ctx.fillStyle = color(t.index)
      ctx.strokeStyle = "#ffffff"
      ctx.lineWidth = 1
      t.notes.foreach { n =>
        val top = LaneHeight - (n.end - f.position) * pxPerTick
        val bottom = LaneHeight - (n.start - f.position) * pxPerTick
        if (bottom > 0 && top < LaneHeight) {
          byPitch.get(n.pitch).foreach { k =>
            val inset = if (k.isBlack) 0.5 else 1.5
            val height = math.max(bottom - top - 2, 6)
            ctx.beginPath()
            ctx.rect(x(k, width) + inset, bottom - 1 - height, w(k, width) - 2 * inset, height)
            ctx.fill()
            ctx.stroke()
          }
        }
      }
    }
    ctx.restore()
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
