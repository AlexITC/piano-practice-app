package sightreading.frontend.ui

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.shared.{LoopRange, Song}

/**
 * The whole song in one strip: its notes, the loop region with two handles, and where the song is now.
 * Dragging snaps to whole bars (hold Shift for beats). Dragging a handle moves that end of the loop; dragging inside a loop that is not the whole song slides it,
 * keeping its length; dragging elsewhere selects a new region; a plain click moves the song position there.
 */
final class TimelineStrip(song: Song, loop: () => LoopRange, onSelect: LoopRange => Unit, onSeek: Int => Unit) {

  private val Height = 48
  private val GrabPx = 8.0
  private val MinDragPx = 4.0
  private val LabelPx = 28.0

  private enum Drag {
    case Start, End
    case Fresh(anchorTick: Int, anchorX: Double)
    case Slide(anchorTick: Int, anchorX: Double, from: LoopRange)
  }

  private var drag = Option.empty[Drag]
  private var draft = Option.empty[LoopRange]

  private val lowest = song.tracks.flatMap(_.notes).map(_.pitch).minOption.getOrElse(0)
  private val highest = math.max(song.tracks.flatMap(_.notes).map(_.pitch).maxOption.getOrElse(0), lowest + 1)

  val element: HtmlElement = {
    val c = canvasTag(
      display.block,
      width := "100%",
      height := s"${Height}px",
      styleProp("touch-action") := "none",
      cursor := "ew-resize",
      // A gap under the strip shows where it ends and the falling notes begin.
      marginBottom := "8px"
    )
    def localX(ev: dom.MouseEvent): Double = ev.clientX - c.ref.getBoundingClientRect().left
    def tickAt(px: Double): Int = (px / math.max(c.ref.clientWidth, 1) * song.lengthTicks).round.toInt
    def pxOf(tick: Int): Double = tick.toDouble / song.lengthTicks * c.ref.clientWidth
    c.amend(
      onPointerDown --> { ev =>
        val px = localX(ev)
        val r = loop()
        drag = Some(
          if (math.abs(px - pxOf(r.start)) <= GrabPx) Drag.Start
          else if (math.abs(px - pxOf(r.end)) <= GrabPx) Drag.End
          else if (r != LoopRange.full(song) && px > pxOf(r.start) && px < pxOf(r.end)) Drag.Slide(tickAt(px), px, r)
          else Drag.Fresh(tickAt(px), px)
        )
        c.ref.setPointerCapture(ev.pointerId)
      },
      onPointerMove --> { ev =>
        drag.foreach { d =>
          val px = localX(ev)
          val t = tickAt(px)
          val r = loop()
          val edge = if (ev.shiftKey) t else LoopRange.nearestBar(t, song)
          d match {
            case Drag.Start => draft = Some(LoopRange.clamp(math.min(edge, song.meters.beatBefore(r.end)), r.end, song))
            case Drag.End   => draft = Some(LoopRange.clamp(r.start, math.max(edge, song.meters.beatAfter(r.start)), song))
            case Drag.Fresh(anchor, anchorX) =>
              if (math.abs(px - anchorX) >= MinDragPx)
                draft = Some(if (ev.shiftKey) LoopRange.clamp(math.min(anchor, t), math.max(anchor, t), song) else LoopRange.wholeBars(anchor, t, song))
            case Drag.Slide(anchor, anchorX, from) =>
              if (math.abs(px - anchorX) >= MinDragPx) draft = Some(LoopRange.shifted(from, t - anchor, song))
          }
        }
      },
      onPointerUp --> { _ =>
        // A press that never became a drag is a click: go to that position.
        if (draft.isEmpty) drag.foreach {
          case Drag.Fresh(tick, _)    => onSeek(tick)
          case Drag.Slide(tick, _, _) => onSeek(tick)
          case _                      => ()
        }
        draft.foreach(onSelect)
        draft = None
        drag = None
      },
      onPointerCancel --> { _ =>
        draft = None
        drag = None
      }
    )
    c
  }

  def draw(position: Double, shown: Set[Int]): Unit = {
    val c = element.ref.asInstanceOf[dom.HTMLCanvasElement]
    val cssWidth = c.clientWidth.toDouble
    val dpr = dom.window.devicePixelRatio
    val pxW = math.round(cssWidth * dpr).toInt
    val pxH = math.round(Height * dpr).toInt
    if (c.width != pxW || c.height != pxH) {
      c.width = pxW
      c.height = pxH
    }
    val ctx = c.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0)
    val len = song.lengthTicks.toDouble
    def px(tick: Double): Double = tick / len * cssWidth
    ctx.fillStyle = "#15171c"
    ctx.fillRect(0, 0, cssWidth, Height)
    ctx.fillStyle = "#2a2f3a"
    val bars = song.meters.barCount(song.lengthTicks)
    (0 until bars).foreach(b => ctx.fillRect(px(song.meters.barStart(b).toDouble), 0, 1, Height))
    song.tracks.filter(t => shown(t.index)).foreach { t =>
      ctx.fillStyle = PracticeCanvas.color(t.index)
      t.notes.foreach { n =>
        val yy = (Height - 6) - (n.pitch - lowest).toDouble / (highest - lowest) * (Height - 10)
        ctx.fillRect(px(n.start.toDouble), yy, math.max(px((n.end - n.start).toDouble), 1.5), 2)
      }
    }
    // Bar numbers, as sparse as the width needs so they never touch.
    val every = Iterator.iterate(1)(_ * 2).find(n => px(n.toDouble * song.lengthTicks / bars) >= LabelPx).getOrElse(1)
    ctx.fillStyle = "#8a93a6"
    ctx.font = "10px sans-serif"
    (0 until bars by every).foreach(b => ctx.fillText((b + 1).toString, px(song.meters.barStart(b).toDouble) + 2, 10))
    val r = draft.getOrElse(loop())
    ctx.fillStyle = "rgba(255,255,255,0.12)"
    ctx.fillRect(px(r.start.toDouble), 0, px((r.end - r.start).toDouble), Height)
    ctx.fillStyle = "#27ae60"
    ctx.fillRect(px(r.start.toDouble) - 1, 0, 4, Height)
    ctx.fillStyle = "#f2c94c"
    ctx.fillRect(px(r.end.toDouble) - 3, 0, 4, Height)
    ctx.fillStyle = "#eb5757"
    ctx.fillRect(px(math.max(position, 0.0)) - 1, 0, 2, Height)
    ctx.strokeStyle = "#5a6275"
    ctx.lineWidth = 1
    ctx.strokeRect(0.5, 0.5, cssWidth - 1, Height - 1)
  }
}
