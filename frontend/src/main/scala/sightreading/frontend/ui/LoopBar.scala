package sightreading.frontend.ui

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.shared.VideoLoop

/**
 * A video's whole length in one strip: the loop region with two handles and where the video is now.
 * Dragging a handle moves that end, dragging elsewhere selects a new region, a plain click seeks there.
 */
final class LoopBar(duration: () => Double, loop: () => VideoLoop, onSelect: VideoLoop => Unit, onSeek: Double => Unit) {

  private val Height = 36
  private val GrabPx = 8.0
  private val MinDragPx = 4.0

  private enum Drag {
    case Start, End
    case Fresh(anchor: Double, anchorX: Double)
  }

  private var drag = Option.empty[Drag]
  private var draft = Option.empty[VideoLoop]

  val element: HtmlElement = {
    val c = canvasTag(display.block, width := "100%", height := s"${Height}px", styleProp("touch-action") := "none", cursor := "ew-resize")
    def localX(ev: dom.MouseEvent): Double = ev.clientX - c.ref.getBoundingClientRect().left
    def timeAt(px: Double): Double = math.min(math.max(px / math.max(c.ref.clientWidth, 1), 0.0), 1.0) * duration()
    def pxOf(t: Double): Double = t / math.max(duration(), 0.001) * c.ref.clientWidth
    c.amend(
      onPointerDown --> { ev =>
        val px = localX(ev)
        val r = loop()
        drag = Some(
          if (math.abs(px - pxOf(r.start)) <= GrabPx) Drag.Start
          else if (math.abs(px - pxOf(r.end)) <= GrabPx) Drag.End
          else Drag.Fresh(timeAt(px), px)
        )
        c.ref.setPointerCapture(ev.pointerId)
      },
      onPointerMove --> { ev =>
        drag.foreach { d =>
          val px = localX(ev)
          val t = timeAt(px)
          val r = loop()
          d match {
            case Drag.Start => draft = Some(VideoLoop.clamp(math.min(t, r.end - VideoLoop.MinLength), r.end, duration()))
            case Drag.End   => draft = Some(VideoLoop.clamp(r.start, math.max(t, r.start + VideoLoop.MinLength), duration()))
            case Drag.Fresh(anchor, anchorX) =>
              if (math.abs(px - anchorX) >= MinDragPx) draft = Some(VideoLoop.clamp(math.min(anchor, t), math.max(anchor, t), duration()))
          }
        }
      },
      onPointerUp --> { _ =>
        // A press that never became a drag is a click: go to that time.
        if (draft.isEmpty) drag.foreach {
          case Drag.Fresh(t, _) => onSeek(t)
          case _                => ()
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

  def draw(position: Double): Unit = {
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
    def px(t: Double): Double = t / math.max(duration(), 0.001) * cssWidth
    ctx.fillStyle = "#15171c"
    ctx.fillRect(0, 0, cssWidth, Height)
    val r = draft.getOrElse(loop())
    ctx.fillStyle = "rgba(255,255,255,0.16)"
    ctx.fillRect(px(r.start), 0, px(r.end) - px(r.start), Height)
    ctx.fillStyle = "#27ae60"
    ctx.fillRect(px(r.start) - 1, 0, 4, Height)
    ctx.fillStyle = "#f2c94c"
    ctx.fillRect(px(r.end) - 3, 0, 4, Height)
    ctx.fillStyle = "#eb5757"
    ctx.fillRect(px(position) - 1, 0, 2, Height)
  }
}
