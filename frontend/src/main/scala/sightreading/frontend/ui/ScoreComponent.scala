package sightreading.frontend.ui

import scala.scalajs.js

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.notation.{Highlight, ScoreView}
import sightreading.shared.{Hand, Score, Step}

object ScoreComponent {

  private final case class RenderKey(
      past: Vector[Step],
      window: Vector[Step],
      steps: Int,
      remaining: List[Int],
      hand: Hand,
      highlight: Highlight,
      fonts: Int
  )

  /** Bumped once the page's fonts (VexFlow's music font) are ready, to redraw if the first draw raced them. */
  private def fontsReady: EventStream[Unit] = {
    val fonts = dom.document.asInstanceOf[js.Dynamic].fonts
    if (js.isUndefined(fonts)) EventStream.empty
    else EventStream.fromJsPromise(fonts.ready.asInstanceOf[js.Promise[js.Any]]).mapTo(())
  }

  def apply(score: Signal[Score], hand: Signal[Hand], highlight: Signal[Highlight]): HtmlElement = {
    val redraw = fontsReady.scanLeft(0)((n, _) => n + 1)
    // Animate only the single step that follows the last drawing, with the hand unchanged. Wrong presses, partial
    // steps, hand changes and redraws all render without animation.
    var lastSteps = 0
    var lastHand = Option.empty[Hand]
    div(
      cls := "score",
      inContext { el =>
        // Only what is drawn counts: a key release or a pressed-key change leaves the SVG (and a running slide) alone.
        val inputs = score.combineWith(hand, highlight, redraw).map {
          (sc, h, hl, n) => (RenderKey(sc.past, sc.window, sc.steps, sc.remaining, h, hl, n), sc)
        }
        inputs.distinctBy(_._1) --> Observer[(RenderKey, Score)] {
          case (key, sc) =>
            val (h, hl) = (key.hand, key.highlight)
            val animate = sc.steps == lastSteps + 1 && lastHand.contains(h)
            lastSteps = sc.steps
            lastHand = Some(h)
            ScoreView.render(el.ref, h, sc.past, sc.window, sc.steps, sc.remaining, hl, animate)
        }
      }
    )
  }
}
