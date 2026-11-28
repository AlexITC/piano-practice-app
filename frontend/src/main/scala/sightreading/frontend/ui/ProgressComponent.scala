package sightreading.frontend.ui

import com.raquo.laminar.api.L.*

import sightreading.shared.{Progress, RecordGroup}

object ProgressComponent {

  /** The streak and the record of the current hand group, with a "Reset record" button (the caller confirms). */
  def apply(progress: Signal[Progress], group: Signal[RecordGroup], onReset: () => Unit): HtmlElement = {
    p(
      "Streak: ",
      child.text <-- progress.map(_.streak.toString),
      child.text <-- group.map {
        case RecordGroup.Single => " | Record (single hand): "
        case RecordGroup.Both   => " | Record (both hands): "
      },
      child.text <-- progress.combineWith(group).map((pr, g) => pr.record(g).toString),
      button(
        tpe := "button",
        marginLeft := "12px",
        "Reset record",
        inContext { el =>
          onClick --> { _ =>
            // Do not keep focus: a focused button would swallow computer-key shortcuts.
            el.ref.blur()
            onReset()
          }
        }
      )
    )
  }
}
