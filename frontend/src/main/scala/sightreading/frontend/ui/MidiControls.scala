package sightreading.frontend.ui

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.input.MidiInput
import sightreading.shared.MidiText

object MidiControls {

  /** Status line, a "Try again" button after a denial, and a device picker for several devices. Connects on mount. The virtual keyboard works whatever happens here. */
  def apply(midi: MidiInput, keyboardFallback: Boolean = true): HtmlElement = {
    val firefox = MidiText.isFirefox(dom.window.navigator.userAgent)
    div(
      marginTop := "12px",
      midi.bindings,
      onMountCallback(_ => midi.connect()),
      button(
        tpe := "button",
        "Try again",
        display <-- midi.status.map(st => if (MidiText.showRetry(st, firefox)) "inline-block" else "none"),
        onClick --> { _ => midi.connect(retry = true) }
      ),
      label(
        display <-- midi.devices.map(d => if (MidiText.showPicker(d)) "inline-block" else "none"),
        "MIDI device: ",
        select(
          maxWidth := "20em",
          // A focused SELECT swallows the computer-key shortcuts, so drop focus after a change.
          inContext { el =>
            onChange.mapToValue --> { v =>
              el.ref.blur()
              midi.select(Option(v).filter(_.nonEmpty))
            }
          },
          option(value := "", "No device selected"),
          children <-- midi.devices.map(_.map(d => option(value := d.id, d.name))),
          // Re-assert the value after the options (re)render, so it follows `selected` including auto-select.
          value <-- midi.selected.combineWith(midi.devices).map { case (sel, _) => sel.getOrElse("") }
        )
      ),
      span(
        marginLeft := "12px",
        color := "#666",
        role := "status",
        aria.live := "polite",
        child.text <-- midi.status.combineWith(midi.devices, midi.selected).map((st, d, sel) => MidiText.message(st, d, sel, keyboardFallback, firefox))
      )
    )
  }
}
