package sightreading.frontend.ui

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.input.{MidiInput, MidiOutput}
import sightreading.shared.{MidiStatus, MidiText}

object MidiControls {

  private val firefox: Boolean = MidiText.isFirefox(dom.window.navigator.userAgent)

  /** Connects on mount and keeps the device list current. Attach it once, to an element that is always mounted. */
  def connection(midi: MidiInput): Modifier[HtmlElement] = Seq(midi.bindings, connect(midi))

  /** Asks for access when mounted, leaving cleanup to whoever owns `midi` (a part that is rebuilt must not dispose it). */
  def connect(midi: MidiInput): Modifier[HtmlElement] = onMountCallback(_ => midi.connect())

  def message(midi: MidiInput, keyboardFallback: Boolean): Signal[String] =
    midi.status.combineWith(midi.devices, midi.selected).map((st, d, sel) => MidiText.message(st, d, sel, keyboardFallback, firefox))

  /** Status line, a "Try again" button after a denial, and a device picker for several devices. Connects on mount. The virtual keyboard works whatever happens here. */
  def apply(midi: MidiInput, keyboardFallback: Boolean = true): HtmlElement =
    div(
      marginTop := "12px",
      connection(midi),
      tryAgain(midi),
      picker(midi),
      statusText(midi, keyboardFallback).amend(marginLeft := "12px")
    )

  def tryAgain(midi: MidiInput): HtmlElement =
    button(
      tpe := "button",
      "Try again",
      title := "Look for your piano again after plugging it in or allowing access.",
      display <-- midi.status.map(st => if (MidiText.showRetry(st, firefox)) "inline-block" else "none"),
      onClick --> { _ => midi.connect(retry = true) }
    )

  def picker(midi: MidiInput): HtmlElement =
    label(
      title := "Choose which MIDI device to play with.",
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
    )

  /** Which MIDI output the app's own sound goes to; only shown when there is more than one. */
  def outputPicker(out: MidiOutput): HtmlElement =
    label(
      title := "Choose which MIDI output receives the song's sound. It is picked by the name of your piano when it can be.",
      display <-- out.devices.map(d => if (MidiText.showPicker(d)) "inline-block" else "none"),
      "MIDI output: ",
      select(
        maxWidth := "20em",
        inContext { el =>
          onChange.mapToValue --> { v =>
            el.ref.blur()
            out.select(Option(v).filter(_.nonEmpty))
          }
        },
        children <-- out.devices.map(_.map(d => option(value := d.id, d.name))),
        value <-- out.selected.combineWith(out.devices).map { case (sel, _) => sel.getOrElse("") }
      )
    )

  def statusText(midi: MidiInput, keyboardFallback: Boolean): HtmlElement =
    span(
      color := "#666",
      title := "Whether the browser can see your piano.",
      role := "status",
      aria.live := "polite",
      child.text <-- message(midi, keyboardFallback)
    )

  /** A small dot: green while a device is connected, red otherwise, with the full status as its tooltip. Also connects, so keep it mounted; the caller attaches `midi.bindings` once. */
  def dot(midi: MidiInput, keyboardFallback: Boolean): HtmlElement = {
    val connected = midi.status.combineWith(midi.devices, midi.selected).map { (st, d, sel) =>
      st == MidiStatus.Ready && sel.exists(id => d.exists(_.id == id))
    }
    span(
      cls := "midi-dot",
      role := "img",
      connect(midi),
      backgroundColor <-- connected.map(c => if (c) "#2eaa5a" else "#e5484d"),
      title <-- message(midi, keyboardFallback),
      aria.label <-- message(midi, keyboardFallback)
    )
  }
}
