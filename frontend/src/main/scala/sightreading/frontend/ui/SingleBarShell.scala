package sightreading.frontend.ui

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.input.MidiInput
import sightreading.frontend.ui.PracticeControls.Ctx

/**
 * The practice page's controls as one compact bar and a settings popover. The popover overlays what is below the
 * bar, so opening it never moves the lane. Each group inside it is a [[PracticeControls]] view.
 */
object SingleBarShell {

  def apply(c: Ctx, sound: SoundControls.Model, midi: MidiInput, open: Var[Boolean]): HtmlElement = {
    val gear: Button = button(
      tpe := "button",
      cls := "gear",
      cls("on") <-- open.signal,
      title := "Open the settings.",
      aria.label := "Settings",
      aria.expanded <-- open.signal,
      "⚙",
      onClick --> { _ => open.update(!_) }
    )
    def section(name: String, hint: String, content: HtmlElement): HtmlElement =
      div(cls := "sec", h3(name, span(hint)), content)
    val popover: HtmlElement = div(
      cls := "ppop",
      role := "dialog",
      aria.label := "Settings",
      display <-- open.signal.map(o => if (o) "block" else "none"),
      PracticeControls.blurButtons,
      section("Practice", "How the song waits", PracticeControls.practiceGroup(c)),
      section("Look", "How it is drawn", PracticeControls.lookGroup(c)),
      section("Sound and MIDI", "What you hear and play", PracticeControls.soundGroup(c, sound, midi)),
      section("Loop", "Exact positions", PracticeControls.loopGroup(c)),
      section("Tools", "Recording, shortcuts, saving", PracticeControls.toolsGroup(c))
    )
    val closeOutside: scala.scalajs.js.Function1[dom.Event, Unit] = { ev =>
      val inside = ev.target match {
        case n: dom.Node => popover.ref.contains(n) || gear.ref.contains(n)
        case _           => false
      }
      if (open.now() && !inside) open.set(false)
    }
    val closeOnEscape: scala.scalajs.js.Function1[dom.KeyboardEvent, Unit] = ev => if (open.now() && ev.key == "Escape") open.set(false)

    div(
      cls := "pshell",
      onMountCallback { _ =>
        dom.window.addEventListener("pointerdown", closeOutside, true)
        dom.window.addEventListener("keydown", closeOnEscape)
      },
      onUnmountCallback { _ =>
        dom.window.removeEventListener("pointerdown", closeOutside, true)
        dom.window.removeEventListener("keydown", closeOnEscape)
      },
      div(
        cls := "pbar",
        PracticeControls.blurButtons,
        PracticeControls.playButton(c),
        label("Mode"),
        PracticeControls.modeSelect(c),
        PracticeControls.tempo(c),
        PracticeControls.restartButton(c),
        span(cls := "sep"),
        PracticeControls.loopLabel(c),
        PracticeControls.loopSteps(c),
        PracticeControls.loopSize(c),
        PracticeControls.loopPresets(c),
        PracticeControls.loopHere(c),
        span(
          cls := "right",
          SoundControls.muteBox(sound),
          MidiControls.dot(midi, keyboardFallback = false),
          gear
        )
      ),
      popover
    )
  }
}
