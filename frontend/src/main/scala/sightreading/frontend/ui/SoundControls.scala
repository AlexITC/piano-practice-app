package sightreading.frontend.ui

import com.raquo.laminar.api.L.*

import sightreading.frontend.audio.{SoundSettings, Synth}
import sightreading.shared.SoundPolicy

object SoundControls {

  /** The saved sound settings of a page, applied to its synth. The views below share one of these. */
  final class Model(val synth: Synth) {
    val muted: Var[Boolean] = Var(SoundSettings.loadMuted())
    val piano: Var[Boolean] = Var(SoundSettings.loadPianoSamples())
    synth.setMuted(muted.now())
    synth.setPianoSamples(piano.now())
  }

  /** A mute toggle and the "enable sound" hint (audio starts on the first gesture, see App). Applies the saved mute setting to the synth. */
  def apply(synth: Synth): HtmlElement = {
    val model = new Model(synth)
    div(
      marginTop := "12px",
      muteBox(model).amend(marginLeft := "12px"),
      pianoBox(model).amend(marginLeft := "12px"),
      hint(model).amend(marginLeft := "12px", display.inlineBlock, verticalAlign := "top", minHeight := "1.4em"),
      credit.amend(marginLeft := "12px")
    )
  }

  def muteBox(model: Model): HtmlElement =
    label(
      title := "Silence the sound from this page. Your piano still sounds as usual.",
      input(
        tpe := "checkbox",
        checked <-- model.muted.signal,
        // A focused INPUT swallows the computer-key shortcuts (VirtualKeyboard ignores INPUT targets),
        // so never let the checkbox keep focus after a change.
        inContext { el =>
          onChange.mapToChecked --> { m =>
            el.ref.blur()
            model.muted.set(m)
            model.synth.setMuted(m)
            SoundSettings.saveMuted(m)
          }
        }
      ),
      " Mute"
    )

  def pianoBox(model: Model): HtmlElement =
    label(
      title := "On: recorded grand piano. Off: a plain synth sound, useful to tell if a sound oddity comes from the samples.",
      input(
        tpe := "checkbox",
        checked <-- model.piano.signal,
        inContext { el =>
          onChange.mapToChecked --> { on =>
            el.ref.blur()
            model.piano.set(on)
            model.synth.setPianoSamples(on)
            SoundSettings.savePianoSamples(on)
          }
        }
      ),
      " Piano sound"
    )

  /** "Click anywhere to enable sound" until audio runs, "Muted." while muted, else empty. */
  def hint(model: Model): HtmlElement =
    span(
      color := "#666",
      title := "Browsers keep audio off until you click or press a key.",
      role := "status",
      aria.live := "polite",
      child.text <-- model.synth.isRunning.combineWith(model.muted.signal).map { (running, m) =>
        if (SoundPolicy.hintVisible(model.synth.isAvailable, running, m)) "Click anywhere to enable sound"
        else if (m) "Muted."
        else ""
      }
    )

  def credit: HtmlElement =
    span(
      color := "#666",
      fontSize := "0.85em",
      "Piano: ",
      a(
        href := "https://sfzinstruments.github.io/pianos/salamander",
        target := "_blank",
        rel := "noopener",
        color := "#666",
        title := "The piano samples are Salamander Grand Piano by Alexander Holm, CC BY 3.0.",
        "Salamander Grand Piano"
      ),
      " by Alexander Holm, CC BY 3.0"
    )
}
