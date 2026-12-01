package sightreading.frontend.ui

import com.raquo.laminar.api.L.*

import sightreading.frontend.audio.{SoundSettings, Synth}
import sightreading.shared.SoundPolicy

object SoundControls {

  /** A mute toggle and the "enable sound" hint (audio starts on the first gesture, see App). Applies the saved mute setting to the synth. */
  def apply(synth: Synth): HtmlElement = {
    val muted = Var(SoundSettings.loadMuted())
    synth.setMuted(muted.now())
    val piano = Var(SoundSettings.loadPianoSamples())
    synth.setPianoSamples(piano.now())

    div(
      marginTop := "12px",
      label(
        marginLeft := "12px",
        input(
          tpe := "checkbox",
          checked <-- muted.signal,
          // A focused INPUT swallows the computer-key shortcuts (VirtualKeyboard ignores INPUT targets),
          // so never let the checkbox keep focus after a change.
          inContext { el =>
            onChange.mapToChecked --> { m =>
              el.ref.blur()
              muted.set(m)
              synth.setMuted(m)
              SoundSettings.saveMuted(m)
            }
          }
        ),
        " Mute"
      ),
      label(
        marginLeft := "12px",
        title := "Off: the plain synth sound the app had before, to tell whether an oddity comes from the sound",
        input(
          tpe := "checkbox",
          checked <-- piano.signal,
          inContext { el =>
            onChange.mapToChecked --> { on =>
              el.ref.blur()
              piano.set(on)
              synth.setPianoSamples(on)
              SoundSettings.savePianoSamples(on)
            }
          }
        ),
        " Piano sound"
      ),
      span(
        marginLeft := "12px",
        display := "inline-block",
        verticalAlign := "top", // an empty inline-block changes the line baseline and shifts the layout
        minHeight := "1.4em",
        color := "#666",
        role := "status",
        aria.live := "polite",
        child.text <-- synth.isRunning.combineWith(muted.signal).map { (running, m) =>
          if (SoundPolicy.hintVisible(synth.isAvailable, running, m)) "Click anywhere to enable sound"
          else if (m) "Muted."
          else ""
        }
      ),
      span(
        marginLeft := "12px",
        color := "#666",
        fontSize := "0.85em",
        "Piano: ",
        a(
          href := "https://sfzinstruments.github.io/pianos/salamander",
          target := "_blank",
          rel := "noopener",
          color := "#666",
          "Salamander Grand Piano"
        ),
        " by Alexander Holm, CC BY 3.0"
      )
    )
  }
}
