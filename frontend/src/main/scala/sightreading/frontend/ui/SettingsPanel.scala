package sightreading.frontend.ui

import com.raquo.laminar.api.L.*

import sightreading.shared.{Hand, NoteLanguage, PracticeSettings}

/** Hand mode control. Every change goes through `changed`, which the caller applies. */
object SettingsPanel {

  // A focused select swallows the computer-key shortcuts (VirtualKeyboard ignores SELECT targets), so never let
  // it keep focus after a change, Escape or Enter.
  private def blurring: Modifier[HtmlElement] = Seq(
    inContext[HtmlElement](el => onKeyDown.filter(ev => ev.key == "Escape" || ev.key == "Enter") --> { _ => el.ref.blur() }),
    inContext[HtmlElement](el => onChange --> { _ => el.ref.blur() })
  )

  def apply(
      settings: Var[PracticeSettings],
      changed: PracticeSettings => Unit,
      language: Var[NoteLanguage],
      languageChanged: NoteLanguage => Unit
  ): HtmlElement = {

    div(
      label(forId := "hand", "Hand: "),
      select(
        idAttr := "hand",
        nameAttr := "hand",
        Hand.values.toSeq.map(h => option(h.toString, value := h.toString)),
        value <-- settings.signal.map(_.hand.toString),
        onChange.mapToValue.map(Hand.valueOf) --> { h => changed(settings.now().copy(hand = h)) },
        blurring
      ),
      label(marginLeft := "16px", forId := "note-names", "Note names: "),
      select(
        idAttr := "note-names",
        nameAttr := "note-names",
        NoteLanguage.values.toSeq.map(l => option(l.toString, value := l.toString)),
        value <-- language.signal.map(_.toString),
        onChange.mapToValue.map(NoteLanguage.valueOf) --> { l => languageChanged(l) },
        blurring
      )
    )
  }
}
