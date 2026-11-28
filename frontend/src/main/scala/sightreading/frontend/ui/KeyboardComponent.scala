package sightreading.frontend.ui

import com.raquo.laminar.api.L.*

import sightreading.frontend.input.VirtualKeyboard
import sightreading.shared.{KeyMark, KeyboardLayout, NoteLanguage, NoteNames, Side}

object KeyboardComponent {

  private val white = "#fff"
  private val down = "#9ad0ff"
  private val blackFill = "#222"
  private val blackDown = "#2f6fb0"
  private val wrong = "#d93025"
  private val expectedColor = "#137333"
  private val expectedOnBlack = "#7be495"
  private val middleCColor = "#1a237e"
  private val BadgeStripPx = 36

  private enum KeyState {
    case Pressed, Expected, Plain
  }

  /** `midiPitches` are the pitches held on a real piano; they light keys like the virtual ones. */
  def apply(
      kb: VirtualKeyboard,
      midiPitches: Signal[Set[Int]],
      mark: Signal[Option[KeyMark]],
      expected: Signal[Set[Int]],
      language: Signal[NoteLanguage]
  ): HtmlElement =
    div(
      position.relative,
      width := "100%",
      badgeStrip(mark, language),
      keyboard(kb, midiPitches, mark, expected, language)
    )

  /** A reserved strip above the keys, so a badge never covers a key and nothing shifts when it appears. */
  private def badgeStrip(mark: Signal[Option[KeyMark]], language: Signal[NoteLanguage]): HtmlElement =
    div(
      cls := "badge-strip",
      position.relative,
      height := s"${BadgeStripPx}px",
      marginTop := "12px",
      child.maybe <-- mark.map {
        case Some(KeyMark.OutOfRange(side, pitch)) => Some(outOfRange(side, pitch, language))
        case _                                     => None
      }
    )

  private def outOfRange(side: Side, pitch: Int, language: Signal[NoteLanguage]): HtmlElement = {
    val name = language.map(NoteNames.name(pitch, _))
    val arrow = if (side == Side.Below) "◀" else "▶"
    val where = if (side == Side.Below) "below" else "above"
    div(
      cls := "out-of-range",
      role := "status",
      aria.label <-- name.map(n => s"Heard $n, $where the keyboard"),
      position.absolute,
      top := "50%",
      if (side == Side.Below) left := "0" else right := "0",
      transform := "translateY(-50%)",
      backgroundColor := wrong,
      color := "#fff",
      fontWeight.bold,
      padding := "6px 8px",
      borderRadius := "4px",
      pointerEvents := "none",
      child.text <-- name.map(n => if (side == Side.Below) s"$arrow $n" else s"$n $arrow")
    )
  }

  private def keyboard(
      kb: VirtualKeyboard,
      midiPitches: Signal[Set[Int]],
      mark: Signal[Option[KeyMark]],
      expected: Signal[Set[Int]],
      language: Signal[NoteLanguage]
  ): HtmlElement = {
    val whiteCount = KeyboardLayout.whiteCount(KeyboardLayout.FullRange)
    val whites = kb.keys.filter(!_.isBlack)
    val blacks = kb.keys.filter(_.isBlack)
    div(
      cls := "keyboard",
      width := "100%",
      styleProp("user-select") := "none",
      kb.bindings,
      div(
        position.relative,
        width := "100%",
        height := "140px",
        div(
          display.flex,
          height := "100%",
          whites.map(k => key(kb, midiPitches, k, mark, expected, whiteCount, language))
        ),
        div(
          cls := "black-keys",
          position.absolute,
          top := "0",
          left := "0",
          width := "100%",
          height := s"${(KeyboardLayout.BlackHeightRatio * 100).round}%",
          pointerEvents := "none",
          blacks.map(k => key(kb, midiPitches, k, mark, expected, whiteCount, language))
        )
      )
    )
  }

  private def key(
      kb: VirtualKeyboard,
      midiPitches: Signal[Set[Int]],
      k: KeyboardLayout.Key,
      mark: Signal[Option[KeyMark]],
      expected: Signal[Set[Int]],
      whiteCount: Int,
      language: Signal[NoteLanguage]
  ): HtmlElement = {
    val pitch = k.pitch
    val black = k.isBlack
    val name = language.map(NoteNames.name(pitch, _))
    val isMiddleC = pitch == KeyboardLayout.MiddleC
    val isDown = kb.pitches.combineWith(midiPitches).map((a, b) => a.contains(pitch) || b.contains(pitch))
    val state = mark.combineWith(expected).map { (m, e) =>
      if (m.contains(KeyMark.OnKey(pitch))) KeyState.Pressed
      else if (e.contains(pitch)) KeyState.Expected
      else KeyState.Plain
    }.distinct
    val marker = if (black) expectedOnBlack else expectedColor
    // A black neighbour covers 30% of a white key's width on its side; keep the marker on the visible part.
    val insetPct = s"${(KeyboardLayout.BlackWidthRatio / 2 * 100).round}%"
    val insets: Signal[(String, String)] =
      if (black) Val(("4px", "4px"))
      else Val((
        if (KeyboardLayout.hasBlackBelow(pitch, KeyboardLayout.FullRange)) s"calc($insetPct + 2px)" else "4px",
        if (KeyboardLayout.hasBlackAbove(pitch, KeyboardLayout.FullRange)) s"calc($insetPct + 2px)" else "4px"
      ))
    div(
      cls := "key",
      cls(if (black) "black" else "white") := true,
      cls("pressed") <-- isDown,
      if (black) Seq[Modifier[HtmlElement]](
        position.absolute,
        top := "0",
        height := "100%",
        zIndex := 1,
        pointerEvents := "auto",
        left := s"${KeyboardLayout.leftPercent(k, whiteCount)}%",
        width := s"${KeyboardLayout.widthPercent(k, whiteCount)}%",
        borderRadius := "0 0 3px 3px",
        border := "1px solid #000"
      ) else Seq[Modifier[HtmlElement]](
        position.relative,
        flex := "1 1 0",
        minWidth := "0",
        borderRadius := "0 0 4px 4px",
        border := "1px solid #333"
      ),
      boxSizing := "border-box",
      display.flex,
      flexDirection.column,
      justifyContent.flexEnd,
      alignItems.center,
      overflow.hidden,
      cursor := "pointer",
      fontSize := "13px",
      styleProp("touch-action") := "none",
      // A wrong press wins over the held fill; the expected key keeps its fill and gets a dashed marker.
      backgroundColor <-- isDown.combineWith(state).map { (d, st) =>
        if (st == KeyState.Pressed) wrong
        else if (black) (if (d) blackDown else blackFill)
        else if (d) down
        else white
      },
      role := "button",
      title <-- name,
      aria.label <-- kb.labels.combineWith(state, name).map { (m, st, name) =>
        val base = m.get(pitch).fold(name)(c => s"$name, key ${KeyboardLayout.label(c)}")
        val withState = st match {
          case KeyState.Pressed  => s"$base, wrong key pressed"
          case KeyState.Expected => s"$base, expected key"
          case KeyState.Plain    => base
        }
        if (isMiddleC) s"$withState, middle C" else withState
      },
      onPointerDown --> { ev =>
        if (ev.button == 0) {
          ev.preventDefault()
          kb.mouseDown(pitch)
        }
      },
      // Dragging across keys: entering a key while the primary button is held moves the press.
      onPointerEnter --> { ev => if (ev.buttons == 1) kb.mouseDown(pitch) },
      onPointerLeave --> { _ => kb.mouseUp() },
      // The expected-key marker covers the upper part of the key, above the label area.
      div(
        aria.hidden := true,
        position.absolute,
        top := "4px",
        left <-- insets.map(_._1),
        right <-- insets.map(_._2),
        height := (if (black) "45%" else "55%"),
        boxSizing := "border-box",
        pointerEvents := "none",
        display <-- state.map(st => if (st == KeyState.Expected) "block" else "none"),
        border := s"3px dashed $marker"
      ),
      span(
        aria.hidden := true,
        position.absolute,
        top := "8px",
        left <-- insets.map(_._1),
        right <-- insets.map(_._2),
        textAlign.center,
        fontWeight.bold,
        color <-- state.map(st => if (st == KeyState.Pressed) "#fff" else marker),
        child.text <-- state.map {
          case KeyState.Pressed  => "✗"
          case KeyState.Expected => "✓"
          case KeyState.Plain    => ""
        }
      ),
      if (isMiddleC) span(
        cls := "middle-c",
        aria.hidden := true,
        position.absolute,
        bottom := "44px",
        left := "50%",
        transform := "translateX(-50%)",
        width := "10px",
        height := "10px",
        borderRadius := "50%",
        backgroundColor := middleCColor,
        border := "1px solid #fff",
        pointerEvents := "none"
      ) else emptyMod,
      span(
        color <-- state.map(st => if (st == KeyState.Pressed) "#fff" else if (black) "#ddd" else "#666"),
        marginBottom := (if (black) "6px" else "0"),
        child.text <-- kb.labels.map(_.get(pitch).map(KeyboardLayout.label).getOrElse(""))
      ),
      if (black) emptyMod
      else span(
        fontWeight.bold,
        color <-- state.map(st => if (st == KeyState.Pressed) "#fff" else "inherit"),
        child.text <-- name
      )
    )
  }
}
