package sightreading.frontend.ui

import com.raquo.laminar.api.L.*

import sightreading.shared.KeyboardLayout

/** The one source of the content width: the score and the keyboard both fill it (CSS variable `--content-width`). */
object Layout {

  val KeyWidthPx: Int = 40
  val ContentWidthPx: Int = KeyboardLayout.whiteCount(KeyboardLayout.FullRange) * KeyWidthPx

  /** Sets `--content-width` on the element it is applied to. */
  val widthVar: Modifier[HtmlElement] = styleProp("--content-width") := s"${ContentWidthPx}px"
}
