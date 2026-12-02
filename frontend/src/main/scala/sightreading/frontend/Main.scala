package sightreading.frontend

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.ui.{App, GalleryApp, PracticeApp, VideoApp}

object Main {
  def main(args: Array[String]): Unit = {
    val root = dom.document.getElementById("app")
    val page = root.getAttribute("data-page") match {
      case "practice" => PracticeApp()
      case "gallery"  => GalleryApp()
      case "video"    => VideoApp()
      case _          => App()
    }
    val _ = renderOnDomContentLoaded(root, page)
  }
}
