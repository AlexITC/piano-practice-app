package sightreading.frontend

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.ui.{App, PracticeApp}

object Main {
  def main(args: Array[String]): Unit = {
    val root = dom.document.getElementById("app")
    val page = if (root.getAttribute("data-page") == "practice") PracticeApp() else App()
    val _ = renderOnDomContentLoaded(root, page)
  }
}
