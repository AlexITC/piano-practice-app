package sightreading.frontend

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.ui.App

object Main {
  def main(args: Array[String]): Unit = {
    val _ = renderOnDomContentLoaded(dom.document.getElementById("app"), App())
  }
}
