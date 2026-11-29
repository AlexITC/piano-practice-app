package sightreading.frontend.storage

import scala.util.control.NonFatal

import org.scalajs.dom

/** The only place that touches `localStorage`. Storage can be blocked or full, so failures are swallowed. */
object Storage {

  private def guarded[A](body: => A): Option[A] =
    try Some(body)
    catch { case NonFatal(_) => None }

  /** The stored text, or `None` when missing or storage is unavailable. */
  def read(key: String): Option[String] =
    guarded(Option(dom.window.localStorage.getItem(key))).flatten

  /** Stores `value`; does nothing if storage is unavailable. */
  def write(key: String, value: String): Unit = {
    guarded(dom.window.localStorage.setItem(key, value))
    ()
  }

  def remove(key: String): Unit = {
    guarded(dom.window.localStorage.removeItem(key))
    ()
  }
}
