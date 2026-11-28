package sightreading.frontend.system

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.{Failure, Success}

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.shared.WakeLockPolicy

/**
 * Keeps the screen awake while the learner plays: every key press renews the lease, and [[tick]] drops it once
 * [[WakeLockPolicy]] says the learner stopped. The browser also drops it when the tab is hidden; the next key
 * press takes it again.
 */
final class ScreenWakeLock {

  private var sentinel: Option[js.Dynamic] = None
  private var requesting = false
  private var disposed = false
  private var lastKey = Option.empty[Double]

  private val awakeVar = Var(false)
  val awake: Signal[Boolean] = awakeVar.signal

  private def api: js.Dynamic = dom.window.navigator.asInstanceOf[js.Dynamic].wakeLock

  val isSupported: Boolean = js.typeOf(api) != "undefined"

  def keyPressed(nowMs: Double): Unit = {
    lastKey = Some(nowMs)
    if (isSupported && !disposed && sentinel.isEmpty && !requesting) acquire()
  }

  def tick(nowMs: Double): Unit =
    if (sentinel.isDefined && !WakeLockPolicy.shouldHold(lastKey, nowMs)) release()

  def dispose(): Unit = {
    disposed = true
    release()
  }

  private def acquire(): Unit = {
    requesting = true
    api.request("screen").asInstanceOf[js.Promise[js.Dynamic]].toFuture.onComplete {
      case Success(s) =>
        requesting = false
        if (disposed) { s.release(); () }
        else {
          sentinel = Some(s)
          awakeVar.set(true)
          s.addEventListener("release", ((_: js.Any) => { sentinel = None; awakeVar.set(false) }): js.Function1[js.Any, Unit])
        }
      case Failure(_) => requesting = false // not allowed right now (hidden tab, low battery): the next key press tries again
    }
  }

  private def release(): Unit =
    sentinel.foreach { s =>
      sentinel = None
      awakeVar.set(false)
      s.release()
    }
}
