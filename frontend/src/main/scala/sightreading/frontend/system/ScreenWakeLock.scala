package sightreading.frontend.system

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.{Failure, Success}

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.shared.WakeLockPolicy

/**
 * Keeps the screen awake while the learner plays or the app plays by itself ([[setPlaying]]): every key press renews
 * the lease, and [[tick]] drops it once [[WakeLockPolicy]] says nothing is going on. The browser also drops it when the tab is hidden (the `release`
 * event clears our state) and refuses a request made while hidden, so keys played meanwhile leave us without a
 * lock; coming back to the tab asks again if the lease is still running.
 */
final class ScreenWakeLock {

  private var sentinel: Option[js.Dynamic] = None
  private var requesting = false
  private var disposed = false
  private var lastKey = Option.empty[Double]
  private var playing = false

  private val awakeVar = Var(false)
  val awake: Signal[Boolean] = awakeVar.signal

  private def api: js.Dynamic = dom.window.navigator.asInstanceOf[js.Dynamic].wakeLock

  val isSupported: Boolean = js.typeOf(api) != "undefined"

  def keyPressed(nowMs: Double): Unit = {
    lastKey = Some(nowMs)
    if (isSupported && !disposed && sentinel.isEmpty && !requesting) acquire()
  }

  /** Whether the app is playing by itself (auto-play, Listen mode, a video); asks for the lock when that begins. */
  def setPlaying(now: Boolean): Unit = {
    val began = now && !playing
    playing = now
    if (began && isSupported && !disposed && sentinel.isEmpty && !requesting) acquire()
  }

  def tick(nowMs: Double): Unit =
    if (sentinel.isDefined && !WakeLockPolicy.shouldHold(lastKey, nowMs, playing)) release()

  private val onVisibility: js.Function1[dom.Event, Unit] = { _ =>
    val visible = dom.document.visibilityState == "visible"
    if (isSupported && !disposed && !requesting &&
        WakeLockPolicy.shouldReacquire(lastKey, dom.window.performance.now(), playing, sentinel.isDefined, visible)) acquire()
  }
  dom.document.addEventListener("visibilitychange", onVisibility)

  def dispose(): Unit = {
    disposed = true
    dom.document.removeEventListener("visibilitychange", onVisibility)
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
