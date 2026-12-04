package sightreading.frontend.media

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js

import org.scalajs.dom

/**
 * A YouTube video through the IFrame Player API (loaded from youtube.com on first use, and the player comes from
 * youtube-nocookie.com). Calls made before the player is ready wait for it.
 */
final class YouTubePlayer(host: dom.Element, onFailure: Int => Unit) extends Playback {

  private val Unstarted = -1
  private val Ended = 0
  private val Playing = 1
  private val Buffering = 3

  private var player = Option.empty[js.Dynamic]
  private var started = false
  private var rate = 1.0
  private var muted = false
  private val ready = Promise[js.Dynamic]()

  /** Cue a video: it shows its first frame and does not play. */
  def load(id: String): Unit = {
    start(id)
    ready.future.foreach { p =>
      p.cueVideoById(id)
      p.setPlaybackRate(rate)
      if (muted) p.mute() else p.unMute()
    }
  }

  /** The length once YouTube knows it; 0 before. */
  def duration: Double = number(_.getDuration())

  private def state: Int = player.fold(Unstarted)(p => numberOr(p.getPlayerState(), Unstarted.toDouble).toInt)

  // The player answers undefined until a video is cued.
  private def number(read: js.Dynamic => js.Dynamic): Double = player.fold(0.0)(p => numberOr(read(p), 0.0))
  private def numberOr(value: js.Dynamic, none: Double): Double = if (js.typeOf(value) == "number") value.asInstanceOf[Double] else none

  def time: Double = number(_.getCurrentTime())
  def seek(seconds: Double): Unit = player.foreach(_.seekTo(seconds, true))
  def playing: Boolean = state == Playing || state == Buffering
  def ended: Boolean = state == Ended
  def play(): Future[Unit] = {
    player.foreach(_.playVideo())
    Future.unit
  }
  def pause(): Unit = player.foreach(_.pauseVideo())
  def setRate(r: Double): Unit = { rate = r; player.foreach(_.setPlaybackRate(r)) }
  def setMuted(m: Boolean): Unit = { muted = m; player.foreach(p => if (m) p.mute() else p.unMute()) }

  private def start(id: String): Unit = if (!started) {
    started = true
    whenApiLoaded { yt =>
      val place = dom.document.createElement("div")
      host.appendChild(place)
      val options = js.Dynamic.literal(
        videoId = id,
        host = "https://www.youtube-nocookie.com",
        width = "100%",
        height = "100%",
        playerVars = js.Dynamic.literal(playsinline = 1, rel = 0),
        events = js.Dynamic.literal(
          onReady = ((e: js.Dynamic) => { player = Some(e.target); ready.trySuccess(e.target); () }): js.Function1[js.Dynamic, Unit],
          onError = ((e: js.Dynamic) => onFailure(numberOr(e.data, 0.0).toInt)): js.Function1[js.Dynamic, Unit]
        )
      )
      js.Dynamic.newInstance(yt.Player)(place, options)
      ()
    }
  }

  private def whenApiLoaded(body: js.Dynamic => Unit): Unit = {
    val window = dom.window.asInstanceOf[js.Dynamic]
    if (!js.isUndefined(window.YT) && !js.isUndefined(window.YT.Player)) body(window.YT)
    else {
      window.onYouTubeIframeAPIReady = (() => body(window.YT)): js.Function0[Unit]
      val script = dom.document.createElement("script").asInstanceOf[dom.html.Script]
      script.src = "https://www.youtube.com/iframe_api"
      dom.document.head.appendChild(script)
      ()
    }
  }
}
