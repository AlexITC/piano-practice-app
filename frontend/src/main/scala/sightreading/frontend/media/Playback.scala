package sightreading.frontend.media

import scala.concurrent.Future
import scala.scalajs.js

import org.scalajs.dom

/** What the video page needs from whatever is playing: a file in a video element or a YouTube player. */
trait Playback {
  def time: Double
  def seek(seconds: Double): Unit
  def playing: Boolean
  def ended: Boolean

  /** Fails when the browser blocks the start. */
  def play(): Future[Unit]
  def pause(): Unit
  def setRate(rate: Double): Unit
  def setMuted(muted: Boolean): Unit
}

/** A local file in a `<video>` element. */
final class FilePlayback(media: dom.html.Video) extends Playback {
  def time: Double = media.currentTime
  def seek(seconds: Double): Unit = media.currentTime = seconds
  def playing: Boolean = !media.paused && !media.ended
  def ended: Boolean = media.ended
  def play(): Future[Unit] = media.play().toOption.fold(Future.unit)(_.toFuture)
  def pause(): Unit = media.pause()
  def setRate(rate: Double): Unit = media.playbackRate = rate
  def setMuted(muted: Boolean): Unit = media.muted = muted
}
