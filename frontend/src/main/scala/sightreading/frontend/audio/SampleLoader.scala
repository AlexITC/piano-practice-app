package sightreading.frontend.audio

import org.scalajs.dom

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.scalajs.js.typedarray.ArrayBuffer

import sightreading.shared.SampleMap

/**
 * Fetches the piano recordings and decodes them. The compressed files go into Cache Storage, so the next visit
 * reads them from the browser and not from the network; where Cache Storage is missing or fails, the network is
 * used each time. A recording that cannot be had is simply left out.
 */
object SampleLoader {

  private given ExecutionContext = ExecutionContext.global

  // Bump the version when the files change; the older caches are deleted.
  private val CacheName = "piano-samples-v1"
  private val CachePrefix = "piano-samples-"
  private val Folder = "samples/"

  // Decoded audio is far bigger than the files (stereo floats), so each recording is kept as mono and at most this long.
  private val MaxSeconds = 10.0
  private val FadeSeconds = 1.5

  /**
   * Calls `onLoaded` with each recording as soon as it is ready. The files are fetched together; they are decoded
   * one at a time, from the middle of the keyboard outwards, so memory never holds many stereo copies at once.
   */
  def load(ctx: dom.AudioContext)(onLoaded: (Int, dom.AudioBuffer) => Unit): Unit = {
    dropOldCaches()
    val files = SampleMap.roots.sortBy(r => math.abs(r - 60)).map(root => root -> bytes(Folder + SampleMap.fileName(root)))
    files.foldLeft(Future.unit) { case (previous, (root, data)) =>
      previous.flatMap { _ =>
        data
          .flatMap(d => ctx.decodeAudioData(d).toFuture)
          .map(decoded => onLoaded(root, compact(ctx, decoded)))
          .recover { case _ => () }
      }
    }
  }

  /** Mono, and faded out by the end when cut short. */
  private def compact(ctx: dom.AudioContext, source: dom.AudioBuffer): dom.AudioBuffer = {
    val rate = source.sampleRate
    val length = math.min(source.length, (MaxSeconds * rate).toInt)
    val fade = math.max((FadeSeconds * rate).toInt, 1)
    val out = ctx.createBuffer(1, length, rate.toInt)
    val dst = out.getChannelData(0)
    val left = source.getChannelData(0)
    val right = if (source.numberOfChannels > 1) source.getChannelData(1) else left
    var i = 0
    while (i < length) {
      val gain = if (length < source.length && i > length - fade) (length - i).toFloat / fade else 1.0f
      dst(i) = (left(i) + right(i)) * 0.5f * gain
      i += 1
    }
    out
  }

  private def cacheApi: Option[js.Dynamic] = {
    val api = js.Dynamic.global.selectDynamic("caches")
    Option.when(!js.isUndefined(api))(api)
  }

  private def network(url: String): Future[dom.Response] =
    dom.fetch(url).toFuture.flatMap(r => if (r.ok) Future.successful(r) else Future.failed(new RuntimeException(s"${r.status} for $url")))

  private def bytes(url: String): Future[ArrayBuffer] = {
    val fromCache: Future[dom.Response] = cacheApi match {
      case None => network(url)
      case Some(api) =>
        (for {
          cache <- api.open(CacheName).asInstanceOf[js.Promise[js.Dynamic]].toFuture
          hit   <- cache.applyDynamic("match")(url).asInstanceOf[js.Promise[js.UndefOr[dom.Response]]].toFuture
          response <- hit.toOption match {
            case Some(r) => Future.successful(r)
            case None =>
              network(url).map { r =>
                cache.put(url, r.clone()) // not waited for: the answer is already in hand
                r
              }
          }
        } yield response).recoverWith { case _ => network(url) }
    }
    fromCache.flatMap(_.arrayBuffer().toFuture)
  }

  private def dropOldCaches(): Unit =
    cacheApi.foreach { api =>
      api.keys().asInstanceOf[js.Promise[js.Array[String]]].toFuture.foreach { names =>
        names.filter(n => n.startsWith(CachePrefix) && n != CacheName).foreach(n => api.delete(n))
      }
    }
}
