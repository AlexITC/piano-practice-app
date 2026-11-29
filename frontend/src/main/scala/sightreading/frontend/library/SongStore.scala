package sightreading.frontend.library

import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.Try

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.storage.Storage
import sightreading.shared.{LibraryScan, SavedSettings}

/**
 * A song's practice settings between visits. They are always kept in the browser, keyed by the MIDI content, so a
 * renamed or re-dropped file finds them again. A song from the library folder also gets a `.settings.json` next to
 * it when the folder may be written, which travels with the folder.
 */
final class SongStore(hash: Option[String], fallbackKey: String, folder: Option[(Library.Handle, String)]) {

  private[library] val key = s"sightreading.song.${hash.getOrElse(fallbackKey)}"
  private val IndexKey = "sightreading.songs"

  /** True once settings can be written into the library folder. */
  val folderWritable: Var[Boolean] = Var(false)
  val folderOffered: Boolean = folder.isDefined && Library.isSupported

  folder.foreach((h, _) => Library.canWrite(h).foreach(folderWritable.set))

  def save(query: String): Unit = {
    Storage.write(key, query)
    val index = Storage.read(IndexKey).map(_.split('\n').toVector.filter(_.nonEmpty)).getOrElse(Vector.empty)
    val (kept, dropped) = SavedSettings.touch(index, key)
    dropped.foreach(Storage.remove)
    Storage.write(IndexKey, kept.mkString("\n"))
    writeSidecar(query)
  }

  /** Asks for write access (from a click) and saves the current settings into the folder. */
  def enableFolder(current: String): Unit =
    folder.foreach { (h, _) =>
      Library.requestWrite(h).foreach { granted =>
        folderWritable.set(granted)
        if (granted) writeSidecar(current)
      }
    }

  private def writeSidecar(query: String): Unit =
    for ((h, songName) <- folder if folderWritable.now()) {
      val body = js.JSON.stringify(js.Dynamic.literal(version = 1, hash = hash.fold(null: String)(identity), settings = query), null: js.Function2[String, js.Any, js.Any], 2)
      Library.writeText(h, LibraryScan.settingsName(songName), body + "\n").failed.foreach(_ => folderWritable.set(false))
    }
}

object SongStore {

  /** The saved settings for a song: from the library folder when it has a matching file, else from the browser. */
  def load(hash: Option[String], fallbackKey: String, folder: Option[(Library.Handle, String)]): Future[(SongStore, Map[String, String])] = {
    val store = new SongStore(hash, fallbackKey, folder)
    val fromFolder: Future[Option[String]] = folder match {
      case Some((h, name)) =>
        Library
          .readFile(h, LibraryScan.settingsName(name))
          .flatMap(f => f.text().toFuture)
          .map { text =>
            val parsed = js.JSON.parse(text)
            val savedHash = Option(parsed.hash.asInstanceOf[js.UndefOr[String]].orNull)
            Option.when(SavedSettings.applies(savedHash, hash))(parsed.settings.asInstanceOf[String])
          }
          .recover { case _ => None }
      case None => Future.successful(None)
    }
    fromFolder.map { text =>
      val query = text.orElse(Storage.read(store.key)).getOrElse("")
      (store, SavedSettings.parse(query))
    }
  }

  /** SHA-256 of the file as hex; None where the browser has no `crypto.subtle` (an insecure page). */
  def hashOf(buffer: js.typedarray.ArrayBuffer): Future[Option[String]] = {
    val subtle = dom.window.asInstanceOf[js.Dynamic].crypto.subtle
    if (js.isUndefined(subtle)) Future.successful(None)
    else
      subtle.digest("SHA-256", buffer).asInstanceOf[js.Promise[js.typedarray.ArrayBuffer]].toFuture.map { out =>
        Some(new js.typedarray.Uint8Array(out).map(b => f"${b & 0xff}%02x").mkString)
      }.recover { case _ => None }
  }
}
