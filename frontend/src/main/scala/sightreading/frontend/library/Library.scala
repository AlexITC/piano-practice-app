package sightreading.frontend.library

import scala.concurrent.{Future, Promise}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js

import org.scalajs.dom

/**
 * The songs folder, through the File System Access API (Chrome and Edge, no typings in scalajs-dom 2.8.1, so this
 * is a minimal facade over `js.Dynamic`). The picked folder handle is kept in IndexedDB, so the gallery and the
 * practice page share it and the folder only has to be chosen once.
 */
object Library {

  /** A `FileSystemDirectoryHandle`. */
  type Handle = js.Dynamic

  val MaxCoverBytes: Double = 5_000_000
  private val MaxEntries = 5000
  private val Read = js.Dynamic.literal(mode = "read")
  private val Write = js.Dynamic.literal(mode = "readwrite")

  private def window: js.Dynamic = dom.window.asInstanceOf[js.Dynamic]

  def isSupported: Boolean = js.typeOf(window.showDirectoryPicker) == "function"

  /** Asks the learner for a folder; must be called from a click. */
  def pick(): Future[Handle] =
    window.showDirectoryPicker(js.Dynamic.literal(id = "sightreading-library", mode = "read")).asInstanceOf[js.Promise[Handle]].toFuture

  def hasAccess(h: Handle): Future[Boolean] =
    h.queryPermission(Read).asInstanceOf[js.Promise[String]].toFuture.map(_ == "granted")

  /** Asks again for read access to a remembered folder; must be called from a click. */
  def requestAccess(h: Handle): Future[Boolean] =
    h.requestPermission(Read).asInstanceOf[js.Promise[String]].toFuture.map(_ == "granted")

  def canWrite(h: Handle): Future[Boolean] =
    h.queryPermission(Write).asInstanceOf[js.Promise[String]].toFuture.map(_ == "granted")

  /** Asks for permission to save files in the folder; must be called from a click. */
  def requestWrite(h: Handle): Future[Boolean] =
    h.requestPermission(Write).asInstanceOf[js.Promise[String]].toFuture.map(_ == "granted")

  /** Creates or replaces a small text file in the folder (needs write permission). */
  def writeText(h: Handle, name: String, text: String): Future[Unit] =
    h.getFileHandle(name, js.Dynamic.literal(create = true)).asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap { fh =>
      fh.createWritable().asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap { w =>
        w.write(text).asInstanceOf[js.Promise[Unit]].toFuture.flatMap(_ => w.close().asInstanceOf[js.Promise[Unit]].toFuture)
      }
    }

  /** The names of the files directly inside the folder. */
  def listFiles(h: Handle): Future[Vector[String]] = {
    val it = h.values()
    def loop(acc: Vector[String]): Future[Vector[String]] =
      if (acc.size >= MaxEntries) Future.successful(acc)
      else
        it.next().asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap { r =>
          if (r.done.asInstanceOf[Boolean]) Future.successful(acc)
          else {
            val e = r.value
            loop(if (e.kind.asInstanceOf[String] == "file") acc :+ e.name.asInstanceOf[String] else acc)
          }
        }
    loop(Vector.empty)
  }

  def readFile(h: Handle, name: String): Future[dom.File] =
    h.getFileHandle(name).asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap { fh =>
      fh.getFile().asInstanceOf[js.Promise[dom.File]].toFuture
    }

  /** An object URL for a cover image, or None when it is too large to bother with. */
  def coverUrl(h: Handle, name: String): Future[Option[String]] =
    readFile(h, name).map(f => if (f.size > MaxCoverBytes) None else Some(dom.URL.createObjectURL(f)))

  private def database(): Future[js.Dynamic] = {
    val p = Promise[js.Dynamic]()
    try {
      val req = window.indexedDB.open("sightreading", 1)
      req.onupgradeneeded = ((_: js.Any) => { req.result.createObjectStore("handles"); () }): js.Function1[js.Any, Unit]
      req.onsuccess = ((_: js.Any) => { p.success(req.result); () }): js.Function1[js.Any, Unit]
      req.onerror = ((_: js.Any) => { p.failure(new Exception("IndexedDB is not available")); () }): js.Function1[js.Any, Unit]
    } catch { case e: Throwable => p.failure(e) }
    p.future
  }

  def saveHandle(h: Handle): Future[Unit] =
    database().flatMap { db =>
      val p = Promise[Unit]()
      val tx = db.transaction("handles", "readwrite")
      tx.objectStore("handles").put(h, "library")
      tx.oncomplete = ((_: js.Any) => { p.success(()); () }): js.Function1[js.Any, Unit]
      tx.onerror = ((_: js.Any) => { p.failure(new Exception("Could not remember the folder")); () }): js.Function1[js.Any, Unit]
      p.future
    }

  def loadHandle(): Future[Option[Handle]] =
    database().flatMap { db =>
      val p = Promise[Option[Handle]]()
      val req = db.transaction("handles", "readonly").objectStore("handles").get("library")
      req.onsuccess = ((_: js.Any) => { p.success(if (js.isUndefined(req.result)) None else Some(req.result.asInstanceOf[Handle])); () }): js.Function1[js.Any, Unit]
      req.onerror = ((_: js.Any) => { p.failure(new Exception("Could not read the remembered folder")); () }): js.Function1[js.Any, Unit]
      p.future
    }
}
