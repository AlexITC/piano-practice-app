package sightreading.frontend.library

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.typedarray.{Int8Array, Uint8Array, byteArray2Int8Array}
import scala.util.Try

import org.scalajs.dom

import sightreading.shared.{MidiFile, Mxl, MusicXml, Song, Xml, Zip, ZipEntry}

/** Opens a song file of any supported kind: MIDI, MusicXML, or MusicXML in a zip (`.mxl`). */
object SongFile {

  /** The largest file taken in; a MIDI file has its own, smaller limit. */
  val MaxBytes: Int = MusicXml.MaxBytes

  def read(data: Array[Byte]): Future[Either[String, Song]] =
    if (data.length >= 4 && data.take(4).map(_.toChar).mkString == "MThd") Future.successful(MidiFile.parse(data))
    else if (Zip.isZip(data)) readArchive(data)
    else Future.successful(MusicXml.parse(data))

  private def readArchive(data: Array[Byte]): Future[Either[String, Song]] =
    Zip.entries(data) match {
      case Left(e) => Future.successful(Left(e))
      case Right(entries) =>
        def text(entry: ZipEntry): Future[Either[String, String]] =
          Future.successful(Zip.stored(data, entry)).flatMap {
            case Left(e)                         => Future.successful(Left(e))
            case Right(raw) if entry.method == 0 => Future.successful(Right(new String(raw, "UTF-8")))
            case Right(raw) if entry.method == 8 => inflate(raw, Zip.MaxFileBytes).map(_.map(new String(_, "UTF-8")))
            case Right(_)                        => Future.successful(Left("This archive uses an unsupported compression"))
          }
        val container = entries.find(_.name == "META-INF/container.xml")
        val declared = container.fold(Future.successful(Right("")): Future[Either[String, String]])(text)
        declared.flatMap {
          case Left(e) => Future.successful(Left(e))
          case Right(xml) =>
            val path = Mxl.scorePath(Option(xml).filter(_.nonEmpty).flatMap(Xml.parse(_).toOption), entries.map(_.name))
            path.flatMap(p => entries.find(_.name == p)) match {
              case None => Future.successful(Left("No score found in the archive"))
              case Some(entry) =>
                text(entry).map(_.flatMap(t => Xml.parse(t).left.map(_ => "Not a MusicXML file").flatMap(MusicXml.fromXml)))
            }
        }
    }

  /** Inflates raw deflate data with the browser's own decompressor, giving up when the result outgrows `limit`. */
  private def inflate(raw: Array[Byte], limit: Int): Future[Either[String, Array[Byte]]] =
    if (js.typeOf(js.Dynamic.global.DecompressionStream) == "undefined") Future.successful(Left("This browser cannot open compressed MusicXML (.mxl)"))
    else {
      val blob = new dom.Blob(js.Array[dom.BlobPart](byteArray2Int8Array(raw)))
      val stream = blob.asInstanceOf[js.Dynamic].stream().pipeThrough(js.Dynamic.newInstance(js.Dynamic.global.DecompressionStream)("deflate-raw"))
      val reader = stream.getReader()
      val done = Promise[Either[String, Array[Byte]]]()
      val chunks = Vector.newBuilder[Array[Byte]]
      var size = 0
      def next(): Unit =
        reader.read().asInstanceOf[js.Promise[js.Dynamic]].toFuture.onComplete {
          case scala.util.Success(r) =>
            if (r.done.asInstanceOf[Boolean]) done.success(Right(chunks.result().flatten.toArray))
            else {
              val chunk = new Int8Array(r.value.asInstanceOf[Uint8Array].buffer).toArray
              size += chunk.length
              if (size > limit) {
                reader.cancel()
                done.success(Left("The file is too large once unpacked"))
              } else {
                chunks += chunk
                next()
              }
            }
          case scala.util.Failure(_) => done.success(Left("The archive is damaged"))
        }
      Try(next()).failed.foreach(_ => done.trySuccess(Left("The archive is damaged")))
      done.future
    }
}
