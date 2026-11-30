package sightreading.shared

/** One file in a zip archive, as its central directory describes it. */
final case class ZipEntry(name: String, method: Int, compressedSize: Int, size: Int, offset: Int)

/**
 * Reads the file list of a zip archive and cuts out each file's stored bytes (a compressed file is inflated by the
 * caller). Enough for compressed MusicXML (`.mxl`); no encryption, no zip64, no multi-disk archives. Pure.
 */
object Zip {

  val MaxEntries = 200
  /** The most a file may inflate to. */
  val MaxFileBytes = 20_000_000

  def isZip(data: Array[Byte]): Boolean = data.length >= 4 && data(0) == 'P' && data(1) == 'K' && data(2) == 3 && data(3) == 4

  def entries(d: Array[Byte]): Either[String, Vector[ZipEntry]] =
    try Right(read(d))
    catch {
      case e: IllegalArgumentException    => Left(e.getMessage)
      case _: IndexOutOfBoundsException => Left("The archive ends unexpectedly")
    }

  /** The bytes of a file as stored: raw for method 0, deflate data for method 8. */
  def stored(d: Array[Byte], e: ZipEntry): Either[String, Array[Byte]] =
    try {
      if (u32(d, e.offset) != 0x04034b50L) Left("The archive is damaged")
      else {
        val start = e.offset + 30 + u16(d, e.offset + 26) + u16(d, e.offset + 28)
        if (start + e.compressedSize > d.length) Left("The archive ends unexpectedly") else Right(d.slice(start, start + e.compressedSize))
      }
    } catch { case _: IndexOutOfBoundsException => Left("The archive ends unexpectedly") }

  private def u16(d: Array[Byte], i: Int): Int = (d(i) & 0xff) | ((d(i + 1) & 0xff) << 8)
  private def u32(d: Array[Byte], i: Int): Long = u16(d, i).toLong | (u16(d, i + 2).toLong << 16)

  private def read(d: Array[Byte]): Vector[ZipEntry] = {
    // The end-of-directory record is within the last 64 KB (its comment is that long at most).
    val from = math.max(0, d.length - 22 - 65535)
    val eocd = (d.length - 22 to from by -1).find(i => u32(d, i) == 0x06054b50L)
      .getOrElse(throw new IllegalArgumentException("Not a zip archive"))
    val count = u16(d, eocd + 10)
    val directory = u32(d, eocd + 16)
    if (count > MaxEntries) throw new IllegalArgumentException("The archive has too many files")
    if (directory > d.length) throw new IllegalArgumentException("The archive is damaged")
    var p = directory.toInt
    Vector.fill(count) {
      if (u32(d, p) != 0x02014b50L) throw new IllegalArgumentException("The archive is damaged")
      val flags = u16(d, p + 8)
      if ((flags & 1) != 0) throw new IllegalArgumentException("Encrypted archives are not supported")
      val method = u16(d, p + 10)
      val compressed = u32(d, p + 20)
      val size = u32(d, p + 24)
      val nameLength = u16(d, p + 28)
      val extraLength = u16(d, p + 30)
      val commentLength = u16(d, p + 32)
      val offset = u32(d, p + 42)
      if (compressed > d.length || size > MaxFileBytes || offset > d.length) throw new IllegalArgumentException("The archive is too large or damaged")
      val name = new String(d.slice(p + 46, p + 46 + nameLength).map(b => (b & 0xff).toChar))
      p += 46 + nameLength + extraLength + commentLength
      ZipEntry(name, method, compressed.toInt, size.toInt, offset.toInt)
    }
  }
}

/** Where the score is inside a compressed MusicXML archive. */
object Mxl {

  /** The root file named by `META-INF/container.xml`, else the first plain XML file outside META-INF. */
  def scorePath(container: Option[XmlNode], names: Seq[String]): Option[String] =
    container
      .flatMap(_.child("rootfiles"))
      .flatMap(_.all("rootfile").flatMap(_.attrs.get("full-path")).headOption)
      .orElse(names.find(n => !n.startsWith("META-INF/") && (n.endsWith(".musicxml") || n.endsWith(".xml"))))
}
