package sightreading.shared

/** The cover of a song that has no image: falling blocks over a keyboard, tinted from the title so cards differ. Pure. */
object DefaultCover {

  private val Hues = Vector(210, 28, 150, 330, 55, 265)

  /** An SVG document; it contains no text, so nothing from the title is injected into it. */
  def svg(title: String): String = {
    val hue = Hues(math.floorMod(title.hashCode, Hues.size))
    val blocks = Vector((16, 10, 14, 34), (36, 30, 14, 26), (56, 6, 14, 40), (76, 22, 14, 30))
      .map((x, y, w, h) => s"<rect x='$x' y='$y' width='$w' height='$h' rx='2' fill='hsl($hue,80%,60%)'/>")
      .mkString
    val keys = (0 until 7).map(i => s"<rect x='${4 + i * 13}' y='72' width='12' height='24' fill='white'/>").mkString
    val black = Vector(0, 1, 3, 4, 5).map(i => s"<rect x='${4 + i * 13 + 8}' y='72' width='8' height='14' fill='#15171c'/>").mkString
    s"<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 100 100'><rect width='100' height='100' fill='hsl($hue,35%,14%)'/>$blocks$keys$black</svg>"
  }

  def dataUri(title: String): String = "data:image/svg+xml," + svg(title).flatMap {
    case '#' => "%23"
    case '%' => "%25"
    case c   => c.toString
  }
}
