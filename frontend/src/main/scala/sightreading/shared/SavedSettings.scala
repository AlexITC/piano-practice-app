package sightreading.shared

/**
 * What is kept for a song between visits: the practice settings as the same query text the URL carries.
 * Pure rules for which saved copy applies and how many songs are remembered in the browser.
 */
object SavedSettings {

  val MaxSongs = 100

  /** A settings file next to a song only applies to the same MIDI content; a replaced song starts fresh. */
  def applies(savedHash: Option[String], currentHash: Option[String]): Boolean =
    (savedHash, currentHash) match {
      case (Some(a), Some(b)) => a == b
      case _                  => true // no hash on one side (hashing unavailable): trust the file name match
    }

  /** The query text as a map, ignoring anything that is not a known setting. */
  def parse(query: String): Map[String, String] =
    query
      .split('&')
      .iterator
      .flatMap { pair =>
        pair.split("=", 2) match {
          case Array(k, v) if SessionParams.Keys.contains(k) => Some(k -> v.take(40))
          case _                                             => None
        }
      }
      .toMap

  def render(params: Seq[(String, String)]): String = params.map((k, v) => s"$k=$v").mkString("&")

  /** The most recently used song first, at most `MaxSongs`; the second part is what fell off. */
  def touch(index: Vector[String], key: String, max: Int = MaxSongs): (Vector[String], Vector[String]) = {
    val all = key +: index.filterNot(_ == key)
    (all.take(max), all.drop(max))
  }
}
