package sightreading.shared

/** The video id in a YouTube address. Pure. */
object YouTubeLink {

  private val Id = raw"[A-Za-z0-9_-]{11}"
  private val Watch = raw"(?:https?://)?(?:www\.|m\.|music\.)?youtube\.com/watch\?(?:[^#]*&)?v=($Id)(?:[&#].*)?".r
  private val Path = raw"(?:https?://)?(?:www\.|m\.)?youtube(?:-nocookie)?\.com/(?:embed|shorts|live|v)/($Id)(?:[/?#&].*)?".r
  private val Short = raw"(?:https?://)?youtu\.be/($Id)(?:[/?#&].*)?".r

  def videoId(text: String): Option[String] = text.trim match {
    case Watch(id) => Some(id)
    case Path(id)  => Some(id)
    case Short(id) => Some(id)
    case _         => None
  }
}
