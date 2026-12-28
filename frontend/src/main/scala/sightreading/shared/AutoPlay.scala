package sightreading.shared

/** What a track does: the learner plays it (and the song waits), it plays itself, or it is not shown. */
enum TrackMode {
  case Practice, Auto, Hidden
}

/** Notes that play themselves while the song position moves. Pure. */
object AutoPlay {

  /** Notes starting or ending in (from, to]. Releases come first so a repeated pitch sounds again. */
  def events(notes: Seq[SongNote], from: Double, to: Double): List[PitchEvent] =
    if (to <= from) Nil
    else {
      def within(t: Int): Boolean = t > from && t <= to
      notes.filter(n => within(n.end)).map(n => PitchEvent.Off(n.pitch)).toList ++
        notes.filter(n => within(n.start)).map(n => PitchEvent.On(n.pitch)).toList
    }

  /** The notes that start in (from, to], for the strike effect. */
  def starts(notes: Seq[SongNote], from: Double, to: Double): Seq[SongNote] =
    if (to <= from) Nil else notes.filter(n => n.start > from && n.start <= to)

  /** The pitches sounding at a position and the track each is from, for lighting the keys. */
  def sounding(notes: Seq[SongNote], position: Double): Map[Int, Int] =
    notes.filter(n => n.start <= position && position < n.end).map(n => n.pitch -> n.track).toMap
}

/** The screen stays awake while the app plays by itself (`playing`), and while keys are played and for a minute after the last one. */
object WakeLockPolicy {

  val TimeoutMs: Double = 60_000.0

  def shouldHold(lastKeyMs: Option[Double], nowMs: Double, playing: Boolean): Boolean =
    playing || lastKeyMs.exists(nowMs - _ < TimeoutMs)

  /** Back on a visible tab without the lock (the browser dropped it or refused it while hidden) and the lease still runs. */
  def shouldReacquire(lastKeyMs: Option[Double], nowMs: Double, playing: Boolean, holding: Boolean, visible: Boolean): Boolean =
    visible && !holding && shouldHold(lastKeyMs, nowMs, playing)
}

final case class LibraryItem(title: String, midi: String, cover: Option[String])

/** What the library folder looks like: `Name.mid` (or `.musicxml`, `.mxl`), with `Name.jpg` (or png, jpeg, webp) as its cover. Pure. */
object LibraryScan {

  val MaxItems = 200
  val MaxNameLength = 200
  private val midiExtensions = Set("mid", "midi", "musicxml", "mxl")
  private val coverExtensions = List("jpg", "jpeg", "png", "webp")

  /** A plain file name, never a path: it ends up in a URL and in `getFileHandle`. */
  def isSafeName(name: String): Boolean =
    name.nonEmpty && name.length <= MaxNameLength && name != "." && name != ".." &&
      !name.exists(c => c == '/' || c == '\\' || c < ' ')

  def title(midiName: String): String = split(midiName)._1

  /** The file next to a song that keeps its practice settings. */
  def settingsName(midiName: String): String = s"${title(midiName)}.settings.json"

  def scan(names: Seq[String]): Vector[LibraryItem] = {
    val safe = names.filter(isSafeName)
    val covers = safe.flatMap { n =>
      val (base, ext) = split(n)
      if (coverExtensions.contains(ext)) Some((base.toLowerCase, ext) -> n) else None
    }.toMap
    safe
      .filter(n => midiExtensions.contains(split(n)._2))
      .map { n =>
        val base = title(n)
        LibraryItem(base, n, coverExtensions.view.flatMap(e => covers.get((base.toLowerCase, e))).headOption)
      }
      .sortBy(_.title.toLowerCase)
      .take(MaxItems)
      .toVector
  }

  private def split(name: String): (String, String) = {
    val dot = name.lastIndexOf('.')
    if (dot <= 0) (name, "") else (name.substring(0, dot), name.substring(dot + 1).toLowerCase)
  }
}
