package sightreading.shared

/** What a gesture on the lowest piano keys asks the practice page to do. */
enum Gesture {
  case Restart, Previous, Next, Half, Double, Record
}

/**
 * The four lowest keys of an 88-key piano (A0, A#0, B0, C1) are a remote control for the hands at the piano: a few
 * of them pressed together do one thing each, and the three white keys at the top (A7, B7, C8) start and stop a
 * recording. They are rarely played, so they never sound and are never judged. Pure.
 */
object ControlKeys {

  val A0 = 21
  val ASharp0 = 22
  val B0 = 23
  val C1 = 24

  val A7 = 105
  val ASharp7 = 106
  val B7 = 107
  val C8 = 108

  val Low: Set[Int] = Set(A0, ASharp0, B0, C1)
  val High: Set[Int] = Set(A7, ASharp7, B7, C8)
  val Zone: Set[Int] = Low ++ High

  /** How long the held keys must stay the same before the gesture counts, so a bigger one is not cut short. */
  val ChordWaitMs = 150.0

  def keys(g: Gesture): Set[Int] = g match {
    case Gesture.Restart  => Set(A0, B0, C1)
    case Gesture.Previous => Set(A0, B0)
    case Gesture.Next     => Set(B0, C1)
    case Gesture.Half     => Set(A0, ASharp0)
    case Gesture.Double   => Set(ASharp0, B0)
    case Gesture.Record   => Set(A7, B7, C8)
  }

  def title(g: Gesture): String = g match {
    case Gesture.Restart  => "Restart the loop"
    case Gesture.Previous => "Previous section"
    case Gesture.Next     => "Next section"
    case Gesture.Half     => "Half the loop"
    case Gesture.Double   => "Double the loop"
    case Gesture.Record   => "Record, stop"
  }

  /** One word for a gesture, for the line that lists them all. */
  def label(g: Gesture): String = g match {
    case Gesture.Restart  => "Restart"
    case Gesture.Previous => "Previous"
    case Gesture.Next     => "Next"
    case Gesture.Half     => "Half"
    case Gesture.Double   => "Double"
    case Gesture.Record   => "Record"
  }

  /** "Restart A0+B0+C1": the gesture and the keys that make it. */
  def legend(g: Gesture): String = s"${label(g)} ${keys(g).toSeq.sorted.map(NoteNames.name(_, NoteLanguage.English)).mkString("+")}"

  def describe(g: Gesture): String = g match {
    case Gesture.Restart  => "Start the current loop again."
    case Gesture.Previous => "The same number of bars, one step earlier."
    case Gesture.Next     => "The same number of bars, one step later."
    case Gesture.Half     => "Keep the first half of the loop."
    case Gesture.Double   => "Join the loop with its neighbour, which doubles it."
    case Gesture.Record   => "Start recording what you play, or stop and keep the take. These are the top keys."
  }

  /** The gesture the held keys make: exactly its keys, so a gesture that is part of a bigger one never fires early. */
  def recognise(held: Set[Int]): Option[Gesture] = {
    val inZone = held.intersect(Zone)
    Gesture.values.find(keys(_) == inZone)
  }

  /** The keys act as controls only when the song does not use them. */
  def available(song: Song): Boolean = !song.tracks.exists(_.notes.exists(n => Zone(n.pitch)))

  /**
   * Which of the keys are down and since when. A gesture fires once the same keys have been held for
   * [[ChordWaitMs]], and not again until all of them are released.
   */
  final case class Detector(held: Set[Int] = Set.empty, changedAt: Double = 0.0, fired: Boolean = false) {

    def down(pitch: Int, now: Double): Detector =
      if (Zone(pitch)) copy(held = held + pitch, changedAt = now) else this

    def up(pitch: Int, now: Double): Detector =
      if (!Zone(pitch)) this
      else {
        val rest = held - pitch
        if (rest.isEmpty) Detector() else copy(held = rest, changedAt = now)
      }

    def poll(now: Double): (Detector, Option[Gesture]) =
      if (fired || held.isEmpty || now - changedAt < ChordWaitMs) (this, None)
      else recognise(held) match {
        case Some(g) => (copy(fired = true), Some(g))
        case None    => (this, None)
      }
  }

  /** A little picture of the three white keys and the black key between the first two, the pressed ones highlighted. */
  def diagram(g: Gesture): String = {
    val pressed = keys(g)
    val (a, sharp, b, c, labels) =
      if (pressed.exists(High)) (A7, ASharp7, B7, C8, ("A7", "B7", "C8")) else (A0, ASharp0, B0, C1, ("A0", "B0", "C1"))
    def white(pitch: Int, x: Int, label: String) = {
      val fill = if (pressed(pitch)) "#2f80ed" else "#ffffff"
      s"""<rect x="$x" y="2" width="28" height="80" rx="2" fill="$fill" stroke="#555"/>""" +
        s"""<text x="${x + 14}" y="94" font-size="10" text-anchor="middle" fill="#555">$label</text>"""
    }
    val black = if (pressed(sharp)) "#2f80ed" else "#222222"
    s"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 90 100" width="90" height="100" role="img" aria-label="${title(g)}: ${
        keys(g).toSeq.sorted.map(NoteNames.name(_, NoteLanguage.English)).mkString(", ")
      }">""" +
      white(a, 1, labels._1) + white(b, 31, labels._2) + white(c, 61, labels._3) +
      s"""<rect x="21" y="2" width="18" height="50" rx="2" fill="$black" stroke="#555"/></svg>"""
  }
}
