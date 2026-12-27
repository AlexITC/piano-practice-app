package sightreading.shared

/** Notes that start together: the learner has to play all of them to move on. `tracks` says which track each pitch is from. */
final case class Chord(tick: Int, pitches: Set[Int], tracks: Map[Int, Int] = Map.empty)

enum PracticeOutcome {
  case Hit // a needed note, the chord is not complete yet
  case ChordDone
  case Wrong
  case Ignored // nothing to play yet, or the song is finished
}

/**
 * Wait-mode practice: the position (in ticks) moves forward until it reaches the next chord, then stops there
 * until every note of that chord has been played. A needed note played up to `earlyTicks` before its chord reaches
 * the key line counts and lets the song carry on. In easy mode one needed note is enough for the whole chord. Pure, so it is unit-tested; the frontend only feeds it time and notes.
 */
final case class Practice(chords: Vector[Chord], index: Int, position: Double, hits: Set[Int], earlyTicks: Double, easy: Boolean = false) {

  def finished: Boolean = index >= chords.size

  def current: Option[Chord] = chords.lift(index)

  def advance(ticks: Double): Practice = {
    val target = position + ticks
    current match {
      case Some(c) => copy(position = math.min(target, math.max(position, c.tick.toDouble)))
      case None    => copy(position = target)
    }
  }

  def press(pitch: Int): (Practice, PracticeOutcome) =
    current match {
      case None => (this, PracticeOutcome.Ignored)
      case Some(c) if !c.pitches(pitch) => (this, PracticeOutcome.Wrong)
      case Some(c) if position < c.tick - earlyTicks => (this, PracticeOutcome.Ignored)
      case Some(_) if easy => (copy(index = index + 1, hits = Set.empty), PracticeOutcome.ChordDone)
      case Some(c) =>
        val now = hits + pitch
        if (c.pitches.subsetOf(now)) (copy(index = index + 1, hits = Set.empty), PracticeOutcome.ChordDone)
        else (copy(hits = now), PracticeOutcome.Hit)
    }
}

object Practice {

  /**
   * Notes starting within a thirty-second of each other count as one chord (hands rarely line up exactly); at a coarse tick rate (MusicXML with small divisions) only identical starts do.
   * A note an ornament moved counts at its written start, so a rolled chord stays one step, and ornament notes are never steps.
   */
  def chords(notes: Seq[SongNote], ppq: Int): Vector[Chord] = {
    val tolerance = ppq / 32
    def at(n: SongNote): Int = n.written.fold(n.start)(_._1)
    val sorted = notes.filterNot(_.ornament).sortBy(at).toVector
    sorted.foldLeft(Vector.empty[Chord]) { (acc, n) =>
      acc.lastOption match {
        case Some(c) if at(n) - c.tick <= tolerance =>
          acc.init :+ c.copy(pitches = c.pitches + n.pitch, tracks = c.tracks.updated(n.pitch, n.track))
        case _ => acc :+ Chord(at(n), Set(n.pitch), Map(n.pitch -> n.track))
      }
    }
  }

  /** A fresh run that begins `leadTicks` before the first chord, so its notes fall in from above. */
  def start(chords: Vector[Chord], ppq: Int, leadTicks: Double): Practice =
    startAt(chords, ppq, chords.headOption.fold(0.0)(_.tick - leadTicks))

  /** A fresh run from an exact position, which may be well before the first chord. */
  def startAt(chords: Vector[Chord], ppq: Int, position: Double, easy: Boolean = false): Practice =
    Practice(chords, 0, position, Set.empty, ppq / 2.0, easy)

  /** A fresh run from a position inside the song: the chords before it count as done, the rest are still to play. */
  def at(chords: Vector[Chord], ppq: Int, position: Double, easy: Boolean = false): Practice =
    Practice(chords, chords.count(_.tick < position), position, Set.empty, ppq / 2.0, easy)
}
