package sightreading.shared

/** A run of the same pitch played again and again with next to no gap, e.g. four fast notes that read as one block. */
final case class Run(track: Int, pitch: Int, notes: Vector[SongNote]) {
  def count: Int = notes.size
  def start: Int = notes.head.start
  def end: Int = notes.last.end
}

/** The runs of a song, and the notes to draw in the lighter tone so neighbours stay apart. */
final case class Repeats(runs: Vector[Run], alternate: Set[SongNote])

object Repeats {

  /** A repeat counts as part of the run when it starts within a sixteenth of the previous note ending. */
  def of(song: Song): Repeats = {
    val maxGap = song.beatTicks / 4
    val runs = song.tracks.flatMap { t =>
      t.notes.filterNot(_.optional).groupBy(_.pitch).toVector.flatMap { (pitch, notes) =>
        val sorted = notes.sortBy(_.start)
        val groups = sorted.drop(1).foldLeft(Vector(Vector(sorted.head))) { (acc, n) =>
          if (n.start - acc.last.last.end <= maxGap) acc.init :+ (acc.last :+ n) else acc :+ Vector(n)
        }
        groups.filter(_.size >= 2).map(Run(t.index, pitch, _))
      }
    }.sortBy(r => (r.start, r.pitch))
    Repeats(runs, runs.flatMap(_.notes.zipWithIndex.collect { case (n, i) if i % 2 == 1 => n }).toSet)
  }
}
