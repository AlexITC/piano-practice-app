package sightreading.shared

/** Both hands in one track, split at a pitch into a right-hand track (the pitch and above) and a left-hand track. Pure. */
object HandSplit {

  /** Middle C. */
  val Middle = 60

  /** The song with its only track split; any other song, or a split that leaves one hand empty, comes back as it is. */
  def apply(song: Song, at: Option[Int]): Song = at match {
    case Some(pitch) if song.tracks.size == 1 =>
      val (high, low) = song.tracks.head.notes.partition(_.pitch >= pitch)
      if (high.isEmpty || low.isEmpty) song
      else song.copy(tracks = Vector(SongTrack(0, "Right hand", high.map(_.copy(track = 0))), SongTrack(1, "Left hand", low.map(_.copy(track = 1)))))
    case _ => song
  }
}
