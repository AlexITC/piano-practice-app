package sightreading.shared

/** One note of a song, in ticks. `track` indexes [[Song.tracks]]. */
final case class SongNote(pitch: Int, start: Int, end: Int, track: Int)

/** A hand or voice: one MIDI track, or one channel of a track that mixes several. */
final case class SongTrack(index: Int, name: String, notes: Vector[SongNote])

/** A parsed MIDI file: notes per track and a single representative tempo. The file's own tempo changes are ignored. */
final case class Song(ppq: Int, tracks: Vector[SongTrack], bpm: Int)

/** Standard MIDI file reader (formats 0 and 1, ticks per quarter note). Pure, so it is tested on the JVM and Node. */
object MidiFile {

  val MaxBytes: Int = 1_000_000
  val MaxNotes: Int = 20_000
  private val MaxNameLength = 40
  private val DefaultBpm = 120
  private val MinBpm = 20
  private val MaxBpm = 300

  private final class Malformed(msg: String) extends Exception(msg)

  private final case class Event(tick: Int, channel: Int, pitch: Int, on: Boolean)

  private final case class RawTrack(name: String, events: Vector[Event], endTick: Int)

  def parse(data: Array[Byte]): Either[String, Song] =
    if (data.length > MaxBytes) Left(s"File is too large (limit ${MaxBytes / 1000} KB)")
    else
      try Right(read(data))
      catch {
        case e: Malformed => Left(e.getMessage)
        case _: IndexOutOfBoundsException => Left("The file ends unexpectedly")
      }

  private def read(d: Array[Byte]): Song = {
    def u(i: Int): Int = d(i) & 0xff
    def u16(i: Int): Int = (u(i) << 8) | u(i + 1)
    def u32(i: Int): Long = (u16(i).toLong << 16) | u16(i + 2)

    if (d.length < 14 || d.take(4).map(_.toChar).mkString != "MThd") throw new Malformed("Not a MIDI file")
    val headerLength = u32(4)
    if (headerLength < 6 || headerLength > 1000) throw new Malformed("Not a MIDI file")
    val division = u16(12)
    if ((division & 0x8000) != 0) throw new Malformed("SMPTE time division is not supported")
    if (division == 0) throw new Malformed("Invalid time division")

    val tempos = Vector.newBuilder[(Int, Int)]
    val raws = Vector.newBuilder[RawTrack]
    var pos = 8 + headerLength.toInt
    while (pos + 8 <= d.length) {
      val length = u32(pos + 4)
      if (length > d.length - pos - 8) throw new Malformed("The file ends unexpectedly")
      val isTrack = d.slice(pos, pos + 4).map(_.toChar).mkString == "MTrk"
      if (isTrack) raws += readTrack(d, pos + 8, pos + 8 + length.toInt, tempos)
      pos += 8 + length.toInt
    }

    val tracks = splitChannels(raws.result()).zipWithIndex.map { case ((name, notes), i) =>
      SongTrack(i, if (name.isEmpty) s"Track ${i + 1}" else name, notes.map(_.copy(track = i)))
    }
    if (tracks.map(_.notes.size).sum > MaxNotes) throw new Malformed(s"Too many notes (limit $MaxNotes)")
    if (tracks.isEmpty) throw new Malformed("The file has no notes")
    val lastTick = tracks.flatMap(_.notes.map(_.end)).max
    Song(division, tracks, averageBpm(tempos.result(), lastTick))
  }

  private def readTrack(d: Array[Byte], from: Int, until: Int, tempos: scala.collection.mutable.Builder[(Int, Int), ?]): RawTrack = {
    var i = from
    def next(): Int = {
      if (i >= until) throw new Malformed("The file ends unexpectedly")
      val b = d(i) & 0xff
      i += 1
      b
    }
    def varLen(): Int = {
      var v = 0
      var n = 0
      var b = 0x80
      while ((b & 0x80) != 0) {
        if (n == 4) throw new Malformed("Invalid delta time")
        b = next()
        v = (v << 7) | (b & 0x7f)
        n += 1
      }
      v
    }
    def skip(n: Int): Unit = {
      if (n < 0 || n > until - i) throw new Malformed("The file ends unexpectedly")
      i += n
    }

    val events = Vector.newBuilder[Event]
    var name = ""
    var tick = 0L
    var status = 0
    while (i < until) {
      tick += varLen()
      if (tick > Int.MaxValue) throw new Malformed("Song is too long")
      val lead = next()
      var first = lead
      if (lead >= 0x80) {
        status = lead
        first = if (status < 0xf0 || status == 0xff) next() else 0 // the first data byte, or the meta type
      } else if (status == 0) throw new Malformed("Invalid event")
      if (status == 0xff) {
        val kind = first
        val len = varLen()
        if (kind == 0x51 && len == 3) {
          val t = (next() << 16) | (next() << 8) | next()
          if (t > 0) tempos += ((tick.toInt, t))
        } else if (kind == 0x03 && name.isEmpty) {
          val start = i
          skip(len)
          name = d.slice(start, start + len).map(b => (b & 0xff).toChar).filter(_ >= ' ').mkString.trim.take(MaxNameLength)
        } else skip(len)
      } else if (status == 0xf0 || status == 0xf7) skip(varLen())
      else {
        val kind = status & 0xf0
        val channel = status & 0x0f
        if (kind == 0xc0 || kind == 0xd0) () // program change and channel pressure carry one data byte
        else {
          val second = next()
          if (kind == 0x90) events += Event(tick.toInt, channel, first & 0x7f, on = second > 0)
          else if (kind == 0x80) events += Event(tick.toInt, channel, first & 0x7f, on = false)
        }
      }
    }
    RawTrack(name, events.result(), tick.toInt)
  }

  /** Pair note-on with note-off per channel and pitch. A track using several channels becomes one entry per channel. */
  private def splitChannels(raws: Vector[RawTrack]): Vector[(String, Vector[SongNote])] =
    raws.flatMap { raw =>
      val byChannel = raw.events.groupBy(_.channel).toVector.sortBy(_._1)
      byChannel.flatMap { case (channel, events) =>
        val notes = pair(events, raw.endTick)
        val name = if (byChannel.size > 1) s"${raw.name} (channel ${channel + 1})".trim else raw.name
        if (notes.isEmpty) None else Some((name, notes))
      }
    }

  private def pair(events: Vector[Event], endTick: Int): Vector[SongNote] = {
    val open = scala.collection.mutable.Map.empty[Int, Int]
    val out = Vector.newBuilder[SongNote]
    def close(pitch: Int, end: Int): Unit =
      open.remove(pitch).foreach(s => out += SongNote(pitch, s, math.max(end, s + 1), 0))
    events.foreach { e =>
      if (e.on) {
        close(e.pitch, e.tick) // a repeated note-on ends the previous one
        open(e.pitch) = e.tick
      } else close(e.pitch, e.tick)
    }
    open.keys.toList.foreach(close(_, endTick))
    out.result().sortBy(n => (n.start, n.pitch))
  }

  /** Tempo changes weighted by how long each lasts. Falls back to 120 bpm when the file sets none. */
  private def averageBpm(tempos: Vector[(Int, Int)], lastTick: Int): Int = {
    val sorted = tempos.sortBy(_._1)
    if (sorted.isEmpty) DefaultBpm
    else {
      val spans = sorted.zip(sorted.drop(1).map(_._1) :+ math.max(lastTick, sorted.last._1 + 1)).map { case ((from, micros), until) =>
        (60_000_000.0 / micros, math.max(until - from, 0).toDouble)
      }
      val weight = spans.map(_._2).sum
      if (weight == 0) DefaultBpm
      else math.round(spans.map((bpm, w) => bpm * w).sum / weight).toInt.max(MinBpm).min(MaxBpm)
    }
  }
}
