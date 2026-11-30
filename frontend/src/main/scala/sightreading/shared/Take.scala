package sightreading.shared

/** One thing played, `ms` after the first note of the take. */
final case class TakeEvent(ms: Double, played: Played)

/** What was recorded from the piano: events in time order, starting at the first note. */
final case class Take(events: Vector[TakeEvent]) {

  def lengthMs: Double = events.lastOption.fold(0.0)(_.ms)

  def notes: Int = events.count(_.played.isInstanceOf[Played.NoteOn])
}

object Take {

  /** The takes the page keeps. */
  val Kept = 5

  /** "0:07", "12:30": whole seconds, rounded down. */
  def formatLength(ms: Double): String = {
    val seconds = (ms / 1000.0).toInt
    f"${seconds / 60}%d:${seconds % 60}%02d"
  }

  def fileName(year: Int, month: Int, day: Int, hour: Int, minute: Int, second: Int): String =
    f"take-$year%04d$month%02d$day%02d-$hour%02d$minute%02d$second%02d.mid"
}

/**
 * Collects a take. It starts at the first key played (nothing before it is kept), leaves out the pitches in
 * `ignoring` (the control keys that start and stop it), and stops growing at [[Recorder.MaxEvents]].
 */
final case class Recorder(
    ignoring: Set[Int],
    startedAt: Option[Double] = None,
    events: Vector[TakeEvent] = Vector.empty,
    down: Set[Int] = Set.empty,
    pedal: Boolean = false
) {

  def isFull: Boolean = events.size >= Recorder.MaxEvents

  def add(what: Played, now: Double): Recorder =
    if (isFull) this
    else what match {
      case Played.NoteOn(p, _) if ignoring(p) => this
      case Played.NoteOff(p) if ignoring(p)   => this
      case Played.NoteOn(p, _) =>
        val begin = startedAt.getOrElse(now)
        copy(startedAt = Some(begin), events = events :+ TakeEvent(now - begin, what), down = down + p)
      case Played.NoteOff(p) if startedAt.isDefined && down(p) =>
        copy(events = events :+ TakeEvent(at(now), what), down = down - p)
      case Played.Pedal(isDown) if startedAt.isDefined && isDown != pedal =>
        copy(events = events :+ TakeEvent(at(now), what), pedal = isDown)
      case _ => this
    }

  /** Time in the take; never before the last event, so a late-arriving timestamp cannot reorder it. */
  private def at(now: Double): Double =
    math.max(now - startedAt.getOrElse(now), events.lastOption.fold(0.0)(_.ms))

  /** How long the take is so far: for a counter. */
  def elapsed(now: Double): Double = startedAt.fold(0.0)(now - _)

  /**
   * The take, or none when no key was played. Keys and the pedal still down are released at `now`, and the silence
   * after the last thing played is not kept.
   */
  def finish(now: Double): Option[Take] =
    if (events.isEmpty) None
    else {
      val end = at(now)
      val released = down.toVector.sorted.map(p => TakeEvent(end, Played.NoteOff(p))) ++
        Option.when(pedal)(TakeEvent(end, Played.Pedal(false)))
      Some(Take(events ++ released))
    }
}

object Recorder {
  val MaxEvents = 50_000
}

/** Writes a take as a Standard MIDI file (format 0, one track, channel 1). Pure. */
object MidiWriter {

  val Ppq = 480

  /**
   * `bpm`, `beatsPerBar` and `beatTicks` (the song's, as in [[Song]]) set the file's tempo and time signature, so that
   * bars in the take line up with bars in the song.
   */
  def write(take: Take, bpm: Int, beatsPerBar: Int, beatTicks: Int, ppq: Int = Ppq): Array[Byte] = {
    val denominatorExponent = {
      val denominator = math.max(ppq * 4 / math.max(beatTicks, 1), 1)
      Integer.numberOfTrailingZeros(Integer.highestOneBit(denominator))
    }
    val micros = 60_000_000 / math.max(bpm, 1)

    def ticks(ms: Double): Long = math.round(ms * bpm * ppq / 60_000.0)
    // At the same tick a release goes first, so a repeated key is heard twice.
    def order(p: Played): Int = p match {
      case _: Played.NoteOff => 0
      case _: Played.Pedal   => 1
      case _: Played.NoteOn  => 2
    }
    val body = Vector.newBuilder[Byte]
    def bytes(values: Int*): Unit = values.foreach(v => body += v.toByte)
    def delta(value: Long): Unit = {
      val groups = Iterator.iterate(value)(_ >> 7).takeWhile(_ > 0).map(_ & 0x7f).toVector.reverse
      val digits = if (groups.isEmpty) Vector(0L) else groups
      digits.zipWithIndex.foreach((g, i) => body += (if (i < digits.size - 1) g | 0x80 else g).toByte)
    }

    delta(0); bytes(0xff, 0x51, 0x03, (micros >> 16) & 0xff, (micros >> 8) & 0xff, micros & 0xff)
    delta(0); bytes(0xff, 0x58, 0x04, math.min(math.max(beatsPerBar, 1), 32), denominatorExponent, 24, 8)

    var previous = 0L
    take.events.map(e => (ticks(e.ms), e.played)).sortBy((t, p) => (t, order(p))).foreach { (tick, played) =>
      delta(tick - previous)
      previous = tick
      played match {
        case Played.NoteOn(pitch, velocity) => bytes(0x90, pitch & 0x7f, math.min(math.max(velocity, 1), 127))
        case Played.NoteOff(pitch)          => bytes(0x80, pitch & 0x7f, 0)
        case Played.Pedal(isDown)           => bytes(0xb0, 64, if (isDown) 127 else 0)
      }
    }
    delta(0); bytes(0xff, 0x2f, 0x00)

    val track = body.result()
    def u32(v: Int): Vector[Byte] = Vector(24, 16, 8, 0).map(s => ((v >> s) & 0xff).toByte)
    val header = "MThd".map(_.toByte).toVector ++ u32(6) ++ Vector(0, 0, 0, 1, (ppq >> 8).toByte, (ppq & 0xff).toByte)
    (header ++ "MTrk".map(_.toByte).toVector ++ u32(track.size) ++ track).toArray
  }
}
