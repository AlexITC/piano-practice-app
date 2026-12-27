package sightreading.shared

/**
 * Reads a MusicXML score (the uncompressed `score-partwise` form) as a [[Song]]: every staff of every part is a
 * track, ties are joined, rests sound nothing. Grace notes become short notes (`SongNote.grace`): a slashed one sounds
 * just before the note it ornaments, which stays on the beat, an unslashed one takes the first part of that note's
 * length. Every tempo (sound element or metronome mark) and time signature is kept at the tick where it applies,
 * repeated sections included; a text-only "rit." without a number is not a tempo.
 * Repeats, numbered endings, D.C., D.S., Fine and To Coda are followed ([[PlayOrder]]), so the song is as long as the
 * performance. Pure, like [[MidiFile]].
 */
object MusicXml {

  val MaxBytes: Int = 5_000_000
  private val MaxNameLength = 40
  private val MaxPpq = 7680
  private val Steps = Map("C" -> 0, "D" -> 2, "E" -> 4, "F" -> 5, "G" -> 7, "A" -> 9, "B" -> 11)
  /** With grace notes the tick rate is raised to at least this, so that a thirty-second is a whole number of ticks. */
  private val GraceMinPpq = 192
  private val BeatUnits = Map("whole" -> 4.0, "half" -> 2.0, "quarter" -> 1.0, "eighth" -> 0.5, "16th" -> 0.25, "32nd" -> 0.125)

  private final class Malformed(msg: String) extends Exception(msg)

  def parse(data: Array[Byte]): Either[String, Song] =
    if (data.length > MaxBytes) Left(s"File is too large (limit ${MaxBytes / 1000} KB)")
    else Xml.parse(new String(data, "UTF-8")).left.map(_ => "Not a MIDI or MusicXML file").flatMap(fromXml)

  def fromXml(root: XmlNode): Either[String, Song] =
    try Right(read(root))
    catch { case e: Malformed => Left(e.getMessage) }

  private final case class Open(index: Int, end: Int)

  private final case class GraceNote(pitch: Int, staff: Int, finger: Option[Int])

  private def read(root: XmlNode): Song = {
    if (root.name == "score-timewise") throw new Malformed("Timewise MusicXML is not supported")
    if (root.name != "score-partwise") throw new Malformed("Not a MIDI or MusicXML file")

    val partNames = root.child("part-list").toVector.flatMap(_.all("score-part")).flatMap(p => p.attrs.get("id").map(_ -> p.textOf("part-name").getOrElse(""))).toMap
    val parts = root.all("part")
    val ppq = withGraceRoom(common(divisionsIn(root)), hasGrace(root))
    val meta = new Meta

    // Per part, per staff: the notes found so far.
    // The first part says how the music goes; the other parts follow the same order.
    val order = PlayOrder.of(marksOf(parts.headOption.fold(Vector.empty[XmlNode])(_.all("measure"))))
    val tracks = Vector.newBuilder[(String, Vector[SongNote])]
    var total = 0
    parts.zipWithIndex.foreach { (part, partIndex) =>
      val staffNotes = scala.collection.mutable.Map.empty[Int, Vector[SongNote]]
      val ties = scala.collection.mutable.Map.empty[(Int, Int), Open] // staff and pitch -> the sounding note a tie continues
      var divisions = 0
      // The grace notes met since the last played note, one entry per step (a chord of graces is one step), and whether the first one is slashed.
      var graces = Vector.empty[Vector[GraceNote]]
      var slashed = false
      var measureStart = 0
      var firstLength = Option.empty[Int]
      var firstImplicit = false
      def append(staff: Int, n: SongNote): Int = {
        val notes = staffNotes.getOrElse(staff, Vector.empty)
        staffNotes(staff) = notes :+ n
        total += 1
        if (total > MidiFile.MaxNotes) throw new Malformed(s"Too many notes (limit ${MidiFile.MaxNotes})")
        notes.size
      }
      val written = part.all("measure")
      order.filter(_ < written.size).zipWithIndex.foreach { (writtenIndex, measureIndex) =>
        val measure = written(writtenIndex)
        var pos = measureStart
        var furthest = measureStart
        var chordStart = measureStart
        var graceDelay = 0 // how far the notes of the current chord start later because graces take the first part of them
        def scale(units: Int): Int = if (divisions == 0) throw new Malformed("The score has no divisions") else units * (ppq / divisions)
        def number(n: XmlNode, child: String): Int = n.textOf(child).flatMap(_.toDoubleOption).fold(0)(math.round(_).toInt)
        measure.children.foreach { e =>
          e.name match {
            case "attributes" =>
              e.textOf("divisions").flatMap(_.toIntOption).filter(_ > 0).foreach(divisions = _)
              e.child("time").foreach(meta.signature(_, ppq, pos))
            case "sound" => meta.tempo(e, pos)
            case "direction" =>
              // A sound element's tempo is exact; the printed metronome mark is the fallback for the same direction.
              val before = meta.tempos.size
              e.all("sound").foreach(meta.tempo(_, pos))
              if (meta.tempos.size == before) e.all("direction-type").flatMap(_.all("metronome")).foreach(meta.metronome(_, pos))
            case "backup"  => pos -= scale(number(e, "duration"))
            case "forward" => pos += scale(number(e, "duration")); furthest = math.max(furthest, pos)
            case "note" if e.has("grace") =>
              val pitch = e.child("pitch").flatMap(pitchOf).filter(p => p >= 0 && p <= 127)
              if (!e.has("cue")) pitch.foreach { p =>
                val grace = GraceNote(p, e.textOf("staff").flatMap(_.toIntOption).getOrElse(1), fingerOf(e))
                if (e.has("chord") && graces.nonEmpty) graces = graces.init :+ (graces.last :+ grace)
                else {
                  if (graces.isEmpty) slashed = e.child("grace").exists(_.attrs.get("slash").contains("yes"))
                  graces :+= Vector(grace)
                }
              }
            case "note" =>
              val duration = scale(number(e, "duration"))
              val isChord = e.has("chord")
              val start = if (isChord) chordStart else pos
              if (!isChord) { chordStart = pos; pos += duration }
              furthest = math.max(furthest, pos)
              val pitch = e.child("pitch").flatMap(pitchOf)
              val playable = !e.has("cue") && !e.has("rest") && duration > 0 && pitch.exists(p => p >= 0 && p <= 127)
              if (!isChord) {
                graceDelay = 0
                if (playable && graces.nonEmpty) {
                  val (delay, slots) = placeGraces(graces.size, slashed, start, duration, ppq)
                  graceDelay = delay
                  graces.zip(slots).foreach { (step, slot) =>
                    step.foreach(g => append(g.staff, SongNote(g.pitch, slot._1, slot._2, 0, g.finger, grace = true)))
                  }
                }
                graces = Vector.empty
              }
              if (playable) {
                pitch.foreach { p =>
                  val staff = e.textOf("staff").flatMap(_.toIntOption).getOrElse(1)
                  val types = (e.all("tie") ++ e.child("notations").toVector.flatMap(_.all("tied"))).flatMap(_.attrs.get("type")).toSet
                  val key = (staff, p)
                  val open = if (types("stop")) ties.get(key).filter(_.end == start) else None
                  val notes = staffNotes.getOrElse(staff, Vector.empty)
                  val index = open match {
                    case Some(o) =>
                      staffNotes(staff) = notes.updated(o.index, notes(o.index).copy(end = start + duration))
                      o.index
                    case None =>
                      append(staff, SongNote(p, start + graceDelay, start + duration, 0, fingerOf(e)))
                  }
                  if (types("start")) ties(key) = Open(index, start + duration) else ties.remove(key)
                }
              }
            case _ => ()
          }
        }
        if (measureIndex == 0 && partIndex == 0) {
          firstLength = Some(furthest - measureStart)
          firstImplicit = measure.attrs.get("implicit").contains("yes") || measure.attrs.get("number").contains("0")
        }
        measureStart = furthest
      }
      val name = partNames.getOrElse(part.attrs.getOrElse("id", ""), "").take(MaxNameLength)
      val staves = staffNotes.keys.toVector.sorted
      staves.foreach { staff =>
        val label = if (staves.size > 1) s"${if (name.isEmpty) s"Part ${partIndex + 1}" else name} (staff $staff)" else name
        tracks += ((label, staffNotes(staff)))
      }
      meta.pickup = meta.pickup.orElse(if (partIndex == 0 && firstImplicit) firstLength else None)
    }

    val named = tracks.result().filter(_._2.nonEmpty)
    if (named.isEmpty) throw new Malformed("The file has no notes")
    val firstMeter = MeterMap.of(ppq, meta.meters).changes.head
    val barTicks = firstMeter.barTicks
    // A pickup measure is shorter than a bar: leave the missing part empty so that the bar lines fall where the score has them.
    val shift = meta.pickup.filter(l => l > 0 && l < barTicks).fold(0)(barTicks - _)
    val songTracks = named.zipWithIndex.map { case ((name, notes), i) =>
      SongTrack(i, if (name.isEmpty) s"Track ${i + 1}" else name, notes.map(n => n.copy(start = n.start + shift, end = n.end + shift, track = i)).sortBy(n => (n.start, n.pitch)))
    }
    Song.of(ppq, songTracks, TempoMap.of(ppq, meta.tempos.map(c => c.copy(tick = c.tick + shift))), MeterMap.of(ppq, meta.meters.map(c => c.copy(tick = c.tick + shift))))
  }

  /**
   * Where the grace notes before a note go, as the note's delay and a (start, end) per step. Slashed graces take a
   * thirty-second each (less when there are many, at most an eighth in all) just before the note, which stays on the
   * beat; unslashed ones, and any that would start before the piece, take half of the note's length from its start.
   */
  private def placeGraces(steps: Int, slashed: Boolean, start: Int, duration: Int, ppq: Int): (Int, Vector[(Int, Int)]) = {
    val before = math.max(ppq / 32 + 1, math.min(ppq / 8, ppq / 2 / steps))
    if (slashed && start >= steps * before) (0, Vector.tabulate(steps)(i => (start - (steps - i) * before, start - (steps - i - 1) * before)))
    else {
      val slice = duration / 2 / steps
      (steps * slice, Vector.tabulate(steps)(i => (start + i * slice, start + (i + 1) * slice)).filter(_ => slice > 0))
    }
  }

  private def hasGrace(n: XmlNode): Boolean = n.name == "grace" || n.children.exists(hasGrace)

  private def withGraceRoom(ppq: Int, graces: Boolean): Int =
    if (graces && ppq < GraceMinPpq && ((GraceMinPpq + ppq - 1) / ppq) * ppq <= MaxPpq) ((GraceMinPpq + ppq - 1) / ppq) * ppq else ppq

  /** The finger a note is marked with: the first digit 1 to 5 of its fingering (so "3-1" and substitutions give the first). */
  private def fingerOf(note: XmlNode): Option[Int] =
    note.child("notations").flatMap(_.child("technical")).flatMap(_.child("fingering")).flatMap(_.text.find(c => c >= '1' && c <= '5')).map(_ - '0')

  private final class Meta {
    var tempos = Vector.empty[TempoChange]
    var meters = Vector.empty[MeterChange]
    var pickup = Option.empty[Int]

    def tempo(sound: XmlNode, tick: Int): Unit =
      sound.attrs.get("tempo").flatMap(_.toDoubleOption).filter(_ > 0).foreach(t => tempos :+= TempoChange(tick, math.round(t).toDouble))

    def metronome(m: XmlNode, tick: Int): Unit = {
      val unit = m.textOf("beat-unit").flatMap(BeatUnits.get)
      val perMinute = m.textOf("per-minute").flatMap(_.toDoubleOption)
      for (u <- unit; n <- perMinute if n > 0) tempos :+= TempoChange(tick, math.round(n * u * (if (m.has("beat-unit-dot")) 1.5 else 1.0)).toDouble)
    }

    def signature(t: XmlNode, ppq: Int, tick: Int): Unit = {
      val beats = t.textOf("beats").map(_.split('+').flatMap(_.trim.toIntOption).sum)
      val kind = t.textOf("beat-type").flatMap(_.toIntOption)
      for (b <- beats; k <- kind if b >= 1 && b <= 32 && k >= 1 && k <= 64 && (ppq * 4) % k == 0) meters :+= MeterChange(tick, b, math.max(ppq * 4 / k, 1))
    }
  }

  private def marksOf(measures: Vector[XmlNode]): Vector[MeasureMarks] = {
    var ending = Set.empty[Int] // the numbered ending that is open
    measures.map { measure =>
      val barlines = measure.all("barline")
      val repeats = barlines.flatMap(_.child("repeat"))
      val opened = barlines.flatMap(_.child("ending")).filter(e => e.attrs.get("type").contains("start"))
      opened.headOption.foreach(e => ending = endingNumbers(e.attrs.getOrElse("number", "")))
      val closes = barlines.flatMap(_.child("ending")).exists(e => e.attrs.get("type").exists(t => t == "stop" || t == "discontinue"))
      val sounds = measure.all("sound") ++ measure.all("direction").flatMap(_.all("sound"))
      def attr(name: String): Option[String] = sounds.flatMap(_.attrs.get(name)).headOption
      val marks = MeasureMarks(
        forward = repeats.exists(_.attrs.get("direction").contains("forward")),
        backward = repeats.find(_.attrs.get("direction").contains("backward")).map(_.attrs.get("times").flatMap(_.toIntOption).filter(_ > 1).getOrElse(2)),
        endings = ending,
        segno = attr("segno"),
        coda = attr("coda"),
        toCoda = attr("tocoda"),
        dalSegno = attr("dalsegno"),
        daCapo = attr("dacapo").contains("yes"),
        fine = attr("fine").isDefined
      )
      if (closes) ending = Set.empty
      marks
    }
  }

  /** "1", "1, 2" or "1-3" as the numbers of the endings. */
  private def endingNumbers(text: String): Set[Int] =
    text.split(',').toSet.flatMap { part =>
      part.trim.split('-').map(_.trim.toIntOption) match {
        case Array(Some(a), Some(b)) if a <= b && b - a < 16 => (a to b).toSet
        case Array(Some(a))                                  => Set(a)
        case _                                               => Set.empty[Int]
      }
    }

  private def pitchOf(p: XmlNode): Option[Int] =
    for {
      step <- p.textOf("step").flatMap(Steps.get)
      octave <- p.textOf("octave").flatMap(_.toIntOption)
    } yield (octave + 1) * 12 + step + p.textOf("alter").flatMap(_.toDoubleOption).fold(0)(a => math.round(a).toInt)

  private def divisionsIn(n: XmlNode): Vector[Int] =
    (if (n.name == "divisions") n.text.toIntOption.filter(_ > 0).toVector else Vector.empty) ++ n.children.flatMap(divisionsIn)

  /** The smallest tick rate every `divisions` value divides into, so no note falls between ticks. */
  private def common(divisions: Vector[Int]): Int = {
    def gcd(a: Int, b: Int): Int = if (b == 0) a else gcd(b, a % b)
    val lcm = divisions.distinct.foldLeft(1L)((a, b) => if (a > MaxPpq) a else a / gcd(a.toInt, b) * b)
    if (divisions.isEmpty) throw new Malformed("The score has no divisions")
    if (lcm > MaxPpq) throw new Malformed("The score's time divisions are not supported")
    lcm.toInt
  }
}
