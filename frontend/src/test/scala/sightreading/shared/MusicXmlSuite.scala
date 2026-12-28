package sightreading.shared

class XmlSuite extends munit.FunSuite {

  test("elements, attributes, text, entities and character references") {
    val root = Xml.parse("""<?xml version="1.0"?><!-- c --><a x="1" y='2'><b>A &amp; B &#65;&#x42;</b><c/><![CDATA[<raw>]]></a>""").toOption.get
    assertEquals(root.attrs, Map("x" -> "1", "y" -> "2"))
    assertEquals(root.textOf("b"), Some("A & B AB"))
    assert(root.has("c"))
    assertEquals(root.text, "<raw>")
  }

  test("a DOCTYPE is skipped but its entities are not expanded") {
    val ok = Xml.parse("""<!DOCTYPE score-partwise PUBLIC "-//Recordare//DTD MusicXML 4.0 Partwise//EN" "http://www.musicxml.org/dtds/partwise.dtd"><a/>""")
    assertEquals(ok.map(_.name), Right("a"))
    val bomb = Xml.parse("""<!DOCTYPE a [<!ENTITY x "boom">]><a>&x;</a>""")
    assert(bomb.isLeft)
  }

  test("broken documents are refused") {
    assert(Xml.parse("").isLeft)
    assert(Xml.parse("<a><b></a>").isLeft)
    assert(Xml.parse("<a>").isLeft)
    assert(Xml.parse("text").isLeft)
    assert(Xml.parse("<a x=1/>").isLeft)
  }

  test("nesting is limited") {
    assert(Xml.parse("<a>" * (Xml.MaxDepth + 2) + "</a>" * (Xml.MaxDepth + 2)).isLeft)
  }
}

class ZipSuite extends munit.FunSuite {

  private def le(v: Long, n: Int): Vector[Byte] = (0 until n).map(i => ((v >> (8 * i)) & 0xff).toByte).toVector

  /** A zip holding the given files uncompressed (method 0). */
  private def zip(files: (String, String)*): Array[Byte] = {
    var out = Vector.empty[Byte]
    var directory = Vector.empty[Byte]
    files.foreach { (name, content) =>
      val n = name.map(_.toByte).toVector
      val body = content.map(_.toByte).toVector
      val offset = out.size
      out ++= le(0x04034b50L, 4) ++ le(20, 2) ++ le(0, 2) ++ le(0, 2) ++ le(0, 4) ++ le(0, 4) ++ le(body.size, 4) ++ le(body.size, 4) ++ le(n.size, 2) ++ le(0, 2) ++ n ++ body
      directory ++= le(0x02014b50L, 4) ++ le(20, 2) ++ le(20, 2) ++ le(0, 2) ++ le(0, 2) ++ le(0, 4) ++ le(0, 4) ++ le(body.size, 4) ++ le(body.size, 4) ++
        le(n.size, 2) ++ le(0, 2) ++ le(0, 2) ++ le(0, 2) ++ le(0, 2) ++ le(0, 4) ++ le(offset, 4) ++ n
    }
    val start = out.size
    (out ++ directory ++ le(0x06054b50L, 4) ++ le(0, 2) ++ le(0, 2) ++ le(files.size, 2) ++ le(files.size, 2) ++ le(directory.size, 4) ++ le(start, 4) ++ le(0, 2)).toArray
  }

  test("the files of an archive are listed and read back") {
    val z = zip("META-INF/container.xml" -> "<c/>", "score.xml" -> "<s/>")
    assert(Zip.isZip(z))
    val entries = Zip.entries(z).toOption.get
    assertEquals(entries.map(_.name), Vector("META-INF/container.xml", "score.xml"))
    assertEquals(new String(Zip.stored(z, entries(1)).toOption.get), "<s/>")
  }

  test("something that is not a zip, or is cut short, is refused") {
    assert(Zip.entries("hello world, not a zip at all".getBytes).isLeft)
    val z = zip("a.xml" -> "<a/>")
    assert(Zip.entries(z.take(z.length - 10)).isLeft)
  }

  test("the score is the root file the container names, else the first xml outside META-INF") {
    val container = Xml.parse("""<container><rootfiles><rootfile full-path="music/song.xml" media-type="x"/></rootfiles></container>""").toOption
    assertEquals(Mxl.scorePath(container, Seq("a.xml")), Some("music/song.xml"))
    assertEquals(Mxl.scorePath(None, Seq("META-INF/container.xml", "s.musicxml")), Some("s.musicxml"))
    assertEquals(Mxl.scorePath(None, Seq("META-INF/container.xml")), None)
  }
}

class MusicXmlSuite extends munit.FunSuite {

  private def note(step: String, octave: Int, duration: Int, extra: String = "", alter: Option[Int] = None): String =
    s"<note>${if (extra.contains("<chord/>")) "<chord/>" else ""}<pitch><step>$step</step>${alter.fold("")(a => s"<alter>$a</alter>")}<octave>$octave</octave></pitch><duration>$duration</duration>${extra.replace("<chord/>", "")}</note>"

  private def score(body: String, partList: String = """<part-list><score-part id="P1"><part-name>Piano</part-name></score-part></part-list>"""): String =
    s"""<?xml version="1.0"?><score-partwise version="4.0">$partList<part id="P1">$body</part></score-partwise>"""

  private def measure(n: Int, content: String, attributes: String = "", extra: String = ""): String =
    s"""<measure number="$n"$extra>$attributes$content</measure>"""

  private val fourFour = "<attributes><divisions>2</divisions><time><beats>4</beats><beat-type>4</beat-type></time></attributes>"

  private def parse(xml: String): Song = MusicXml.parse(xml.getBytes("UTF-8")).fold(e => fail(e), identity)

  test("the finger of a note is read from its fingering, the first digit when there are several") {
    def fingered(f: String) = s"<notations><technical><fingering>$f</fingering></technical></notations>"
    val song = parse(score(measure(1, note("C", 4, 2, fingered("1")) + note("D", 4, 2, fingered("3-1")) + note("E", 4, 2, fingered("x")) + note("F", 4, 2), fourFour)))
    assertEquals(song.tracks.head.notes.map(_.finger), Vector(Some(1), Some(3), None, None))
  }

  test("pitches, durations and time signature") {
    val song = parse(score(measure(1, note("C", 4, 2) + note("D", 4, 2, alter = Some(1)) + note("A", 3, 4), fourFour)))
    assertEquals(song.ppq, 2)
    assertEquals((song.beatsPerBar, song.beatTicks), (4, 2))
    assertEquals(song.tracks.head.notes.map(n => (n.pitch, n.start, n.end)), Vector((60, 0, 2), (57, 4, 8), (63, 2, 4)).sortBy(x => (x._2, x._1)))
    assertEquals(song.tracks.head.name, "Piano")
  }

  test("a chord sounds together, rests only take time") {
    val body = note("C", 4, 2) + note("E", 4, 2, "<chord/>") + "<note><rest/><duration>2</duration></note>" + note("G", 4, 2)
    val song = parse(score(measure(1, body, fourFour)))
    assertEquals(song.tracks.head.notes.map(n => (n.pitch, n.start)), Vector((60, 0), (64, 0), (67, 4)))
  }

  test("backup returns to the start for a second voice") {
    val body = note("C", 5, 4) + "<backup><duration>4</duration></backup>" + note("C", 3, 2) + note("G", 3, 2)
    val song = parse(score(measure(1, body, fourFour)))
    assertEquals(song.tracks.head.notes.map(n => (n.pitch, n.start)), Vector((48, 0), (72, 0), (55, 2)))
  }

  test("tied notes become one long note, in the next measure too") {
    val m1 = measure(1, note("C", 4, 8, """<tie type="start"/>"""), fourFour)
    val m2 = measure(2, note("C", 4, 4, """<tie type="stop"/>""") + note("D", 4, 4))
    val notes = parse(score(m1 + m2)).tracks.head.notes
    assertEquals(notes.map(n => (n.pitch, n.start, n.end)), Vector((60, 0, 12), (62, 12, 16)))
  }

  test("a tie to a note that does not follow is not joined") {
    val m = measure(1, note("C", 4, 2, """<tie type="start"/>""") + note("D", 4, 2) + note("C", 4, 2, """<tie type="stop"/>"""), fourFour)
    assertEquals(parse(score(m)).tracks.head.notes.size, 3)
  }

  test("each staff of a part is its own track, empty ones are dropped") {
    val body = note("C", 5, 4, "<staff>1</staff>") + "<backup><duration>4</duration></backup>" + note("C", 3, 4, "<staff>2</staff>")
    val song = parse(score(measure(1, body, fourFour)))
    assertEquals(song.tracks.map(_.name), Vector("Piano (staff 1)", "Piano (staff 2)"))
    assertEquals(song.tracks.map(_.notes.map(_.pitch)), Vector(Vector(72), Vector(48)))
    assertEquals(song.tracks.map(_.index), Vector(0, 1))
  }

  test("two parts are two tracks, and a part without notes is left out") {
    val xml = """<score-partwise><part-list><score-part id="P1"><part-name>Violin</part-name></score-part><score-part id="P2"><part-name>Cello</part-name></score-part><score-part id="P3"><part-name>Silent</part-name></score-part></part-list>""" +
      s"""<part id="P1">${measure(1, note("A", 4, 2), fourFour)}</part><part id="P2">${measure(1, note("A", 2, 2), fourFour)}</part><part id="P3">${measure(1, "<note><rest/><duration>2</duration></note>", fourFour)}</part></score-partwise>"""
    assertEquals(parse(xml).tracks.map(_.name), Vector("Violin", "Cello"))
  }

  test("cue notes and unpitched notes are not played") {
    val body = note("C", 4, 2, "<cue/>") +
      "<note><unpitched><display-step>E</display-step><display-octave>4</display-octave></unpitched><duration>2</duration></note>" + note("E", 4, 2)
    assertEquals(parse(score(measure(1, body, fourFour))).tracks.head.notes.map(_.pitch), Vector(64))
  }

  private def grace(step: String, octave: Int, extra: String = "", slash: Boolean = true): String =
    s"""<note><grace${if (slash) """ slash="yes"""" else ""}/>${if (extra.contains("<chord/>")) "<chord/>" else ""}<pitch><step>$step</step><octave>$octave</octave></pitch>${extra.replace("<chord/>", "")}</note>"""

  /** Pitch, start, end of the notes of the first track, with the grace flag, in song order. */
  private def played(song: Song): Vector[(Int, Int, Int, Boolean)] = song.tracks.head.notes.map(n => (n.pitch, n.start, n.end, n.grace))

  private val lead = measure(1, note("C", 4, 8), fourFour) // a whole bar before the graces, so they have room

  test("a slashed grace note sounds just before its note, which stays on the beat") {
    val song = parse(score(lead + measure(2, grace("D", 4) + note("E", 4, 4))))
    assertEquals(song.ppq, 192)
    val n = played(song)
    val g = n.find(_._4).get
    val main = n.find(x => x._1 == 64).get
    assertEquals(main._2, 8 * 96) // 4 beats of 2 divisions at 192 ppq: the beat is where the score has it
    assertEquals(g._3, main._2)
    assertEquals(g._3 - g._2, 192 / 8) // a thirty-second
    assertEquals(main._3 - main._2, 4 * 96) // the note keeps its whole length
  }

  test("several slashed grace notes share an eighth before the note, in order") {
    val song = parse(score(lead + measure(2, grace("C", 5) + grace("A", 4) + grace("G", 4) + grace("A", 4) + grace("B", 4) + note("E", 4, 4))))
    val g = played(song).filter(_._4)
    assertEquals(g.map(_._1), Vector(72, 69, 67, 69, 71))
    val main = played(song).find(x => !x._4 && x._1 == 64).get
    assertEquals(g.last._3, main._2)
    assertEquals(g.map(x => x._3 - x._2).distinct, Vector(192 / 2 / 5))
    assertEquals(g.zip(g.tail).forall((a, b) => a._3 == b._2), true)
    assertEquals(g.head._2, main._2 - 5 * (192 / 2 / 5): Int)
  }

  test("an unslashed grace note takes half of the note after it, which starts later and ends where it did") {
    val song = parse(score(measure(1, grace("D", 4, slash = false) + note("E", 4, 4) + note("F", 4, 4), fourFour)))
    val n = played(song)
    assertEquals(n, Vector((62, 0, 192, true), (64, 192, 384, false), (65, 384, 768, false)))
  }

  test("unslashed grace notes split the half among them") {
    val song = parse(score(measure(1, grace("D", 4, slash = false) + grace("C", 4, slash = false) + note("E", 4, 4), fourFour)))
    assertEquals(played(song), Vector((62, 0, 96, true), (60, 96, 192, true), (64, 192, 384, false)).sortBy(x => (x._2, x._1)))
  }

  test("slashed grace notes at the first note of the piece take time from the note instead of starting before zero") {
    val song = parse(score(measure(1, grace("D", 4) + note("E", 4, 4), fourFour)))
    assert(played(song).forall(_._2 >= 0))
    assertEquals(played(song), Vector((62, 0, 192, true), (64, 192, 384, false)))
  }

  test("grace notes at the start of a measure sound before the barline and stay on the beat") {
    val song = parse(score(lead + measure(2, grace("D", 4) + note("E", 4, 4))))
    val g = played(song).find(_._4).get
    assert(g._2 < 8 * 96 && g._3 == 8 * 96)
  }

  test("a chord of grace notes is one step, and the main note's chord moves together") {
    val body = grace("D", 4, slash = false) + grace("F", 4, "<chord/>", slash = false) + note("E", 4, 4) + note("G", 4, 4, "<chord/>")
    val n = played(parse(score(measure(1, body, fourFour))))
    assertEquals(n.filter(_._4).map(x => (x._1, x._2, x._3)).toSet, Set((62, 0, 192), (65, 0, 192)))
    assertEquals(n.filterNot(_._4).map(x => (x._1, x._2, x._3)).toSet, Set((64, 192, 384), (67, 192, 384)))
  }

  test("a grace note keeps its finger and its staff") {
    val fingered = "<notations><technical><fingering>2</fingering></technical></notations>"
    def staff(n: Int) = s"<staff>$n</staff>"
    val m1 = measure(1, note("C", 5, 8, staff(1)) + "<backup><duration>8</duration></backup>" + note("C", 3, 8, staff(2)), fourFour)
    val m2 = measure(2, grace("D", 3, fingered + staff(2)) + note("E", 3, 4, staff(2)) + "<backup><duration>4</duration></backup>" + note("C", 5, 4, staff(1)))
    val left = parse(score(m1 + m2)).tracks.find(_.name.endsWith("(staff 2)")).get.notes
    assertEquals(left.find(_.grace).flatMap(_.finger), Some(2))
    assertEquals(left.map(_.pitch).toSet, Set(48, 50, 52))
  }

  test("grace notes in a repeated section sound each time") {
    val m1 = measure(1, note("C", 4, 8), fourFour + """<barline location="left"><repeat direction="forward"/></barline>""")
    val m2 = measure(2, grace("D", 4) + note("E", 4, 8) + """<barline location="right"><repeat direction="backward"/></barline>""")
    val n = played(parse(score(m1 + m2)))
    assertEquals(n.count(_._4), 2)
    assertEquals(n.count(_._1 == 64), 2)
  }

  test("the song without its grace notes, and whether it has any") {
    val song = parse(score(lead + measure(2, grace("D", 4) + note("E", 4, 4))))
    assert(song.hasGraces)
    assertEquals(played(song.withoutGraces).map(_._1), Vector(60, 64))
    assert(!song.withoutGraces.hasGraces)
  }

  test("a grace note before a rest is dropped") {
    val body = grace("D", 4) + "<note><rest/><duration>2</duration></note>" + note("E", 4, 2)
    assertEquals(played(parse(score(measure(1, body, fourFour)))).map(_._1), Vector(64))
  }

  test("a score without grace notes keeps its tick rate") {
    assertEquals(parse(score(measure(1, note("C", 4, 2), fourFour))).ppq, 2)
  }

  test("tempo comes from a sound element, else from the metronome mark, else 120") {
    val sound = """<direction><sound tempo="90"/></direction>"""
    assertEquals(parse(score(measure(1, sound + note("C", 4, 2), fourFour))).bpm, 90)
    val metronome = """<direction><direction-type><metronome><beat-unit>half</beat-unit><per-minute>50</per-minute></metronome></direction-type></direction>"""
    assertEquals(parse(score(measure(1, metronome + note("C", 4, 2), fourFour))).bpm, 100)
    assertEquals(parse(score(measure(1, note("C", 4, 2), fourFour))).bpm, 120)
  }

  test("every tempo is kept at its tick; a rit. without a number is not one") {
    def tempo(bpm: Int) = s"""<direction><sound tempo="$bpm"/></direction>"""
    val rit = """<direction><direction-type><words>rit.</words></direction-type></direction>"""
    val song = parse(score(measure(1, tempo(60) + note("C", 4, 8), fourFour) + measure(2, rit + note("D", 4, 8)) + measure(3, tempo(120) + note("E", 4, 8))))
    assertEquals(song.tempos.changes, Vector(TempoChange(0, 60), TempoChange(16, 120)))
    assertEquals(song.bpm, 60)
  }

  test("a metronome mark in the middle of a measure lands at its tick") {
    val metronome = """<direction><direction-type><metronome><beat-unit>quarter</beat-unit><per-minute>90</per-minute></metronome></direction-type></direction>"""
    val song = parse(score(measure(1, note("C", 4, 4) + metronome + note("D", 4, 4), fourFour)))
    assertEquals(song.tempos.changes, Vector(TempoChange(0, 90)))
    val before = """<direction><sound tempo="60"/></direction>"""
    assertEquals(parse(score(measure(1, before + note("C", 4, 4) + metronome + note("D", 4, 4), fourFour))).tempos.changes, Vector(TempoChange(0, 60), TempoChange(4, 90)))
  }

  test("tempo marks inside a repeated section apply again on each pass, at the expanded tick") {
    def tempo(bpm: Int) = s"""<direction><sound tempo="$bpm"/></direction>"""
    val m1 = measure(1, """<barline location="left"><repeat direction="forward"/></barline>""" + tempo(60) + note("C", 4, 8), fourFour)
    val m2 = measure(2, tempo(120) + note("D", 4, 8) + """<barline location="right"><repeat direction="backward"/></barline>""")
    val m3 = measure(3, note("E", 4, 8))
    val song = parse(score(m1 + m2 + m3))
    assertEquals(song.tempos.changes, Vector(TempoChange(0, 60), TempoChange(8, 120), TempoChange(16, 60), TempoChange(24, 120)))
  }

  test("a tempo in a skipped first ending is not applied") {
    def tempo(bpm: Int) = s"""<direction><sound tempo="$bpm"/></direction>"""
    val m1 = measure(1, """<barline location="left"><repeat direction="forward"/></barline>""" + tempo(100) + note("C", 4, 8), fourFour)
    val m2 = measure(2, """<barline location="left"><ending number="1" type="start"/></barline>""" + tempo(50) + note("D", 4, 8) +
      """<barline location="right"><ending number="1" type="stop"/><repeat direction="backward"/></barline>""")
    val m3 = measure(3, """<barline location="left"><ending number="2" type="start"/></barline>""" + note("E", 4, 8) +
      """<barline location="right"><ending number="2" type="stop"/></barline>""")
    // Played: 1, 2, 1, 3. The 50 applies on the first pass only, and the second pass of measure 1 goes back to 100.
    assertEquals(parse(score(m1 + m2 + m3)).tempos.changes, Vector(TempoChange(0, 100), TempoChange(8, 50), TempoChange(16, 100)))
  }

  test("every time signature is kept at its tick, also after a pickup measure") {
    val threeFour = "<attributes><time><beats>3</beats><beat-type>4</beat-type></time></attributes>"
    val plain = parse(score(measure(1, note("C", 4, 8), fourFour) + measure(2, note("D", 4, 6), threeFour) + measure(3, note("E", 4, 6))))
    assertEquals(plain.meters.changes, Vector(MeterChange(0, 4, 2), MeterChange(8, 3, 2)))
    assertEquals((plain.beatsPerBar, plain.beatTicks), (4, 2))
    assertEquals((1 to 3).map(b => Bars.format(plain.meters.barStart(b - 1), plain)), Seq("1.1", "2.1", "3.1"))
    assertEquals(plain.lengthTicks, 20)
    val pickup = parse(score(measure(0, note("G", 4, 2), fourFour, """ implicit="yes"""") + measure(1, note("C", 5, 8)) + measure(2, note("D", 5, 6), threeFour)))
    // The pickup starts 6 ticks in, bar 2 is 3/4 and starts where the 4/4 bar ends.
    assertEquals(pickup.meters.changes, Vector(MeterChange(0, 4, 2), MeterChange(16, 3, 2)))
  }

  test("3/8 and a compound beats value") {
    val attrs = "<attributes><divisions>2</divisions><time><beats>3</beats><beat-type>8</beat-type></time></attributes>"
    val song = parse(score(measure(1, note("C", 4, 3), attrs)))
    assertEquals((song.beatsPerBar, song.beatTicks), (3, 1))
    val plus = "<attributes><divisions>2</divisions><time><beats>3+2</beats><beat-type>4</beat-type></time></attributes>"
    assertEquals(parse(score(measure(1, note("C", 4, 2), plus))).beatsPerBar, 5)
  }

  test("different divisions in one score share a tick rate") {
    val m1 = measure(1, note("C", 4, 4), "<attributes><divisions>4</divisions><time><beats>1</beats><beat-type>4</beat-type></time></attributes>")
    val m2 = measure(2, note("D", 4, 3), "<attributes><divisions>3</divisions></attributes>")
    val song = parse(score(m1 + m2))
    assertEquals(song.ppq, 12)
    assertEquals(song.tracks.head.notes.map(n => (n.start, n.end)), Vector((0, 12), (12, 24)))
  }

  test("a pickup measure moves the song so the bar lines line up") {
    val m0 = measure(0, note("G", 4, 2), fourFour, """ implicit="yes"""")
    val m1 = measure(1, note("C", 5, 8))
    val song = parse(score(m0 + m1))
    // A bar is 8 ticks and the pickup is 2, so the pickup starts 6 ticks in and bar 1 starts at 8.
    assertEquals(song.tracks.head.notes.map(n => (n.pitch, n.start)), Vector((67, 6), (72, 8)))
  }

  test("a repeated section is played twice, one after the other") {
    val m1 = measure(1, """<barline location="left"><repeat direction="forward"/></barline>""" + note("C", 4, 8), fourFour)
    val m2 = measure(2, note("D", 4, 8) + """<barline location="right"><repeat direction="backward"/></barline>""")
    val m3 = measure(3, note("E", 4, 8))
    val notes = parse(score(m1 + m2 + m3)).tracks.head.notes
    assertEquals(notes.map(n => (n.pitch, n.start)), Vector((60, 0), (62, 8), (60, 16), (62, 24), (64, 32)))
  }

  test("numbered endings and every part follow the same order") {
    def part(id: String, octave: Int) =
      s"""<part id="$id">""" +
        measure(1, """<barline location="left"><repeat direction="forward"/></barline>""" + note("C", octave, 8), fourFour) +
        measure(2, """<barline location="left"><ending number="1" type="start"/></barline>""" + note("D", octave, 8) +
          """<barline location="right"><ending number="1" type="stop"/><repeat direction="backward"/></barline>""") +
        measure(3, """<barline location="left"><ending number="2" type="start"/></barline>""" + note("E", octave, 8) +
          """<barline location="right"><ending number="2" type="stop"/></barline>""") +
        "</part>"
    val list = """<part-list><score-part id="P1"><part-name>A</part-name></score-part><score-part id="P2"><part-name>B</part-name></score-part></part-list>"""
    val song = parse(s"""<score-partwise>$list${part("P1", 5)}${part("P2", 3)}</score-partwise>""")
    assertEquals(song.tracks.map(_.notes.map(_.pitch)), Vector(Vector(72, 74, 72, 76), Vector(48, 50, 48, 52)))
  }

  test("da capo and tempo in a repeated measure do not break the song") {
    val m1 = measure(1, note("C", 4, 8), fourFour)
    val m2 = measure(2, note("D", 4, 8) + """<direction><sound dacapo="yes"/></direction>""")
    assertEquals(parse(score(m1 + m2)).tracks.head.notes.map(_.pitch), Vector(60, 62, 60, 62))
  }

  test("refused: timewise scores, other documents, scores without notes or divisions") {
    assertEquals(MusicXml.parse("<score-timewise/>".getBytes).left.toOption, Some("Timewise MusicXML is not supported"))
    assert(MusicXml.parse("<html/>".getBytes).isLeft)
    assert(MusicXml.parse("not xml".getBytes).isLeft)
    assertEquals(MusicXml.parse(score(measure(1, "<note><rest/><duration>2</duration></note>", fourFour)).getBytes).left.toOption, Some("The file has no notes"))
    assert(MusicXml.parse(score(measure(1, note("C", 4, 2))).getBytes).isLeft)
  }

  test("the note limit applies") {
    val body = (1 to MidiFile.MaxNotes + 1).map(_ => note("C", 4, 1)).mkString
    assert(MusicXml.parse(score(measure(1, body, fourFour)).getBytes).left.exists(_.startsWith("Too many notes")))
  }

  test("a MusicXML song is read the way the practice page needs: sorted notes, valid track indexes") {
    val song = parse(score(measure(1, note("E", 4, 2) + "<backup><duration>2</duration></backup>" + note("C", 4, 2), fourFour)))
    assertEquals(song.tracks.head.notes.map(_.start), Vector(0, 0))
    assert(song.tracks.forall(t => t.notes.forall(_.track == t.index)))
  }

  test("an implicit pickup measure with a leading rest and a backup keeps its eighths as separate wait-mode steps") {
    val rest = "<note><rest/><duration>1</duration><voice>1</voice><staff>1</staff></note>"
    def eighth(step: String, alter: Int) =
      s"<note><pitch><step>$step</step><alter>$alter</alter><octave>4</octave></pitch><duration>1</duration><voice>1</voice><staff>1</staff></note>"
    val leftRest = "<backup><duration>4</duration></backup><note><rest/><duration>4</duration><voice>5</voice><staff>2</staff></note>"
    val pickup = measure(0, rest + eighth("A", 0) + eighth("G", 1) + eighth("F", 0) + leftRest,
      "<attributes><divisions>2</divisions><time><beats>4</beats><beat-type>4</beat-type></time><staves>2</staves></attributes>", " implicit=\"yes\"")
    val first = measure(1, note("E", 4, 4) + leftRest)
    val song = parse(score(pickup + first))
    val notes = song.tracks.head.notes
    assertEquals(notes.map(n => (n.pitch, n.start)), Vector((69, 5), (68, 6), (65, 7), (64, 8)))
    val chords = Practice.chords(notes, song.ppq)
    assertEquals(chords.map(_.pitches), Vector(Set(69), Set(68), Set(65), Set(64)))
  }

  private def orn(inner: String): String = s"<notations><ornaments>$inner</ornaments></notations>"
  private def keyed(fifths: Int): String = s"<attributes><divisions>2</divisions><key><fifths>$fifths</fifths></key><time><beats>4</beats><beat-type>4</beat-type></time></attributes>"
  private def spans(song: Song): Vector[(Int, Int, Int)] = song.tracks.head.notes.map(n => (n.pitch, n.start, n.end))

  test("a trill alternates the note and the one above in thirty-seconds, from the note to the note, over its whole length") {
    val song = parse(score(measure(1, note("C", 5, 4, orn("<trill-mark/>")), fourFour)))
    val notes = song.tracks.head.notes
    assertEquals(notes.map(_.pitch), Vector.tabulate(15)(i => if (i % 2 == 0) 72 else 74))
    assertEquals((notes.head.start, notes.last.end), (0, 384))
    assert(notes.zip(notes.tail).forall((a, b) => a.end == b.start))
    assertEquals(notes.map(_.ornament), false +: Vector.fill(14)(true))
    assertEquals(notes.head.written, Some((0, 384)))
    assert(song.hasOrnaments)
  }

  test("a trill goes to the step above in the key, or by its accidental mark") {
    val inKey = parse(score(measure(1, note("E", 4, 4, orn("<trill-mark/>")), keyed(1))))
    assertEquals(inKey.tracks.head.notes.map(_.pitch).take(2), Vector(64, 66)) // F sharp in G major
    val marked = parse(score(measure(1, note("E", 4, 4, orn("""<trill-mark/><accidental-mark placement="above">flat</accidental-mark>""")), fourFour)))
    assertEquals(marked.tracks.head.notes.map(_.pitch).take(2), Vector(64, 64 + 1 - 1)) // F flat is E
    val natural = parse(score(measure(1, note("F", 4, 4, orn("""<trill-mark/><accidental-mark>sharp</accidental-mark>""")), fourFour)))
    assertEquals(natural.tracks.head.notes.map(_.pitch).take(2), Vector(65, 68)) // G sharp
  }

  test("a trill that the score spells out in hidden notes is left alone") {
    def hidden(step: String) = s"""<note print-object="no"><pitch><step>$step</step><octave>5</octave></pitch><duration>1</duration></note>"""
    val body = note("C", 5, 2, orn("<trill-mark/>")) + "<backup><duration>2</duration></backup>" + hidden("C") + hidden("D")
    val song = parse(score(measure(1, body, fourFour)))
    assertEquals(song.tracks.head.notes.size, 3)
    assert(!song.hasOrnaments)
  }

  test("a wavy line starting on a note trills it") {
    val song = parse(score(measure(1, note("C", 4, 4, orn("""<wavy-line type="start"/>""")), fourFour)))
    assert(song.tracks.head.notes.size > 3)
    val stop = parse(score(measure(1, note("C", 4, 4, orn("""<wavy-line type="stop"/>""")), fourFour)))
    assertEquals(stop.tracks.head.notes.size, 1)
  }

  test("a tied trill covers the whole tied length") {
    val m1 = measure(1, note("C", 5, 8, orn("<trill-mark/>") + """<tie type="start"/>"""), fourFour)
    val m2 = measure(2, note("C", 5, 4, """<tie type="stop"/>"""))
    val notes = parse(score(m1 + m2)).tracks.head.notes
    assertEquals(notes.map(_.end).max, 12 * 96)
    assertEquals(notes.size, 31) // capped
    assertEquals((notes.head.pitch, notes.last.pitch), (72, 72))
  }

  test("a mordent is the note, the one below and the note; an inverted mordent has the one above") {
    val mordent = parse(score(measure(1, note("C", 4, 2, orn("<mordent/>")), fourFour)))
    assertEquals(spans(mordent), Vector((60, 0, 16), (59, 16, 32), (60, 32, 192)).sortBy(x => (x._2, x._1)))
    val inverted = parse(score(measure(1, note("C", 4, 2, orn("<inverted-mordent/>")), fourFour)))
    assertEquals(spans(inverted), Vector((60, 0, 16), (62, 16, 32), (60, 32, 192)))
    assertEquals(inverted.tracks.head.notes.map(_.ornament), Vector(false, true, true))
  }

  test("a turn is four even notes at the start, an inverted turn starts below") {
    val turn = parse(score(measure(1, note("C", 4, 2, orn("<turn/>")), fourFour)))
    assertEquals(spans(turn), Vector((62, 0, 24), (60, 24, 48), (59, 48, 72), (60, 72, 192)))
    val inverted = parse(score(measure(1, note("C", 4, 2, orn("<inverted-turn/>")), fourFour)))
    assertEquals(inverted.tracks.head.notes.map(_.pitch), Vector(59, 60, 62, 60))
    val delayed = parse(score(measure(1, note("C", 4, 2, orn("<delayed-turn/>")), fourFour)))
    assertEquals(delayed.tracks.head.notes.map(_.pitch), Vector(62, 60, 59, 60))
  }

  private val arpeggio = "<notations><arpeggiate/></notations>"
  private val rolled = note("C", 4, 4, arpeggio) + note("E", 4, 4, "<chord/>" + arpeggio) + note("G", 4, 4, "<chord/>" + arpeggio)

  test("a rolled chord starts its notes a thirty-second apart, bottom to top, and keeps their ends") {
    val song = parse(score(measure(1, rolled, fourFour)))
    assertEquals(spans(song), Vector((60, 0, 384), (64, 24, 384), (67, 48, 384)))
    assert(song.tracks.head.notes.forall(!_.ornament))
    assert(song.hasOrnaments)
  }

  test("a chord rolled down starts at the top") {
    val down = """<notations><arpeggiate direction="down"/></notations>"""
    val body = note("C", 4, 4, down) + note("E", 4, 4, "<chord/>" + down)
    assertEquals(spans(parse(score(measure(1, body, fourFour)))), Vector((64, 0, 384), (60, 24, 384)).sortBy(x => (x._2, x._1)))
  }

  test("a rolled chord is one wait-mode step") {
    val song = parse(score(measure(1, rolled + note("A", 4, 4), fourFour)))
    val chords = Practice.chords(song.tracks.head.notes, song.ppq)
    assertEquals(chords.map(c => (c.tick, c.pitches)), Vector((0, Set(60, 64, 67)), (384, Set(69))))
  }

  private def steps(song: Song): Vector[(Int, Set[Int])] = Practice.chords(song.tracks.head.notes, song.ppq).map(c => (c.tick, c.pitches))

  test("ornament notes: required are steps, shown only are not and are dimmed, hidden are gone") {
    val song = parse(score(measure(1, note("C", 5, 4, orn("<trill-mark/>")) + note("D", 5, 4), fourFour)))
    val required = song.withExtras(ExtraNotes.Required, ExtraNotes.Required)
    val shown = song.withExtras(ExtraNotes.Required, ExtraNotes.ShownOnly)
    val hidden = song.withExtras(ExtraNotes.Required, ExtraNotes.Hidden)
    assertEquals(steps(shown), Vector((0, Set(72)), (384, Set(74))))
    assert(shown.tracks.head.notes.filter(_.ornament).forall(_.optional))
    assert(shown.tracks.head.notes.exists(n => !n.ornament && !n.optional))
    assertEquals(steps(required).size, song.tracks.head.notes.size)
    assert(steps(required).size > 2)
    assert(required.tracks.head.notes.forall(!_.optional))
    assertEquals(steps(hidden), Vector((0, Set(72)), (384, Set(74))))
    assertEquals(hidden.tracks.head.notes.size, 2)
  }

  test("grace notes: required are steps, shown only fall but are not asked for, hidden are gone") {
    val song = parse(score(lead + measure(2, grace("D", 4) + note("E", 4, 4))))
    val required = song.withExtras(ExtraNotes.Required, ExtraNotes.ShownOnly)
    val shown = song.withExtras(ExtraNotes.ShownOnly, ExtraNotes.ShownOnly)
    val hidden = song.withExtras(ExtraNotes.Hidden, ExtraNotes.ShownOnly)
    assertEquals(steps(required).map(_._2), Vector(Set(60), Set(62), Set(64)))
    assertEquals(steps(shown).map(_._2), Vector(Set(60), Set(64)))
    assertEquals(shown.tracks.head.notes.count(_.grace), 1)
    assert(shown.tracks.head.notes.filter(_.grace).forall(_.optional))
    assertEquals(steps(hidden).map(_._2), Vector(Set(60), Set(64)))
    assertEquals(hidden.tracks.head.notes.count(_.grace), 0)
  }

  test("without ornaments the song is the written notes, with chord notes starting together") {
    val trilled = parse(score(measure(1, note("C", 5, 4, orn("<trill-mark/>")) + note("D", 5, 2, orn("<turn/>")), fourFour)))
    assertEquals(spans(trilled.withoutOrnaments), Vector((72, 0, 384), (74, 384, 576)))
    assert(!trilled.withoutOrnaments.hasOrnaments)
    val chord = parse(score(measure(1, rolled, fourFour)))
    assertEquals(spans(chord.withoutOrnaments), Vector((60, 0, 384), (64, 0, 384), (67, 0, 384)))
  }

  test("ornaments in a repeated section are played each time, and a pickup shifts them with the notes") {
    val m1 = measure(1, note("C", 4, 8), fourFour + """<barline location="left"><repeat direction="forward"/></barline>""")
    val m2 = measure(2, note("C", 5, 8, orn("<mordent/>")) + """<barline location="right"><repeat direction="backward"/></barline>""")
    val song = parse(score(m1 + m2))
    assertEquals(song.tracks.head.notes.count(_.ornament), 4)
    assertEquals(song.tracks.head.notes.count(_.written.isDefined), 2)
    val pickup = parse(score(measure(0, note("A", 4, 2), fourFour, " implicit=\"yes\"") + measure(1, note("C", 5, 4, orn("<mordent/>")))))
    val real = pickup.tracks.head.notes.find(_.written.isDefined).get
    assertEquals((real.start, real.end, real.written), (768, 784, Some((768, 1152))))
  }

  test("a note shorter than a sixteenth is left plain") {
    val short = parse(score(measure(1, "<note><pitch><step>C</step><octave>5</octave></pitch><duration>1</duration><notations><ornaments><trill-mark/></ornaments></notations></note>" + note("D", 5, 7), keyed(0).replace("<divisions>2", "<divisions>16"))))
    assertEquals(short.tracks.head.notes.size, 2)
  }
}
