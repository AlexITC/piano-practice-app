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

  test("grace notes, cue notes and unpitched notes are not played") {
    val body = "<note><grace/><pitch><step>D</step><octave>4</octave></pitch></note>" + note("C", 4, 2, "<cue/>") +
      "<note><unpitched><display-step>E</display-step><display-octave>4</display-octave></unpitched><duration>2</duration></note>" + note("E", 4, 2)
    assertEquals(parse(score(measure(1, body, fourFour))).tracks.head.notes.map(_.pitch), Vector(64))
  }

  test("tempo comes from a sound element, else from the metronome mark, else 120") {
    val sound = """<direction><sound tempo="90"/></direction>"""
    assertEquals(parse(score(measure(1, sound + note("C", 4, 2), fourFour))).bpm, 90)
    val metronome = """<direction><direction-type><metronome><beat-unit>half</beat-unit><per-minute>50</per-minute></metronome></direction-type></direction>"""
    assertEquals(parse(score(measure(1, metronome + note("C", 4, 2), fourFour))).bpm, 100)
    assertEquals(parse(score(measure(1, note("C", 4, 2), fourFour))).bpm, 120)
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
}
