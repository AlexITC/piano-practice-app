package sightreading.frontend.notation

import scala.scalajs.js

import org.scalajs.dom

import sightreading.shared.{Hand, Motion, Score, ScrollWindow, Spelling, Step}

/** How the notes still to be played are drawn. */
enum Highlight {
  case Normal, Wrong
}

/**
 * Draws the grand staff with VexFlow. One synchronous render per call (at most 20 notes, cheap). The notes live in
 * a clipped, scrolling group; the shift between steps is a CSS animation (`.slide` in index.html), and the final DOM
 * is always the natural state with no leftover transform.
 */
object ScoreView {

  private val Accent = "#1a73e8"
  private val Red = "#d93025"
  private val Black = "#000000"
  private val Grey = "#80868b"
  private val BandFill = "#1a73e8"
  private val ClipId = "score-clip"

  // The stave spans the whole drawing so its edges line up with the keyboard's. The grand staff keeps room on the
  // left for the brace.
  private val TotalWidth = 780.0
  private val EdgePad = 1.0
  private val BracePad = 16.0
  // Both hands: treble above bass. One hand: a single stave, with room for ledger lines above and below.
  private val GrandTrebleY = 10.0
  private val GrandBassY = 120.0
  private val GrandHeight = 240.0
  private val SingleY = 30.0
  private val SingleHeight = 170.0

  /**
   * Draw `past` (oldest first, drawn grey), then `window` (head = current step) into `container`; pitches in
   * `remaining` are highlighted. `steps` places the marker (see `ScrollWindow`). With `animate`, the step that
   * led to this drawing is shown as a short slide. Right hand draws only the treble stave, left hand only the bass
   * stave, both hands the grand staff.
   */
  def render(
      container: dom.Element,
      hand: Hand,
      past: Vector[Step],
      window: Vector[Step],
      steps: Int,
      remaining: List[Int],
      highlight: Highlight,
      animate: Boolean
  ): Unit = {
    val items = past ++ window.take(1 + ScrollWindow.futureVisible(steps))
    val pastCount = past.size
    val markerCol = ScrollWindow.markerColumn(steps)
    val showTreble = hand != Hand.Left
    val showBass = hand != Hand.Right
    val TotalHeight = if (hand == Hand.Both) GrandHeight else SingleHeight
    val TrebleY = if (hand == Hand.Both) GrandTrebleY else SingleY
    val BassY = if (hand == Hand.Both) GrandBassY else SingleY
    val StaveX = if (hand == Hand.Both) BracePad else EdgePad
    val StaveWidth = TotalWidth - StaveX - EdgePad
    while (container.firstChild != null) { val _ = container.removeChild(container.firstChild) }
    val div = dom.document.createElement("div").asInstanceOf[dom.HTMLDivElement]
    container.appendChild(div)

    val renderer = new VexFlow.Renderer(div, VexFlow.SvgBackend)
    renderer.resize(TotalWidth, TotalHeight)
    val ctx = renderer.getContext()
    // Fill the container exactly (grow or shrink): keep the viewBox, drop the fixed size. VexFlow also pins the
    // wrapper div to `width: 780px`, so override that too.
    div.setAttribute("style", "width:100%")
    Option(div.querySelector("svg")).foreach { svg =>
      svg.setAttribute("viewBox", s"0 0 ${TotalWidth.toInt} ${TotalHeight.toInt}")
      svg.setAttribute("style", "width:100%;height:auto;display:block")
    }

    val treble = new VexFlow.Stave(StaveX, TrebleY, StaveWidth).addClef("treble").addTimeSignature("4/4")
    val bass = new VexFlow.Stave(StaveX, BassY, StaveWidth).addClef("bass").addTimeSignature("4/4")
    if (showTreble) treble.setContext(ctx).draw()
    if (showBass) bass.setContext(ctx).draw()
    if (hand == Hand.Both) {
      new VexFlow.StaveConnector(treble, bass).setType(VexFlow.ConnectorBrace).setContext(ctx).draw()
      new VexFlow.StaveConnector(treble, bass).setType(VexFlow.ConnectorSingleLeft).setContext(ctx).draw()
    }

    val pendingNow = Score(window, remaining, 0, 0).pending
    val color = if (highlight == Highlight.Wrong) Red else Accent

    def tickable(pitch: Option[Int], clef: String, shade: String): VexFlow.Tickable =
      pitch match {
        case None => new VexFlow.GhostNote(js.Dynamic.literal(duration = "q"))
        case Some(p) =>
          val note = new VexFlow.StaveNote(js.Dynamic.literal(keys = js.Array(Spelling.key(p)), duration = "q", clef = clef))
          note.setStyle(js.Dynamic.literal(fillStyle = shade, strokeStyle = shade))
      }

    // Played notes grey, the pending note(s) of the current step accented, everything else black.
    def shade(i: Int, isPending: Boolean): String =
      if (i < pastCount) Grey else if (i == pastCount && isPending) color else Black

    // The hidden hand's stave is never drawn, so the formatter and voices only see the visible ones. Both staves get
    // one tickable per column (ghost notes fill the gaps), so the columns line up across them.
    def voice(notes: Vector[VexFlow.Tickable]): VexFlow.Voice =
      new VexFlow.Voice(js.Dynamic.literal(numBeats = items.size, beatValue = 4)).setStrict(false).addTickables(js.Array(notes*))

    val staves = List(
      Option.when(showTreble) {
        val ticks = items.zipWithIndex.map { case (s, i) => tickable(s.right, "treble", shade(i, pendingNow.right)) }
        (treble, voice(ticks), ticks)
      },
      Option.when(showBass) {
        val ticks = items.zipWithIndex.map { case (s, i) => tickable(s.left, "bass", shade(i, pendingNow.left)) }
        (bass, voice(ticks), ticks)
      }
    ).flatten

    val noteStart = treble.getNoteStartX()
    val noteEnd = treble.getNoteEndX()
    val slotNominal = (noteEnd - noteStart) / ScrollWindow.Columns
    val voices = js.Array(staves.map(_._2)*)
    val formatter = new VexFlow.Formatter()
    staves.foreach { case (_, v, _) => formatter.joinVoices(js.Array(v)) }
    formatter.format(voices, items.size * slotNominal)

    // Put every column at its nominal x, whatever the formatter chose: the notes then never drift or re-space when
    // the visible set changes. Both staves get the same absolute x, so the columns stay aligned.
    staves.foreach { case (stave, _, ticks) =>
      ticks.zipWithIndex.foreach { case (t, i) =>
        t.setStave(stave)
        val wanted = noteStart + (i - pastCount + markerCol + 0.5) * slotNominal
        val ctx = t.getTickContext()
        ctx.setX(ctx.getX() + (wanted - t.getAbsoluteX()))
      }
    }

    val svg = div.querySelector("svg")
    val childrenBefore = svg.childElementCount
    staves.foreach { case (stave, v, _) => v.draw(ctx, stave) }

    val slot = slotNominal
    val markerX = noteStart + (markerCol + 0.5) * slotNominal
    val correction = 0.0

    val svgNs = "http://www.w3.org/2000/svg"
    def svgEl(name: String): dom.Element = dom.document.createElementNS(svgNs, name)

    // Move what the voices drew into clip > shift > notes.
    val drawn = (childrenBefore until svg.childElementCount).map(i => svg.children(i)).toList
    val notes = svgEl("g")
    notes.setAttribute("class", "score-notes")
    drawn.foreach(n => notes.appendChild(n))
    val shift = svgEl("g")
    shift.setAttribute("transform", s"translate($correction,0)")
    shift.appendChild(notes)
    val clip = svgEl("g")
    clip.setAttribute("clip-path", s"url(#$ClipId)")
    clip.appendChild(shift)

    val defs = svgEl("defs")
    val clipPath = svgEl("clipPath")
    clipPath.setAttribute("id", ClipId)
    val clipRect = svgEl("rect")
    clipRect.setAttribute("x", noteStart.toString)
    clipRect.setAttribute("y", "0")
    clipRect.setAttribute("width", (noteEnd - noteStart).toString)
    clipRect.setAttribute("height", TotalHeight.toString)
    clipPath.appendChild(clipRect)
    defs.appendChild(clipPath)

    val band = svgEl("rect")
    band.setAttribute("class", "score-marker")
    band.setAttribute("x", (markerX - slotNominal / 2).toString)
    band.setAttribute("y", "0")
    band.setAttribute("width", slotNominal.toString)
    band.setAttribute("height", TotalHeight.toString)
    band.setAttribute("fill", BandFill)
    band.setAttribute("fill-opacity", "0.08")

    svg.appendChild(defs)
    svg.appendChild(band)
    svg.appendChild(clip)

    if (animate && steps > 0) {
      ScrollWindow.motion(steps - 1) match {
        case Motion.NotesShift =>
          notes.setAttribute("class", "score-notes slide")
          notes.setAttribute("style", s"--shift:${slot}px")
        case Motion.MarkerMoves =>
          band.setAttribute("class", "score-marker slide")
          band.setAttribute("style", s"--shift:${-slot}px")
      }
    }
  }
}
