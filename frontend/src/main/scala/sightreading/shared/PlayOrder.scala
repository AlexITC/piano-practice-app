package sightreading.shared

/**
 * What a measure says about how the music goes on from it: repeat signs, numbered endings and jumps. A jump
 * names a segno or coda by its label.
 */
final case class MeasureMarks(
    forward: Boolean = false,
    backward: Option[Int] = None,
    endings: Set[Int] = Set.empty,
    segno: Option[String] = None,
    coda: Option[String] = None,
    toCoda: Option[String] = None,
    dalSegno: Option[String] = None,
    daCapo: Boolean = false,
    fine: Boolean = false
)

/**
 * The order the measures are played in once repeats, numbered endings, D.C., D.S., Fine and To Coda are followed.
 * After a jump back, repeats are not taken again and the first ending is played, which is the usual reading. A
 * jump to a label that does not exist is ignored. Pure.
 */
object PlayOrder {

  /** The most measures a score can unfold to, so a long chain of repeats cannot grow without end. */
  val MaxMeasures = 10_000
  val MaxRepeats = 16

  def of(marks: Vector[MeasureMarks]): Vector[Int] = {
    val out = Vector.newBuilder[Int]
    var played = 0
    var i = 0
    var loopStart = 0
    var pass = 1
    var jumped = false
    var taken = Map.empty[Int, Int] // how many times each repeat end has sent the music back
    var inEnding = false
    var returning = false // the music has just gone back to the start of a repeat
    var done = false
    def find(label: Option[String], mark: MeasureMarks => Option[String]): Option[Int] =
      label.flatMap(l => marks.indexWhere(m => mark(m).contains(l)) match { case -1 => None; case k => Some(k) })

    while (i < marks.size && !done && played < MaxMeasures) {
      val m = marks(i)
      if (inEnding && m.endings.isEmpty && !returning) pass = 1
      inEnding = m.endings.nonEmpty
      if (m.forward) { loopStart = i; if (!returning) pass = 1 }
      returning = false
      if (m.endings.nonEmpty && !m.endings(pass)) i += 1
      else {
        out += i
        played += 1
        val back = m.backward.filter(_ => !jumped)
        val again = back.map(times => math.min(times, MaxRepeats)).filter(times => taken.getOrElse(i, 0) + 1 < times)
        if (again.isDefined) {
          taken += i -> (taken.getOrElse(i, 0) + 1)
          pass = taken(i) + 1
          returning = true
          i = loopStart
        } else {
          if (back.isDefined) { taken -= i; pass = 1; loopStart = i + 1 }
          val jump =
            if (jumped) None
            else if (m.daCapo) Some(0)
            else find(m.dalSegno, _.segno)
          if (jumped && m.fine) done = true
          else if (jumped && find(m.toCoda, _.coda).isDefined) i = find(m.toCoda, _.coda).get
          else if (jump.isDefined) {
            jumped = true
            taken = Map.empty
            pass = 1
            i = jump.get
          } else i += 1
        }
      }
    }
    out.result()
  }
}
