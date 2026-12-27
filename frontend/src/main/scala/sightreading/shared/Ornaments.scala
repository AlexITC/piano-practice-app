package sightreading.shared

/**
 * How a written ornament sounds: the notes it is played as. Pure, so it is unit-tested; [[MusicXml]] supplies the
 * pitches (the neighbours come from the key signature) and the length of the written note.
 */
object Ornaments {

  enum Kind {
    case Trill, Mordent, InvertedMordent, Turn, InvertedTurn
  }

  /** One sounding piece of an ornament; `real` is the one that stays the written note (and the wait-mode step). */
  final case class Slice(pitch: Int, start: Int, end: Int, real: Boolean)

  /** A note shorter than a sixteenth is left plain. */
  def minLength(ppq: Int): Int = ppq / 4

  /** The most pieces a trill is cut into, so a long held note stays a reasonable number of notes. */
  val MaxTrillNotes = 31

  /** How far apart the notes of a rolled chord start: a thirty-second. */
  def rollStep(ppq: Int): Int = ppq / 8

  /**
   * The pieces of `kind` on a note `main` from `start` to `end`, covering it exactly. A trill alternates main and upper
   * in thirty-seconds from main to main; a mordent is main, neighbour, main in a third of a sixteenth each and the
   * rest on main; a turn is four thirty-seconds (neighbour, main, other neighbour, main) with the rest on main. The
   * first piece on `main` is the real one. Nothing for a note too short.
   */
  def slices(kind: Kind, main: Int, upper: Int, lower: Int, start: Int, end: Int, ppq: Int): Vector[Slice] = {
    val length = end - start
    if (length < minLength(ppq)) Vector.empty
    else
      kind match {
        case Kind.Trill =>
          val fit = length / (ppq / 8)
          val n = math.max(3, math.min(if (fit % 2 == 0) fit - 1 else fit, MaxTrillNotes))
          Vector.tabulate(n)(i => Slice(if (i % 2 == 0) main else upper, start + length * i / n, start + length * (i + 1) / n, i == 0))
        case Kind.Mordent | Kind.InvertedMordent =>
          val t = math.min(ppq / 4, length / 2) / 3
          val other = if (kind == Kind.Mordent) lower else upper
          Vector(Slice(main, start, start + t, true), Slice(other, start + t, start + 2 * t, false), Slice(main, start + 2 * t, end, false))
        case Kind.Turn | Kind.InvertedTurn =>
          val t = math.min(ppq / 8, length / 8)
          val (first, second) = if (kind == Kind.Turn) (upper, lower) else (lower, upper)
          Vector(
            Slice(first, start, start + t, false),
            Slice(main, start + t, start + 2 * t, true),
            Slice(second, start + 2 * t, start + 3 * t, false),
            Slice(main, start + 3 * t, end, false)
          )
      }
  }
}
