package sightreading.shared

/** A pitch going down or up. */
enum PitchEvent {
  case On(pitch: Int)
  case Off(pitch: Int)
}

/**
 * Which pitches are held, keyed by source ("mouse" or a computer key code). Pure reducer: every
 * transition returns the new state and the events to emit.
 */
final case class PressedKeys(bySource: Map[String, Int] = Map.empty) {

  def pitches: Set[Int] = bySource.values.toSet

  /** A source goes down on a pitch. Auto-repeat is ignored; moving to another pitch releases the old one first. */
  def down(source: String, pitch: Int): (PressedKeys, List[PitchEvent]) =
    bySource.get(source) match {
      case Some(`pitch`) => (this, Nil)
      case Some(old)     => (PressedKeys(bySource.updated(source, pitch)), List(PitchEvent.Off(old), PitchEvent.On(pitch)))
      case None          => (PressedKeys(bySource.updated(source, pitch)), List(PitchEvent.On(pitch)))
    }

  /** A source goes up: releases the pitch it pressed, if any. */
  def up(source: String): (PressedKeys, List[PitchEvent]) =
    bySource.get(source) match {
      case Some(p) => (PressedKeys(bySource - source), List(PitchEvent.Off(p)))
      case None    => (this, Nil)
    }

  def releaseAll: (PressedKeys, List[PitchEvent]) =
    (PressedKeys(), bySource.values.toList.distinct.map(PitchEvent.Off(_)))
}
