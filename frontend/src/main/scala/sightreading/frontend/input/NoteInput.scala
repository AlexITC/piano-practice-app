package sightreading.frontend.input

import com.raquo.laminar.api.L.*

/** A note going down or up, from any source. MIDI note number, 60 = middle C. */
enum NoteEvent {
  case On(pitch: Int)
  case Off(pitch: Int)
}

/** Anything the learner can play on: the virtual keyboard now, Web MIDI next. */
trait NoteInput {
  def events: EventStream[NoteEvent]
}
