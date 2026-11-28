package sightreading.shared

/** When a note may sound and when the "enable sound" hint shows. Pure, so it is unit-tested. */
object SoundPolicy {

  /**
   * Muted never sounds. A virtual note is a user gesture and starts audio itself, so it sounds even before
   * the context is running. A MIDI note-on is not a gesture, so it sounds only once audio is running.
   */
  def shouldSound(source: InputMode, running: Boolean, muted: Boolean): Boolean =
    !muted && (source match {
      case InputMode.Virtual => true
      case InputMode.Midi    => running
    })

  /** The hint shows only while audio can be enabled, is not running, and the learner has not muted. */
  def hintVisible(available: Boolean, running: Boolean, muted: Boolean): Boolean =
    available && !running && !muted
}
