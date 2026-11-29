package sightreading.shared

enum MidiStatus {
  case Idle // not asked yet
  case Requesting // waiting for the browser's permission prompt
  case Unsupported
  case Denied
  case Failed(reason: String)
  case NoDevices
  case Ready
}

final case class MidiDevice(id: String, name: String)

/** Wording and visibility rules for the MIDI controls, kept free of the DOM so they can be tested. */
object MidiText {

  def message(
      status: MidiStatus,
      devices: List[MidiDevice],
      selected: Option[String],
      keyboardFallback: Boolean = true,
      firefox: Boolean = false
  ): String = {
    val fallback = if (keyboardFallback) " The on-screen keyboard still works." else ""
    status match {
      case MidiStatus.Idle | MidiStatus.Requesting if firefox =>
        "Waiting for permission. Firefox asks you to add a small MIDI add-on, and only while your piano is plugged in and switched on. Do that, then press Try again."
      case MidiStatus.Idle | MidiStatus.Requesting =>
        "Waiting for permission. If your browser asks, choose Allow."
      case MidiStatus.NoDevices => "No MIDI device found. Plug in and switch on your piano; it connects automatically."
      case MidiStatus.Ready =>
        selected.flatMap(id => devices.find(_.id == id)) match {
          case Some(d) => s"Connected: ${d.name}"
          case None    => "Choose a device to play with."
        }
      case MidiStatus.Denied =>
        s"MIDI access was denied. Plug in and switch on your piano, then try again (Firefox refuses while no device is present). If you blocked it earlier, allow it in the browser's site settings.$fallback"
      case MidiStatus.Failed(_) => s"Couldn't start MIDI.$fallback"
      case MidiStatus.Unsupported =>
        s"Web MIDI isn't supported in this browser. Use Chrome, Edge or Firefox.$fallback"
    }
  }

  /** The picker is only useful when there is something to choose between. */
  def showPicker(devices: List[MidiDevice]): Boolean = devices.size > 1

  /**
   * A new request can only help after a denial or a failure; an unsupported browser stays unsupported. Firefox
   * keeps waiting when its add-on prompt was missed or dismissed, so it can ask again while waiting too.
   */
  def showRetry(status: MidiStatus, firefox: Boolean = false): Boolean =
    status match {
      case MidiStatus.Denied | MidiStatus.Failed(_)         => true
      case MidiStatus.Idle | MidiStatus.Requesting => firefox
      case _                                                => false
    }

  def isFirefox(userAgent: String): Boolean = userAgent.contains("Firefox/")
}
