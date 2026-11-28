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

  def message(status: MidiStatus, devices: List[MidiDevice], selected: Option[String]): String =
    status match {
      case MidiStatus.Idle | MidiStatus.Requesting =>
        "Waiting for permission. If your browser asks, choose Allow."
      case MidiStatus.NoDevices => "No MIDI device found. Plug in and switch on your piano; it connects automatically."
      case MidiStatus.Ready =>
        selected.flatMap(id => devices.find(_.id == id)) match {
          case Some(d) => s"Connected: ${d.name}"
          case None    => "Choose a device to play with."
        }
      case MidiStatus.Denied =>
        "MIDI access was denied. Allow it in the browser's site settings. The on-screen keyboard still works."
      case MidiStatus.Failed(_) => "Couldn't start MIDI. The on-screen keyboard still works."
      case MidiStatus.Unsupported =>
        "Web MIDI isn't supported in this browser. Use Chrome or Edge. The on-screen keyboard still works."
    }

  /** The picker is only useful when there is something to choose between. */
  def showPicker(devices: List[MidiDevice]): Boolean = devices.size > 1

  /** A new request can only help after a denial or a failure; an unsupported browser stays unsupported. */
  def showRetry(status: MidiStatus): Boolean =
    status match {
      case MidiStatus.Denied | MidiStatus.Failed(_) => true
      case _                                        => false
    }
}
