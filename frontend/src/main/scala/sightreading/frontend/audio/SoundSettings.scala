package sightreading.frontend.audio

import sightreading.frontend.storage.Storage
import sightreading.shared.StoredSettings

/** The mute setting, kept in browser storage through `Storage` (which tolerates blocked storage). */
object SoundSettings {

  def loadMuted(): Boolean = StoredSettings.parseMuted(Storage.read(StoredSettings.MutedKey))

  def saveMuted(value: Boolean): Unit = Storage.write(StoredSettings.MutedKey, StoredSettings.encodeMuted(value))

  def loadPianoSamples(): Boolean = StoredSettings.parsePianoSamples(Storage.read(StoredSettings.PianoSamplesKey))

  def savePianoSamples(value: Boolean): Unit = Storage.write(StoredSettings.PianoSamplesKey, StoredSettings.encodePianoSamples(value))
}
