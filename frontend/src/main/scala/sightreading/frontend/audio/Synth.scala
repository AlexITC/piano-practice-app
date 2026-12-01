package sightreading.frontend.audio

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js

import sightreading.shared.{InputMode, Pitch, SampleMap, SoundPolicy, Velocity}

/**
 * A small Web Audio piano: one voice per held pitch behind a master gain. A voice plays a recorded piano note
 * ([[SampleLoader]]), sped up or slowed down to the key; until the recordings are loaded, or if they cannot be, it is
 * a plain oscillator. Nothing is created until [[start]] is called from a user gesture, so browsers don't block
 * audio. Muting is [[setMuted]].
 */
final class Synth {

  private val Peak = 0.25
  private val AttackS = 0.005
  private val ReleaseS = 0.15
  private val SampleReleaseS = 0.35
  private val SamplePeak = 0.5
  private val MuteS = 0.01

  private final case class Voice(stopAt: Double => Unit, gain: dom.GainNode, releaseS: Double)

  private var ctx: Option[dom.AudioContext] = None
  private var master: Option[dom.GainNode] = None
  private var voices: Map[Int, Voice] = Map.empty
  private var buffers: Map[Int, dom.AudioBuffer] = Map.empty
  // While the pedal is down a released key keeps sounding; its release waits here for the pedal.
  private var useSamples = true
  private var loadStarted = false
  private var pedalDown = false
  private var held: Set[Int] = Set.empty
  private var muted = false

  // The single source of truth for "is sound available": follows the real context state, including
  // browser or OS suspensions, so the UI never has to guess.
  private val runningVar = Var(false)
  val isRunning: Signal[Boolean] = runningVar.signal
  def running: Boolean = runningVar.now()

  /** True when the browser has Web Audio at all. */
  val isAvailable: Boolean = js.typeOf(js.Dynamic.global.AudioContext) != "undefined"

  /** Create or resume the audio context. Call from a click or key press. */
  def start(): Unit = if (isAvailable) {
    val c = ctx.getOrElse {
      val created = new dom.AudioContext() // the default latencyHint is "interactive"
      val m = created.createGain()
      m.gain.value = if (muted) 0.0 else 1.0
      m.connect(created.destination)
      created.addEventListener("statechange", (_: dom.Event) => runningVar.set(created.state == "running"))
      ctx = Some(created)
      master = Some(m)
      created
    }
    if (c.state != "running") c.resume()
    runningVar.set(c.state == "running")
    loadSamples()
  }

  /** Recorded piano notes (the default) or the plain oscillator, for telling a sound problem from the rest. */
  def setPianoSamples(on: Boolean): Unit = {
    useSamples = on
    allOff()
    loadSamples()
  }

  // The recordings are fetched only once they are wanted, and once.
  private def loadSamples(): Unit =
    for (c <- ctx if useSamples && !loadStarted) {
      loadStarted = true
      SampleLoader.load(c)((root, buffer) => buffers += root -> buffer)
    }

  def setMuted(value: Boolean): Unit = {
    muted = value
    if (value) allOff()
    for (c <- ctx; m <- master) m.gain.setTargetAtTime(if (value) 0.0 else 1.0, c.currentTime, MuteS)
  }

  def noteOn(pitch: Int, source: InputMode, velocity: Int = Velocity.Default): Unit = {
    // A virtual note is a user gesture: create or resume the context so this very note can sound.
    if (source == InputMode.Virtual) start()
    play(pitch, source, velocity)
  }

  private def play(pitch: Int, source: InputMode, velocity: Int): Unit =
    for (c <- ctx if SoundPolicy.shouldSound(source, runningVar.now(), muted); m <- master) {
      voices.get(pitch).foreach(stop(c, _))
      held += pitch
      val g = c.createGain()
      val voice = buffers.get(SampleMap.rootFor(pitch)).filter(_ => useSamples) match {
        case Some(buffer) =>
          val src = c.createBufferSource()
          src.buffer = buffer
          src.playbackRate.value = SampleMap.rate(pitch, SampleMap.rootFor(pitch))
          val tone = c.createBiquadFilter()
          tone.`type` = "lowpass"
          tone.frequency.value = Velocity.cutoffHz(velocity)
          g.gain.setValueAtTime(SamplePeak * Velocity.gain(velocity), c.currentTime)
          src.connect(tone)
          tone.connect(g)
          src.start()
          Voice(t => src.stop(t), g, SampleReleaseS)
        case None =>
          val osc = c.createOscillator()
          osc.`type` = "triangle"
          osc.frequency.value = Pitch.frequency(pitch)
          g.gain.setValueAtTime(0.0, c.currentTime)
          g.gain.linearRampToValueAtTime(Peak * Velocity.gain(velocity), c.currentTime + AttackS)
          osc.connect(g)
          osc.start()
          Voice(t => osc.stop(t), g, ReleaseS)
      }
      g.connect(m)
      voices += pitch -> voice
    }

  def noteOff(pitch: Int): Unit = {
    held -= pitch
    if (!pedalDown) release(pitch)
  }

  /** The pedal holds released keys sounding until it comes up. */
  def setSustain(down: Boolean): Unit = {
    pedalDown = down
    if (!down) voices.keys.filterNot(held).toList.foreach(release)
  }

  def allOff(): Unit = {
    held = Set.empty
    voices.keys.toList.foreach(release)
  }

  private def release(pitch: Int): Unit =
    for (c <- ctx; v <- voices.get(pitch)) {
      voices -= pitch
      stop(c, v)
    }

  private def stop(c: dom.AudioContext, v: Voice): Unit = {
    val now = c.currentTime
    v.gain.gain.cancelScheduledValues(now)
    v.gain.gain.setTargetAtTime(0.0, now, v.releaseS / 4)
    v.stopAt(now + v.releaseS)
  }
}
