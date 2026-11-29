package sightreading.frontend.audio

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import scala.scalajs.js

import sightreading.shared.{InputMode, Pitch, SoundPolicy}

/**
 * A tiny Web Audio synth: one oscillator per held pitch behind a master gain. Nothing is created until
 * [[start]] is called from a user gesture, so browsers don't block audio. Muting is [[setMuted]].
 */
final class Synth {

  private val Peak = 0.25
  private val AttackS = 0.005
  private val ReleaseS = 0.15
  private val MuteS = 0.01

  private final case class Voice(osc: dom.OscillatorNode, gain: dom.GainNode)

  private var ctx: Option[dom.AudioContext] = None
  private var master: Option[dom.GainNode] = None
  private var voices: Map[Int, Voice] = Map.empty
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
  }

  def setMuted(value: Boolean): Unit = {
    muted = value
    if (value) allOff()
    for (c <- ctx; m <- master) m.gain.setTargetAtTime(if (value) 0.0 else 1.0, c.currentTime, MuteS)
  }

  def noteOn(pitch: Int, source: InputMode): Unit = {
    // A virtual note is a user gesture: create or resume the context so this very note can sound.
    if (source == InputMode.Virtual) start()
    play(pitch, source)
  }

  private def play(pitch: Int, source: InputMode): Unit =
    for (c <- ctx if SoundPolicy.shouldSound(source, runningVar.now(), muted); m <- master) {
      voices.get(pitch).foreach(stop(c, _))
      val osc = c.createOscillator()
      osc.`type` = "triangle"
      osc.frequency.value = Pitch.frequency(pitch)
      val g = c.createGain()
      g.gain.setValueAtTime(0.0, c.currentTime)
      g.gain.linearRampToValueAtTime(Peak, c.currentTime + AttackS)
      osc.connect(g)
      g.connect(m)
      osc.start()
      voices += pitch -> Voice(osc, g)
    }

  def noteOff(pitch: Int): Unit =
    for (c <- ctx; v <- voices.get(pitch)) {
      voices -= pitch
      stop(c, v)
    }

  def allOff(): Unit = voices.keys.toList.foreach(noteOff)

  private def stop(c: dom.AudioContext, v: Voice): Unit = {
    val now = c.currentTime
    v.gain.gain.cancelScheduledValues(now)
    v.gain.gain.setTargetAtTime(0.0, now, ReleaseS / 4)
    v.osc.stop(now + ReleaseS)
  }
}
