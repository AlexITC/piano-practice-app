package sightreading.frontend.input

import scala.scalajs.js

import org.scalajs.dom

/**
 * The few Web MIDI types we use. scalajs-dom 2.8.1 has none, so this is a minimal private facade
 * (https://www.w3.org/TR/webmidi/). Assign `onmidimessage` / `onstatechange` through [[WebMidi.onMessage]] / [[WebMidi.onStateChange]].
 */
private[input] object WebMidi {

  @js.native
  trait MIDIInputPort extends js.Object {
    val id: String = js.native
    val name: String = js.native // may be null
    val state: String = js.native // "connected" | "disconnected"
  }

  @js.native
  trait MIDIOutputPort extends js.Object {
    val id: String = js.native
    val name: String = js.native // may be null
    val state: String = js.native // "connected" | "disconnected"
    def send(data: js.Array[Int]): Unit = js.native
  }

  @js.native
  trait MIDIMessageEvent extends dom.Event {
    val data: js.typedarray.Uint8Array = js.native
  }

  @js.native
  trait MIDIAccess extends js.Object {
    /** A Map-like of id -> MIDIInputPort; read it through [[WebMidi.inputs]]. */
    val inputs: js.Dynamic = js.native

    /** A Map-like of id -> MIDIOutputPort; read it through [[WebMidi.outputs]]. */
    val outputs: js.Dynamic = js.native
  }

  def isSupported: Boolean =
    js.typeOf(dom.window.navigator.asInstanceOf[js.Dynamic].requestMIDIAccess) == "function"

  /** `navigator.requestMIDIAccess`, or None where the browser has no Web MIDI. A synchronous throw is a failed promise. */
  def request(): Option[js.Promise[MIDIAccess]] =
    if (!isSupported) None
    else
      Some(
        try dom.window.navigator.asInstanceOf[js.Dynamic].requestMIDIAccess().asInstanceOf[js.Promise[MIDIAccess]]
        catch { case e: Throwable => js.Promise.reject(e) }
      )

  /** The currently connected input ports. */
  def inputs(access: MIDIAccess): List[MIDIInputPort] =
    js.Dynamic.global.Array
      .from(access.inputs.values())
      .asInstanceOf[js.Array[MIDIInputPort]]
      .toList
      .filter(_.state == "connected")

  /** The currently connected output ports. */
  def outputs(access: MIDIAccess): List[MIDIOutputPort] =
    js.Dynamic.global.Array
      .from(access.outputs.values())
      .asInstanceOf[js.Array[MIDIOutputPort]]
      .toList
      .filter(_.state == "connected")

  def onMessage(port: MIDIInputPort, handler: Option[MIDIMessageEvent => Unit]): Unit =
    port.asInstanceOf[js.Dynamic].onmidimessage = handler match {
      case Some(h) => h: js.Function1[MIDIMessageEvent, Unit]
      case None    => null
    }

  def onStateChange(access: MIDIAccess, handler: Option[() => Unit]): Unit =
    access.asInstanceOf[js.Dynamic].onstatechange = handler match {
      case Some(h) => (() => h()): js.Function0[Unit]
      case None    => null
    }
}
