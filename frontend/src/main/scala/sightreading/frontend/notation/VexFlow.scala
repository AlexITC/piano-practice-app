package sightreading.frontend.notation

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal

import org.scalajs.dom

/**
 * Minimal typed facade over the VexFlow 5.x global (`VexFlow`, loaded by the `vexflow.js` script tag in index.html). Only what the
 * app uses; everything is `private[notation]`.
 */
private[notation] object VexFlow {

  /** `Renderer.Backends.SVG` */
  val SvgBackend: Int = 2

  /** `StaveConnector.type` values */
  val ConnectorSingleLeft: Int = 1
  val ConnectorBrace: Int = 3

  @js.native
  trait RenderContext extends js.Object

  @js.native
  @JSGlobal("VexFlow.Renderer")
  class Renderer(element: dom.HTMLDivElement, backend: Int) extends js.Object {
    def resize(width: Double, height: Double): Renderer = js.native
    def getContext(): RenderContext = js.native
  }

  @js.native
  @JSGlobal("VexFlow.Stave")
  class Stave(x: Double, y: Double, width: Double) extends js.Object {
    def addClef(clef: String): Stave = js.native
    def addTimeSignature(time: String): Stave = js.native
    def setContext(ctx: RenderContext): Stave = js.native
    def draw(): Stave = js.native
    def getNoteStartX(): Double = js.native
    def getNoteEndX(): Double = js.native
  }

  @js.native
  @JSGlobal("VexFlow.StaveConnector")
  class StaveConnector(top: Stave, bottom: Stave) extends js.Object {
    def setType(tpe: Int): StaveConnector = js.native
    def setContext(ctx: RenderContext): StaveConnector = js.native
    def draw(): StaveConnector = js.native
  }

  /** Common supertype of StaveNote and GhostNote. */
  @js.native
  trait Tickable extends js.Object {

    /** The note's x in the drawing; valid once the voice has been formatted and drawn. */
    def getAbsoluteX(): Double = js.native

    def setStave(stave: Stave): Tickable = js.native

    /** Shared by the tickables of one column; valid once formatted. */
    def getTickContext(): TickContext = js.native
  }

  @js.native
  trait TickContext extends js.Object {
    def getX(): Double = js.native
    def setX(x: Double): TickContext = js.native
  }

  @js.native
  @JSGlobal("VexFlow.StaveNote")
  class StaveNote(options: js.Object) extends Tickable {
    def setStyle(style: js.Object): StaveNote = js.native
  }

  @js.native
  @JSGlobal("VexFlow.GhostNote")
  class GhostNote(options: js.Object) extends Tickable

  @js.native
  @JSGlobal("VexFlow.Voice")
  class Voice(time: js.Object) extends js.Object {
    def setStrict(strict: Boolean): Voice = js.native
    def addTickables(tickables: js.Array[Tickable]): Voice = js.native
    def draw(ctx: RenderContext, stave: Stave): Unit = js.native
  }

  @js.native
  @JSGlobal("VexFlow.Formatter")
  class Formatter() extends js.Object {
    def joinVoices(voices: js.Array[Voice]): Formatter = js.native
    def format(voices: js.Array[Voice], width: Double): Formatter = js.native
  }
}
