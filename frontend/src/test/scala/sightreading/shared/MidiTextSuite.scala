package sightreading.shared

class MidiTextSuite extends munit.FunSuite {

  private val a = MidiDevice("a", "Piano A")
  private val b = MidiDevice("b", "Piano B")
  private val c = MidiDevice("c", "Piano C")

  test("idle and requesting say we are waiting for permission") {
    assert(MidiText.message(MidiStatus.Idle, Nil, None).startsWith("Waiting for permission"))
    assert(MidiText.message(MidiStatus.Requesting, Nil, None).startsWith("Waiting for permission"))
  }

  test("no devices") {
    assert(MidiText.message(MidiStatus.NoDevices, Nil, None).startsWith("No MIDI device found"))
  }

  test("ready with a selected device names it, for 1, 2 and 3 devices") {
    assertEquals(MidiText.message(MidiStatus.Ready, List(a), Some("a")), "Connected: Piano A")
    assertEquals(MidiText.message(MidiStatus.Ready, List(a, b), Some("b")), "Connected: Piano B")
    assertEquals(MidiText.message(MidiStatus.Ready, List(a, b, c), Some("a")), "Connected: Piano A")
  }

  test("ready with nothing selected, or a selection no longer listed, asks to choose") {
    assertEquals(MidiText.message(MidiStatus.Ready, List(a, b), None), "Choose a device to play with.")
    assertEquals(MidiText.message(MidiStatus.Ready, List(a), Some("gone")), "Choose a device to play with.")
  }

  test("denied, failed and unsupported mention the on-screen keyboard") {
    val denied = MidiText.message(MidiStatus.Denied, Nil, None)
    assert(denied.contains("denied") && denied.contains("site settings") && denied.contains("on-screen keyboard"))
    assertEquals(
      MidiText.message(MidiStatus.Failed("AbortError"), Nil, None),
      "Couldn't start MIDI. The on-screen keyboard still works."
    )
    val unsupported = MidiText.message(MidiStatus.Unsupported, Nil, None)
    assert(unsupported.contains("isn't supported") && unsupported.contains("on-screen keyboard"))
  }

  test("no status leaves the old connect hint") {
    val all = List(
      MidiStatus.Idle, MidiStatus.Requesting, MidiStatus.Unsupported, MidiStatus.Denied,
      MidiStatus.Failed("x"), MidiStatus.NoDevices, MidiStatus.Ready
    )
    all.foreach(s => assert(!MidiText.message(s, Nil, None).contains("Connect")))
  }

  test("showPicker only for more than one device") {
    assert(!MidiText.showPicker(Nil))
    assert(!MidiText.showPicker(List(a)))
    assert(MidiText.showPicker(List(a, b)))
    assert(MidiText.showPicker(List(a, b, c)))
  }

  test("showRetry only for denied and failed") {
    assert(MidiText.showRetry(MidiStatus.Denied))
    assert(MidiText.showRetry(MidiStatus.Failed("x")))
    assert(!MidiText.showRetry(MidiStatus.Idle))
    assert(!MidiText.showRetry(MidiStatus.Requesting))
    assert(!MidiText.showRetry(MidiStatus.Unsupported))
    assert(!MidiText.showRetry(MidiStatus.NoDevices))
    assert(!MidiText.showRetry(MidiStatus.Ready))
  }
}
