package sightreading.shared

class SoundPolicySuite extends munit.FunSuite {

  test("virtual notes sound even while the context is suspended") {
    assert(SoundPolicy.shouldSound(InputMode.Virtual, running = false, muted = false))
  }

  test("MIDI notes are silent while suspended") {
    assert(!SoundPolicy.shouldSound(InputMode.Midi, running = false, muted = false))
  }

  test("both inputs sound once running") {
    assert(SoundPolicy.shouldSound(InputMode.Virtual, running = true, muted = false))
    assert(SoundPolicy.shouldSound(InputMode.Midi, running = true, muted = false))
  }

  test("muted silences both inputs, running or not") {
    for (src <- List(InputMode.Virtual, InputMode.Midi); running <- List(true, false)) {
      assert(!SoundPolicy.shouldSound(src, running, muted = true))
    }
  }

  test("hint shows only when available, not running and not muted") {
    assert(SoundPolicy.hintVisible(available = true, running = false, muted = false))
    assert(!SoundPolicy.hintVisible(available = true, running = true, muted = false))
    assert(!SoundPolicy.hintVisible(available = true, running = false, muted = true))
    assert(!SoundPolicy.hintVisible(available = false, running = false, muted = false))
  }
}
