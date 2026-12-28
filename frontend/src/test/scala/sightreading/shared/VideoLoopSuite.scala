package sightreading.shared

class VideoLoopSuite extends munit.FunSuite {

  private val D = 60.0

  test("clamp rounds to tenths, stays inside the video and keeps a minimum length") {
    assertEquals(VideoLoop.clamp(1.23, 4.58, D), VideoLoop(1.2, 4.6))
    assertEquals(VideoLoop.clamp(-5, 100, D), VideoLoop(0.0, D))
    assertEquals(VideoLoop.clamp(10, 10, D), VideoLoop(10.0, 10.5))
    assertEquals(VideoLoop.clamp(59.9, 70, D), VideoLoop(59.5, 60.0))
  }

  test("neighbour moves by its own length and stops at the edges") {
    assertEquals(VideoLoop.neighbour(VideoLoop(10, 20), 1, D), Some(VideoLoop(20, 30)))
    assertEquals(VideoLoop.neighbour(VideoLoop(10, 20), -1, D), Some(VideoLoop(0, 10)))
    assertEquals(VideoLoop.neighbour(VideoLoop(0, 10), -1, D), None)
    assertEquals(VideoLoop.neighbour(VideoLoop(50, 60), 1, D), None)
    assertEquals(VideoLoop.neighbour(VideoLoop(45, 55), 1, D), Some(VideoLoop(50, 60)))
  }

  test("half keeps the first half until it would be too short") {
    assertEquals(VideoLoop.half(VideoLoop(10, 20), D), Some(VideoLoop(10, 15)))
    assertEquals(VideoLoop.half(VideoLoop(10, 10.8), D), None)
  }

  test("doubled keeps the start, grows to the right and stops at the end") {
    assertEquals(VideoLoop.doubled(VideoLoop(10, 20), D), Some(VideoLoop(10, 30)))
    assertEquals(VideoLoop.doubled(VideoLoop(45, 55), D), Some(VideoLoop(45, 60)))
    assertEquals(VideoLoop.doubled(VideoLoop(45, 60), D), None)
    assertEquals(VideoLoop.doubled(VideoLoop(40, 60), D), None)
    assertEquals(VideoLoop.doubled(VideoLoop(0, 60), D), None)
  }

  test("times read as minutes, seconds and tenths") {
    assertEquals(VideoLoop.clock(65.3), "1:05.3")
    assertEquals(VideoLoop.describe(VideoLoop(65.3, 72.0)), "1:05.3 - 1:12.0 (6.7 s)")
  }

  test("typed times: seconds or minutes:seconds") {
    assertEquals(VideoLoop.parse("83.5"), Some(83.5))
    assertEquals(VideoLoop.parse(" 1:23.5 "), Some(83.5))
    assertEquals(VideoLoop.parse("2:05"), Some(125.0))
    assertEquals(VideoLoop.parse("1:75"), None)
    assertEquals(VideoLoop.parse("abc"), None)
    assertEquals(VideoLoop.parse(""), None)
  }
}
