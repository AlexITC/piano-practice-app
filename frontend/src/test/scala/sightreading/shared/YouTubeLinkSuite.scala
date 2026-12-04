package sightreading.shared

class YouTubeLinkSuite extends munit.FunSuite {

  private val id = "dQw4w9WgXcQ"

  test("the usual address forms give the id") {
    List(
      s"https://www.youtube.com/watch?v=$id",
      s"https://youtube.com/watch?v=$id&t=42s",
      s"https://www.youtube.com/watch?list=PL1&v=$id",
      s"https://m.youtube.com/watch?v=$id",
      s"https://youtu.be/$id",
      s"https://youtu.be/$id?si=abc",
      s"https://www.youtube.com/embed/$id",
      s"https://www.youtube.com/shorts/$id",
      s"https://www.youtube.com/live/$id?feature=share",
      s"  youtube.com/watch?v=$id  "
    ).foreach(u => assertEquals(YouTubeLink.videoId(u), Some(id), u))
  }

  test("anything else is not a video address") {
    List("", "hello", "https://example.com/watch?v=" + id, "https://www.youtube.com/", "https://www.youtube.com/watch?v=short").foreach(u =>
      assertEquals(YouTubeLink.videoId(u), None, u)
    )
  }
}
