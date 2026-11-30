package sightreading.shared

/** An element: its attributes, the elements inside it and its own text (the text pieces joined, trimmed). */
final case class XmlNode(name: String, attrs: Map[String, String], children: Vector[XmlNode], text: String) {

  def child(n: String): Option[XmlNode] = children.find(_.name == n)

  def all(n: String): Vector[XmlNode] = children.filter(_.name == n)

  def has(n: String): Boolean = children.exists(_.name == n)

  def textOf(n: String): Option[String] = child(n).map(_.text)
}

/**
 * A small XML reader for score files: elements, attributes, text, comments, CDATA and the five standard entities
 * plus character references. A DOCTYPE is skipped, and the entities it could define are not supported, so nothing
 * can expand. Depth and size are limited. Pure.
 */
object Xml {

  val MaxDepth = 64
  val MaxNodes = 1_000_000

  private final class Failure(msg: String) extends Exception(msg)

  def parse(source: String): Either[String, XmlNode] =
    try Right(new Reader(source.stripPrefix("﻿")).document())
    catch { case e: Failure => Left(e.getMessage) }

  private final class Reader(s: String) {
    private var i = 0
    private var nodes = 0

    private def fail(msg: String): Nothing = throw new Failure(msg)
    private def at(prefix: String): Boolean = s.startsWith(prefix, i)
    private def skipSpaces(): Unit = while (i < s.length && s(i).isWhitespace) i += 1

    /** Moves past `end`, which must come later in the text. */
    private def skipTo(end: String): Unit = {
      val j = s.indexOf(end, i)
      if (j < 0) fail("The XML ends unexpectedly")
      i = j + end.length
    }

    def document(): XmlNode = {
      var root = Option.empty[XmlNode]
      var more = true
      while (more) {
        skipSpaces()
        if (i >= s.length) more = false
        else if (at("<?")) skipTo("?>")
        else if (at("<!--")) skipTo("-->")
        else if (at("<!DOCTYPE")) doctype()
        else if (at("<") && root.isEmpty) root = Some(element(1))
        else fail("Not XML")
      }
      root.getOrElse(fail("Not XML"))
    }

    private def doctype(): Unit = {
      i += "<!DOCTYPE".length
      var depth = 0
      while (i < s.length && !(depth == 0 && s(i) == '>')) {
        if (s(i) == '[') depth += 1
        else if (s(i) == ']') depth -= 1
        i += 1
      }
      if (i >= s.length) fail("The XML ends unexpectedly")
      i += 1
    }

    private def name(): String = {
      val start = i
      while (i < s.length && (s(i).isLetterOrDigit || s(i) == '-' || s(i) == '_' || s(i) == ':' || s(i) == '.')) i += 1
      if (i == start) fail("Not XML")
      s.substring(start, i)
    }

    private def element(depth: Int): XmlNode = {
      if (depth > MaxDepth) fail("The XML is nested too deeply")
      nodes += 1
      if (nodes > MaxNodes) fail("The XML is too large")
      i += 1 // <
      val tag = name()
      var attrs = Map.empty[String, String]
      var open = true
      var selfClosed = false
      while (open) {
        skipSpaces()
        if (i >= s.length) fail("The XML ends unexpectedly")
        if (at("/>")) { i += 2; open = false; selfClosed = true }
        else if (s(i) == '>') { i += 1; open = false }
        else {
          val key = name()
          skipSpaces()
          if (i >= s.length || s(i) != '=') fail("Not XML")
          i += 1
          skipSpaces()
          if (i >= s.length || (s(i) != '"' && s(i) != '\'')) fail("Not XML")
          val quote = s(i)
          i += 1
          val end = s.indexOf(quote, i)
          if (end < 0) fail("The XML ends unexpectedly")
          attrs += key -> decode(s.substring(i, end))
          i = end + 1
        }
      }
      if (selfClosed) XmlNode(tag, attrs, Vector.empty, "")
      else {
        val children = Vector.newBuilder[XmlNode]
        val text = new StringBuilder
        var inside = true
        while (inside) {
          if (i >= s.length) fail("The XML ends unexpectedly")
          if (at("</")) {
            i += 2
            if (name() != tag) fail("Mismatched tags in the XML")
            skipSpaces()
            if (i >= s.length || s(i) != '>') fail("Not XML")
            i += 1
            inside = false
          } else if (at("<!--")) skipTo("-->")
          else if (at("<![CDATA[")) {
            val start = i + 9
            skipTo("]]>")
            text ++= s.substring(start, i - 3)
          } else if (at("<?")) skipTo("?>")
          else if (s(i) == '<') children += element(depth + 1)
          else {
            val end = s.indexOf('<', i) match { case -1 => s.length; case j => j }
            text ++= decode(s.substring(i, end))
            i = end
          }
        }
        XmlNode(tag, attrs, children.result(), text.toString.trim)
      }
    }

    private def decode(raw: String): String =
      if (raw.indexOf('&') < 0) raw
      else {
        val out = new StringBuilder
        var k = 0
        while (k < raw.length) {
          if (raw(k) != '&') { out += raw(k); k += 1 }
          else {
            val end = raw.indexOf(';', k)
            if (end < 0 || end - k > 10) fail("Unsupported entity in the XML")
            val body = raw.substring(k + 1, end)
            body match {
              case "lt"   => out += '<'
              case "gt"   => out += '>'
              case "amp"  => out += '&'
              case "quot" => out += '"'
              case "apos" => out += '\''
              case n if n.startsWith("#x") || n.startsWith("#X") =>
                out ++= codePoint(scala.util.Try(Integer.parseInt(n.drop(2), 16)).toOption)
              case n if n.startsWith("#") =>
                out ++= codePoint(scala.util.Try(Integer.parseInt(n.drop(1))).toOption)
              case _ => fail("Unsupported entity in the XML")
            }
            k = end + 1
          }
        }
        out.toString
      }

    private def codePoint(value: Option[Int]): String =
      value.filter(c => c > 0 && c <= 0x10ffff && !(c >= 0xd800 && c <= 0xdfff)).fold(fail("Bad character reference in the XML"))(c => new String(Character.toChars(c)))
  }
}
