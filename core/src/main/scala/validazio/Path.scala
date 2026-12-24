package validazio

enum PathSegment {
  case Field(name: String)
  case Index(index: Int)
  case Key[K](key: K)
}

case class Path(segments: Vector[PathSegment]) {
  import PathSegment.*

  def addField(name: String): Path = copy(segments = segments :+ Field(name))
  def addIndex(index: Int): Path   = copy(segments = segments :+ Index(index))
  def addKey[K](key: K): Path      = copy(segments = segments :+ Key(key))

  def prettify(delimiter: String = "."): String = {
    def quote(value: String): String = {
      val escaped = value.replace("\\", "\\\\").replace("\"", "\\\"")
      s"\"$escaped\""
    }

    def needsQuotes(name: String): Boolean =
      name.isEmpty || (delimiter.nonEmpty && name.contains(delimiter)) ||
        name.exists(c => c == '[' || c == ']' || c == '"' || c == '\\')

    val result = new StringBuilder
    segments.foreach {
      case Field(name) =>
        if (result.nonEmpty) result.append(delimiter)
        result.append(if (needsQuotes(name)) quote(name) else name)
      case Index(index)     => result.append(s"[$index]")
      case Key(key: String) => result.append(s"[${quote(key)}]")
      case Key(key)         => result.append(s"[$key]")
    }
    result.result()
  }
}

object Path {
  val empty: Path = Path(Vector.empty)
}
