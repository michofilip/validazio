package validazio

enum PathSegment {
  case Field(label: Label)
  case Index(index: Int)
  case Key[K](key: K)
}

case class Path(segments: Vector[PathSegment]) {
  import PathSegment.*

  def addLabel(label: Label): Path = copy(segments = segments :+ Field(label))
  def addIndex(index: Int): Path   = copy(segments = segments :+ Index(index))
  def addKey[K](key: K): Path      = copy(segments = segments :+ Key(key))

  def prettify(delimiter: String = "."): String = {
    val result = new StringBuilder
    segments.foreach {
      case Field(label) =>
        if (result.nonEmpty) result.append(delimiter)
        result.append(label.label)
      case Index(index) => result.append(s"[$index]")
      case Key(key: String) =>
        val escaped = key.replace("\\", "\\\\").replace("\"", "\\\"")
        result.append(s"[\"$escaped\"]")
      case Key(key) => result.append(s"[$key]")
    }
    result.result()
  }
}

object Path {
  val empty: Path = Path(Vector.empty)
}
