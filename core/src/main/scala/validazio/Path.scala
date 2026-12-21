package validazio

case class Path(labels: Vector[Label]) {
  def addLabel(label: Label): Path = copy(labels = labels :+ label)

  def prettify(delimiter: String = "."): String = labels.map(_.label).mkString(delimiter)
}

object Path {
  val empty: Path = Path(Vector.empty)
}
