package validazio

final class FieldBuilder[In] {
  def field[A, B](name: String, get: In => A)(validator: Validator[A, B]): Validator[In, B] = {
    validator.label(name).contraMap(get)
  }
}
