package validazio

final class FieldBuilder[In] {

  /** Validates the selected field under `name`. Only the validator passed to `field` uses the field path. Rules chained
    * afterwards use the parent path.
    *
    * For `User(Some(15))` at the root, the default descriptor reports `age` or `value` respectively:
    * {{{
    * case class User(age: Option[Int])
    * val user = Validator.forType[User]
    * user.field("age", _.age) { required[Int] >> min(18) } // age
    * user.field("age", _.age)(required[Int]) >> min(18)   // value
    * }}}
    * With `None`, both report `age` because `required` runs inside `field`.
    */
  def field[A, B](name: String, get: In => A)(validator: Validator[A, B]): Validator[In, B] = {
    validator.label(name).contramap(get)
  }
}
