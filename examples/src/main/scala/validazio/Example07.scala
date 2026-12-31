package validazio

import validazio.*
import zio.*
import zio.prelude.Validation

object Example07 extends ZIOAppDefault {
  private final case class InvalidInteger(value: String) extends ValidationFailure.Custom {
    override def description: String = s"Expected an integer, got '$value'"
  }

  given Validator[String, Int] =
    Validator.fromFunction { value =>
      Validation.fromOptionWith(InvalidInteger(value))(value.toIntOption)
    }

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = {
    val values = List("123", "-42", "abc", "", "2147483648")

    ZIO.foreachDiscard(values) { value =>
      validateZIOWithDefaultDescriptor(value).exit.flatMap(result => ZIO.log(s"input: '$value' -> $result"))
    }
  }
}
