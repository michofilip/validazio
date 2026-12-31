package validazio

import zio.prelude.PartialOrd

sealed trait ValidationFailure

object ValidationFailure {
  trait Custom extends ValidationFailure {
    def description: String
  }

  object Custom {
    private final case class Described(description: String) extends Custom

    def apply(description: String): Custom = Described(description)

    def unapply(failure: ValidationFailure): Option[String] =
      failure match {
        case custom: Custom => Some(custom.description)
        case _              => None
      }
  }

  case object Required                                               extends ValidationFailure
  case object IsTrue                                                 extends ValidationFailure
  case object IsFalse                                                extends ValidationFailure
  final case class Min[T: PartialOrd](min: T, inclusive: Boolean)    extends ValidationFailure
  final case class Max[T: PartialOrd](max: T, inclusive: Boolean)    extends ValidationFailure
  final case class MinSize(min: Int, inclusive: Boolean)             extends ValidationFailure
  final case class MaxSize(max: Int, inclusive: Boolean)             extends ValidationFailure
  final case class MinSetSize(min: Int, inclusive: Boolean)          extends ValidationFailure
  final case class MaxSetSize(max: Int, inclusive: Boolean)          extends ValidationFailure
  case object NotEmpty                                               extends ValidationFailure
  case object NotBlank                                               extends ValidationFailure
  final case class MinLength(min: Int, inclusive: Boolean)           extends ValidationFailure
  final case class MaxLength(max: Int, inclusive: Boolean)           extends ValidationFailure
  final case class ContainsRegex(regex: String, description: String) extends ValidationFailure
}
