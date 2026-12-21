package validazio

import zio.prelude.PartialOrd

enum ValidationFailure {
  case Condition(description: String)
  case Required
  case IsTrue
  case IsFalse
  case Min[T: PartialOrd](min: T, inclusive: Boolean)
  case Max[T: PartialOrd](max: T, inclusive: Boolean)
  case MinSize(min: Int, inclusive: Boolean)
  case MaxSize(max: Int, inclusive: Boolean)
  case MinSetSize(min: Int, inclusive: Boolean)
  case MaxSetSize(max: Int, inclusive: Boolean)
  case NotEmpty
  case NotBlank
  case MinLength(min: Int, inclusive: Boolean)
  case MaxLength(max: Int, inclusive: Boolean)
  case RegExr(regex: String, description: String)
}
