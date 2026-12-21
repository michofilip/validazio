package validazio

trait ValidationFailureDescriptor[T] {
  def describe(validationFailure: ValidationFailure, path: Path): T
}

object ValidationFailureDescriptor {

  def defaultDescriptor: ValidationFailureDescriptor[String] = {
    case (ValidationFailure.Condition(description), path) =>
      description

    case (ValidationFailure.Required, path) =>
      s"${path.prettify()} is required"

    case (ValidationFailure.IsTrue, path) =>
      s"${path.prettify()} must be true"

    case (ValidationFailure.IsFalse, path) =>
      s"${path.prettify()} must be false"

    case (ValidationFailure.Min(min, inclusive), path) =>
      if (inclusive) s"${path.prettify()} must be more then or equal to $min"
      else s"${path.prettify()} must be more then $min"

    case (ValidationFailure.Max(max, inclusive), path) =>
      if (inclusive) s"${path.prettify()} must be less then or equal to $max"
      else s"${path.prettify()} must be less then $max"

    case (ValidationFailure.MinSize(minSize, inclusive), path) =>
      if (inclusive) s"${path.prettify()} size must be more then or equal to $minSize"
      else s"${path.prettify()} size must be more then $minSize"

    case (ValidationFailure.MaxSize(maxSize, inclusive), path) =>
      if (inclusive) s"${path.prettify()} size must be less then or equal to $maxSize"
      else s"${path.prettify()} size must be less then $maxSize"

    case (ValidationFailure.MinSetSize(minSize, inclusive), path) =>
      if (inclusive) s"${path.prettify()} size must be more then or equal to $minSize"
      else s"${path.prettify()} size must be more then $minSize"

    case (ValidationFailure.MaxSetSize(maxSize, inclusive), path) =>
      if (inclusive) s"${path.prettify()} size must be less then or equal to $maxSize"
      else s"${path.prettify()} size must be less then $maxSize"

    case (ValidationFailure.NotEmpty, path) =>
      s"${path.prettify()} must not be empty"

    case (ValidationFailure.NotBlank, path) =>
      s"${path.prettify()} must not be blank"

    case (ValidationFailure.MinLength(minLength, inclusive), path) =>
      if (inclusive) s"${path.prettify()} length must be longer then or equal to $minLength"
      else s"${path.prettify()} length must be longer then $minLength"

    case (ValidationFailure.MaxLength(maxLength, inclusive), path) =>
      if (inclusive) s"${path.prettify()} length must be shorter then or equal to $maxLength"
      else s"${path.prettify()} length must be shorter then $maxLength"

    case (ValidationFailure.RegExr(regex, description), path) =>
      s"${path.prettify()} $description"
  }

}
