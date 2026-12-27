package validazio

trait ValidationErrorDescriptor[T] {
  def describe(error: ValidationError): T
}

object ValidationErrorDescriptor {

  def defaultDescriptor: ValidationErrorDescriptor[String] = error => {
    val path = error.path.prettify()
    val name = if (error.path.segments.isEmpty) "value" else path

    error.failure match {
      case ValidationFailure.Required =>
        s"$name is required"

      case ValidationFailure.IsTrue =>
        s"$name must be true"

      case ValidationFailure.IsFalse =>
        s"$name must be false"

      case ValidationFailure.Min(min, inclusive) =>
        if (inclusive) s"$name must be more than or equal to $min"
        else s"$name must be more than $min"

      case ValidationFailure.Max(max, inclusive) =>
        if (inclusive) s"$name must be less than or equal to $max"
        else s"$name must be less than $max"

      case ValidationFailure.MinSize(minSize, inclusive) =>
        if (inclusive) s"$name size must be more than or equal to $minSize"
        else s"$name size must be more than $minSize"

      case ValidationFailure.MaxSize(maxSize, inclusive) =>
        if (inclusive) s"$name size must be less than or equal to $maxSize"
        else s"$name size must be less than $maxSize"

      case ValidationFailure.MinSetSize(minSize, inclusive) =>
        if (inclusive) s"$name size must be more than or equal to $minSize"
        else s"$name size must be more than $minSize"

      case ValidationFailure.MaxSetSize(maxSize, inclusive) =>
        if (inclusive) s"$name size must be less than or equal to $maxSize"
        else s"$name size must be less than $maxSize"

      case ValidationFailure.NotEmpty =>
        s"$name must not be empty"

      case ValidationFailure.NotBlank =>
        s"$name must not be blank"

      case ValidationFailure.MinLength(minLength, inclusive) =>
        if (inclusive) s"$name length must be longer than or equal to $minLength"
        else s"$name length must be longer than $minLength"

      case ValidationFailure.MaxLength(maxLength, inclusive) =>
        if (inclusive) s"$name length must be shorter than or equal to $maxLength"
        else s"$name length must be shorter than $maxLength"

      case ValidationFailure.ContainsRegex(_, description) =>
        s"$name $description"

      case custom: ValidationFailure.Custom =>
        if (error.path.segments.isEmpty) custom.description else s"$path: ${custom.description}"
    }
  }

}
