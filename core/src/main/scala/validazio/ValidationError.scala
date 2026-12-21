package validazio

final case class ValidationError(failure: ValidationFailure, path: Path)
