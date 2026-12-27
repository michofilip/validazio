package validazio

import validazio.Validator.*
import zio.*
import zio.prelude.{PartialOrd, PartialOrdOps}

/** Runs the available validator and returns validation errors as `ValidationError` values. */
def validateZIO[In, Out](value: In): Validator[In, Out] ?=> IO[Chunk[ValidationError], Out] =
  ZIO.suspendSucceed {
    valid.validate(value).mapError(Chunk.single).toZIOAssociative
  }

/** Runs the available validator and maps each validation error with `descriptor`. */
def validateZIOWithDescriptor[In, Err, Out](descriptor: ValidationErrorDescriptor[Err])(
    value: In,
): Validator[In, Out] ?=> IO[Chunk[Err], Out] =
  validateZIO(value).mapError(_.map(descriptor.describe))

/** Runs the available validator and describes its errors as strings with the default descriptor. */
def validateZIOWithDefaultDescriptor[In, Out](
    value: In,
): Validator[In, Out] ?=> IO[Chunk[String], Out] =
  validateZIOWithDescriptor(ValidationErrorDescriptor.defaultDescriptor)(value)

def labeled[In, Out](label: String)(validator: Validator[In, Out]): Validator[In, Out] =
  validator.label(label)

def id[T]: Validator[T, T] =
  IdValidator()

/** Requires an optional value to be defined and returns the contained value. */
def required[T]: Validator[Option[T], T] =
  RequiredValidator()

/** Accepts values for which `predicate` is true; `description` is used for the custom failure. */
def condition[T](predicate: T => Boolean, description: String): Validator[T, T] =
  fromPredicate(predicate, ValidationFailure.Custom(description))

def isTrue: Validator[Boolean, Boolean] =
  fromPredicate(
    predicate = identity,
    validationFailure = ValidationFailure.IsTrue,
  )

def isFalse: Validator[Boolean, Boolean] =
  fromPredicate(
    predicate = !_,
    validationFailure = ValidationFailure.IsFalse,
  )

/** Requires a value to be greater than or equal to `min` when `inclusive` is true;
  * otherwise it must be greater than `min`.
  */
def min[T: PartialOrd](min: T, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => if (inclusive) value >= min else value > min,
    validationFailure = ValidationFailure.Min(min, inclusive),
  )

/** Requires a value to be less than or equal to `max` when `inclusive` is true;
  * otherwise it must be less than `max`.
  */
def max[T: PartialOrd](max: T, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => if (inclusive) value <= max else value < max,
    validationFailure = ValidationFailure.Max(max, inclusive),
  )

/** Requires a sequence size to be at least `minSize` when `inclusive` is true;
  * otherwise it must be greater than `minSize`.
  */
def minSize[T <: Seq[?]](minSize: Int, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => {
      val cmp = value.sizeCompare(minSize)
      if (inclusive) cmp >= 0 else cmp > 0
    },
    validationFailure = ValidationFailure.MinSize(minSize, inclusive),
  )

/** Requires a sequence size to be at most `maxSize` when `inclusive` is true;
  * otherwise it must be less than `maxSize`.
  */
def maxSize[T <: Seq[?]](maxSize: Int, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => {
      val cmp = value.sizeCompare(maxSize)
      if (inclusive) cmp <= 0 else cmp < 0
    },
    validationFailure = ValidationFailure.MaxSize(maxSize, inclusive),
  )

/** Requires a set size to be at least `minSize` when `inclusive` is true;
  * otherwise it must be greater than `minSize`.
  */
def minSetSize[T <: Set[?]](minSize: Int, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => if (inclusive) value.size >= minSize else value.size > minSize,
    validationFailure = ValidationFailure.MinSetSize(minSize, inclusive),
  )

/** Requires a set size to be at most `maxSize` when `inclusive` is true;
  * otherwise it must be less than `maxSize`.
  */
def maxSetSize[T <: Set[?]](maxSize: Int, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => if (inclusive) value.size <= maxSize else value.size < maxSize,
    validationFailure = ValidationFailure.MaxSetSize(maxSize, inclusive),
  )

def notEmpty: Validator[String, String] =
  fromPredicate(
    predicate = _.nonEmpty,
    validationFailure = ValidationFailure.NotEmpty,
  )

def notBlank: Validator[String, String] =
  fromPredicate(
    predicate = value => !value.isBlank,
    validationFailure = ValidationFailure.NotBlank,
  )

/** Requires the string length to be at least `minLength` when `inclusive` is true;
  * otherwise it must be greater than `minLength`.
  * Length is measured with `String.length` (UTF-16 code units), not user-perceived characters.
  */
def minLength(minLength: Int, inclusive: Boolean = true): Validator[String, String] =
  fromPredicate(
    predicate = value => if (inclusive) value.length >= minLength else value.length > minLength,
    validationFailure = ValidationFailure.MinLength(minLength, inclusive),
  )

/** Requires the string length to be at most `maxLength` when `inclusive` is true;
  * otherwise it must be less than `maxLength`.
  * Length is measured with `String.length` (UTF-16 code units), not user-perceived characters.
  */
def maxLength(maxLength: Int, inclusive: Boolean = true): Validator[String, String] =
  fromPredicate(
    predicate = value => if (inclusive) value.length <= maxLength else value.length < maxLength,
    validationFailure = ValidationFailure.MaxLength(maxLength, inclusive),
  )

/** Requires a match for `regex` somewhere in the string; the entire string need not match.
  * `description` is used for the failure message.
  */
def containsRegex(regex: String, description: String): Validator[String, String] =
  lazy val compiled = regex.r

  fromPredicate(
    predicate = value => compiled.findFirstIn(value).isDefined,
    validationFailure = ValidationFailure.ContainsRegex(regex, description),
  )

/** Runs all validators on the same input, accumulates errors, and returns outputs in validator order. */
def all[In, Out](validators: Validator[In, Out]*): Validator[In, List[Out]] =
  AllValidator(validators.toList)

/** Runs all validators on the same input, accumulates errors, and discards their outputs. */
def allDiscard[In](validators: Validator[In, ?]*): Validator[In, Unit] =
  AllValidator(validators.toList.map(_.unit)).unit

/** Runs all validators on the same input, accumulates errors, and returns the original input on success. */
def checkAll[In](validators: Validator[In, ?]*): Validator[In, In] =
  id[In] << allDiscard(validators*)

def valid[In, Out]: Validator[In, Out] ?=> Validator[In, Out] =
  summon[Validator[In, Out]]
