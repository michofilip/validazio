package validazio

import validazio.Validator.*
import zio.*
import zio.prelude.{PartialOrd, PartialOrdOps}

def validateZIO[In, Out](value: In): Validator[In, Out] ?=> IO[Chunk[ValidationError], Out] =
  ZIO.suspendSucceed {
    valid.validate(value).mapError(Chunk.single).toZIOAssociative
  }

def validateZIOWithDescriptor[In, Err, Out](descriptor: ValidationErrorDescriptor[Err])(
    value: In,
): Validator[In, Out] ?=> IO[Chunk[Err], Out] =
  validateZIO(value).mapError(_.map(descriptor.describe))

def validateZIOWithDefaultDescriptor[In, Out](
    value: In,
): Validator[In, Out] ?=> IO[Chunk[String], Out] =
  validateZIOWithDescriptor(ValidationErrorDescriptor.defaultDescriptor)(value)

def labeled[In, Out](label: String)(validator: Validator[In, Out]): Validator[In, Out] =
  validator.label(label)

def id[T]: Validator[T, T] =
  IdValidator()

def required[T]: Validator[Option[T], T] =
  RequiredValidator()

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

def min[T: PartialOrd](min: T, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => if (inclusive) value >= min else value > min,
    validationFailure = ValidationFailure.Min(min, inclusive),
  )

def max[T: PartialOrd](max: T, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => if (inclusive) value <= max else value < max,
    validationFailure = ValidationFailure.Max(max, inclusive),
  )

def minSize[T <: Seq[?]](minSize: Int, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => {
      val cmp = value.sizeCompare(minSize)
      if (inclusive) cmp >= 0 else cmp > 0
    },
    validationFailure = ValidationFailure.MinSize(minSize, inclusive),
  )

def maxSize[T <: Seq[?]](maxSize: Int, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => {
      val cmp = value.sizeCompare(maxSize)
      if (inclusive) cmp <= 0 else cmp < 0
    },
    validationFailure = ValidationFailure.MaxSize(maxSize, inclusive),
  )

def minSetSize[T <: Set[?]](minSize: Int, inclusive: Boolean = true): Validator[T, T] =
  fromPredicate(
    predicate = value => if (inclusive) value.size >= minSize else value.size > minSize,
    validationFailure = ValidationFailure.MinSetSize(minSize, inclusive),
  )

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

def minLength(minLength: Int, inclusive: Boolean = true): Validator[String, String] =
  fromPredicate(
    predicate = value => if (inclusive) value.length >= minLength else value.length > minLength,
    validationFailure = ValidationFailure.MinLength(minLength, inclusive),
  )

def maxLength(maxLength: Int, inclusive: Boolean = true): Validator[String, String] =
  fromPredicate(
    predicate = value => if (inclusive) value.length <= maxLength else value.length < maxLength,
    validationFailure = ValidationFailure.MaxLength(maxLength, inclusive),
  )

def containsRegex(regex: String, description: String): Validator[String, String] =
  lazy val compiled = regex.r

  fromPredicate(
    predicate = value => compiled.findFirstIn(value).isDefined,
    validationFailure = ValidationFailure.ContainsRegex(regex, description),
  )

def all[In, Out](validators: Validator[In, Out]*): Validator[In, List[Out]] =
  AllValidator(validators.toList)

def allDiscard[In](validators: Validator[In, ?]*): Validator[In, Unit] =
  AllValidator(validators.toList.map(_.unit)).unit

def checkAll[In](validators: Validator[In, ?]*): Validator[In, In] =
  id[In] << allDiscard(validators*)

def valid[In, Out]: Validator[In, Out] ?=> Validator[In, Out] =
  summon[Validator[In, Out]]
