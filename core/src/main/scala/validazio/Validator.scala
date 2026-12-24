package validazio

import validazio.Validator.*
import zio.*
import zio.prelude.*

sealed trait Validator[In, Out] {
  def validate(value: In, path: Path): Validation[ValidationError, Out]

  final def validate(value: In): Validation[ValidationError, Out] =
    validate(value, Path.empty)

  final def map[Out2](f: Out => Out2): Validator[In, Out2] =
    MapValidator(this, f)

  final def contraMap[In0](f: In0 => In): Validator[In0, Out] =
    ContraMapValidator(this, f)

  final def flatMap[Out2](f: Out => Validator[Out, Out2]): Validator[In, Out2] =
    FlatMapValidator(this, f)

  final def andThen[Out2](validator: Validator[Out, Out2]): Validator[In, Out2] =
    flatMap(_ => validator)

  final def >>[Out2](validator: Validator[Out, Out2]): Validator[In, Out2] =
    andThen(validator)

  final def tap[Out2](validator: Validator[Out, Out2]): Validator[In, Out] =
    TapValidator(this, validator)

  final def <<[Out2](validator: Validator[Out, Out2]): Validator[In, Out] =
    tap(validator)

  final def optional: Validator[Option[In], Option[Out]] =
    ForEachValidator(this)

  final def list: Validator[List[In], List[Out]] =
    ListValidator(this)

  final def set: Validator[Set[In], Set[Out]] =
    ForEachValidator[In, Out, List](this).map(_.toSet).contraMap(_.toList)

  final def keyValuePairs[K]: Validator[Map[K, In], Map[K, Out]] =
    KeyValuePairsValidator(this)

  final def unit: Validator[In, Unit] =
    map(_ => ())

  final def zip[Out2](
      validator: Validator[In, Out2],
  )(using zippable: Zippable[Out, Out2]): Validator[In, zippable.Out] =
    ZipValidator(this, validator, zippable.zip)

  final def ++[Out2](
      validator: Validator[In, Out2],
  )(using zippable: Zippable[Out, Out2]): Validator[In, zippable.Out] =
    zip(validator)

  final def when(predicate: In => Boolean): Validator[In, Option[Out]] =
    WhenValidator(this, predicate)

  final def unless(predicate: In => Boolean): Validator[In, Option[Out]] =
    when((v: In) => !predicate(v))

  /** Appends `name` to the path only while running this validator. Rules chained after `label` with
    * `>>`, `<<` or `flatMap` receive the original path. For example, under `profile`, a failure of
    * `min(18)` in `(required[Int] >> min(18)).label("age")` points to `profile.age`, whereas in
    * `required[Int].label("age") >> min(18)` it points to `profile`.
    */
  final def label(name: String): Validator[In, Out] =
    LabelValidator(this, name)
}

object Validator {

  def forType[In]: FieldBuilder[In] = new FieldBuilder[In]

  def fromFunction[In, Out](f: In => Validation[ValidationFailure, Out]): Validator[In, Out] =
    FunctionValidator(f)

  def fromPredicate[T](predicate: T => Boolean, validationFailure: ValidationFailure): Validator[T, T] =
    fromFunction(Validation.fromPredicateWith(validationFailure)(_)(predicate))

  private[validazio] case class FunctionValidator[In, Out](
      private val f: In => Validation[ValidationFailure, Out],
  ) extends Validator[In, Out] {
    override def validate(value: In, path: Path): Validation[ValidationError, Out] =
      f(value).mapError(ValidationError(_, path))
  }

  private[validazio] case class IdValidator[T]() extends Validator[T, T] {
    override def validate(value: T, path: Path): Validation[ValidationError, T] =
      Validation.succeed(value)
  }

  private[validazio] case class RequiredValidator[T]() extends Validator[Option[T], T] {
    override def validate(value: Option[T], path: Path): Validation[ValidationError, T] =
      Validation.fromOptionWith(ValidationError(ValidationFailure.Required, path))(value)
  }

  private[validazio] case class AllValidator[In, Out, F[+_]: ForEach](private val validators: F[Validator[In, Out]])
      extends Validator[In, F[Out]] {
    override def validate(value: In, path: Path): Validation[ValidationError, F[Out]] =
      Validation.validateAll(validators.map(_.validate(value, path)))
  }

  private[validazio] case class ForEachValidator[In, Out, F[+_]: ForEach](private val validator: Validator[In, Out])
      extends Validator[F[In], F[Out]] {
    override def validate(value: F[In], path: Path): Validation[ValidationError, F[Out]] =
      Validation.validateAll(value.map(validator.validate(_, path)))
  }

  private[validazio] case class ListValidator[In, Out](private val validator: Validator[In, Out])
      extends Validator[List[In], List[Out]] {
    override def validate(value: List[In], path: Path): Validation[ValidationError, List[Out]] =
      Validation.validateAll(value.zipWithIndex.map { case (item, index) =>
        validator.validate(item, path.addIndex(index))
      })
  }

  private[validazio] case class KeyValuePairsValidator[K, In, Out](private val validator: Validator[In, Out])
      extends Validator[Map[K, In], Map[K, Out]] {
    override def validate(value: Map[K, In], path: Path): Validation[ValidationError, Map[K, Out]] = {
      val entries = value.iterator.map { case (key, item) =>
        validator.validate(item, path.addKey(key)).map(key -> _)
      }.toList
      Validation.validateAll(entries).map(_.toMap)
    }
  }

  private[validazio] case class TapValidator[In, Out, Out2](
      private val validator1: Validator[In, Out],
      private val validator2: Validator[Out, Out2],
  ) extends Validator[In, Out] {
    override def validate(value: In, path: Path): Validation[ValidationError, Out] = {
      validator1.validate(value, path).tap(validator2.validate(_, path))
    }
  }

  private[validazio] case class MapValidator[In, Out, Out2](
      private val validator: Validator[In, Out],
      private val f: Out => Out2,
  ) extends Validator[In, Out2] {
    override def validate(value: In, path: Path): Validation[ValidationError, Out2] =
      validator.validate(value, path).map(f)
  }

  private[validazio] case class ContraMapValidator[In, In2, Out](
      private val validator: Validator[In2, Out],
      private val f: In => In2,
  ) extends Validator[In, Out] {
    override def validate(value: In, path: Path): Validation[ValidationError, Out] =
      validator.validate(f(value), path)
  }

  private[validazio] case class FlatMapValidator[In, Out, Out2](
      private val validator1: Validator[In, Out],
      private val validator2: Out => Validator[Out, Out2],
  ) extends Validator[In, Out2] {
    override def validate(value: In, path: Path): Validation[ValidationError, Out2] = {
      validator1.validate(value, path).flatMap(out => validator2(out).validate(out, path))
    }
  }

  private[validazio] case class ZipValidator[In, Out1, Out2, Out](
      private val validator1: Validator[In, Out1],
      private val validator2: Validator[In, Out2],
      private val f: (Out1, Out2) => Out,
  ) extends Validator[In, Out] {
    override def validate(value: In, path: Path): Validation[ValidationError, Out] = {
      validator1.validate(value, path).zipWithPar(validator2.validate(value, path))(f)
    }
  }

  private[validazio] case class WhenValidator[In, Out](
      private val validator: Validator[In, Out],
      private val predicate: In => Boolean,
  ) extends Validator[In, Option[Out]] {
    override def validate(value: In, path: Path): Validation[ValidationError, Option[Out]] =
      if (predicate(value)) validator.validate(value, path).map(Some.apply) else Validation.succeed(None)
  }

  private[validazio] case class LabelValidator[In, Out](
      private val validator: Validator[In, Out],
      private val name: String,
  ) extends Validator[In, Out] {
    override def validate(value: In, path: Path): Validation[ValidationError, Out] =
      validator.validate(value, path.addField(name))
  }

}
