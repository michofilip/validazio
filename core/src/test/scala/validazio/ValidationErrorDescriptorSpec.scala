package validazio

import validazio.PathSegment.*
import zio.*
import zio.test.*

object ValidationErrorDescriptorSpec extends ZIOSpecDefault {
  private def error(failure: ValidationFailure, segments: PathSegment*): ValidationError =
    ValidationError(failure, Path(segments.toVector))

  override def spec: Spec[TestEnvironment & Scope, Any] =
    suite("validation error descriptor")(
      suite("default descriptor")(
        test("formats rule failures") {
          val cases = List(
            error(ValidationFailure.Required)                         -> "value is required",
            error(ValidationFailure.IsTrue)                           -> "value must be true",
            error(ValidationFailure.IsFalse)                          -> "value must be false",
            error(ValidationFailure.Min(2, inclusive = true))         -> "value must be more than or equal to 2",
            error(ValidationFailure.Min(2, inclusive = false))        -> "value must be more than 2",
            error(ValidationFailure.Max(2, inclusive = true))         -> "value must be less than or equal to 2",
            error(ValidationFailure.Max(2, inclusive = false))        -> "value must be less than 2",
            error(ValidationFailure.MinSize(2, inclusive = true))     -> "value size must be more than or equal to 2",
            error(ValidationFailure.MinSize(2, inclusive = false))    -> "value size must be more than 2",
            error(ValidationFailure.MaxSize(2, inclusive = true))     -> "value size must be less than or equal to 2",
            error(ValidationFailure.MaxSize(2, inclusive = false))    -> "value size must be less than 2",
            error(ValidationFailure.MinSetSize(2, inclusive = true))  -> "value size must be more than or equal to 2",
            error(ValidationFailure.MinSetSize(2, inclusive = false)) -> "value size must be more than 2",
            error(ValidationFailure.MaxSetSize(2, inclusive = true))  -> "value size must be less than or equal to 2",
            error(ValidationFailure.MaxSetSize(2, inclusive = false)) -> "value size must be less than 2",
            error(ValidationFailure.NotEmpty)                         -> "value must not be empty",
            error(ValidationFailure.NotBlank)                         -> "value must not be blank",
            error(ValidationFailure.MinLength(2, inclusive = true)) -> "value length must be longer than or equal to 2",
            error(ValidationFailure.MinLength(2, inclusive = false)) -> "value length must be longer than 2",
            error(
              ValidationFailure.MaxLength(2, inclusive = true),
            ) -> "value length must be shorter than or equal to 2",
            error(ValidationFailure.MaxLength(2, inclusive = false)) -> "value length must be shorter than 2",
            error(ValidationFailure.ContainsRegex("[0-9]", "must contain a digit")) -> "value must contain a digit",
          )

          assertTrue(
            cases.map((validationError, _) =>
              ValidationErrorDescriptor.defaultDescriptor.describe(validationError),
            ) == cases.map(_._2),
          )
        },
        test("distinguishes a minimum age failure on a field from one at the root") {
          val failure    = ValidationFailure.Min(18, inclusive = true)
          val descriptor = ValidationErrorDescriptor.defaultDescriptor

          assertTrue(
            descriptor.describe(error(failure, Field("age"))) == "age must be more than or equal to 18",
            descriptor.describe(error(failure)) == "value must be more than or equal to 18",
          )
        },
        test("formats paths with fields, indices, and keys") {
          val cases = List(
            error(ValidationFailure.Required, Field("user.name"))           -> "\"user.name\" is required",
            error(ValidationFailure.Required, Field("user"), Field("name")) -> "user.name is required",
            error(ValidationFailure.Required, Key("user.name"))             -> "[\"user.name\"] is required",
            error(ValidationFailure.Required, Field("items[0]"))            -> "\"items[0]\" is required",
            error(ValidationFailure.Required, Field("items"), Index(0))     -> "items[0] is required",
            error(ValidationFailure.Required, Field(""))                    -> "\"\" is required",
            error(ValidationFailure.Required, Field(""), Field("name"))     -> "\"\".name is required",
            error(ValidationFailure.Required, Field("a["))                  -> "\"a[\" is required",
            error(ValidationFailure.Required, Field("a]"))                  -> "\"a]\" is required",
            error(ValidationFailure.Required, Field("a\"b"))                -> "\"a\\\"b\" is required",
            error(ValidationFailure.Required, Field("a\\b"))                -> "\"a\\\\b\" is required",
            error(
              ValidationFailure.Required,
              Field("requiredChild"),
              Field("name"),
            ) -> "requiredChild.name is required",
            error(
              ValidationFailure.Required,
              Field("listOfChildren"),
              Index(1),
              Field("name"),
            ) -> "listOfChildren[1].name is required",
            error(
              ValidationFailure.Required,
              Field("mapOfChildren"),
              Key("Ala"),
              Field("name"),
            ) -> "mapOfChildren[\"Ala\"].name is required",
            error(
              ValidationFailure.Required,
              Field("mapOfChildren"),
              Key("Ela"),
              Field("name"),
            ) -> "mapOfChildren[\"Ela\"].name is required",
            error(
              ValidationFailure.Required,
              Key(42),
              Key("A\"l\\a"),
              Field("name"),
            ) -> "[42][\"A\\\"l\\\\a\"].name is required",
          )

          assertTrue(
            cases.map((validationError, _) =>
              ValidationErrorDescriptor.defaultDescriptor.describe(validationError),
            ) == cases.map(_._2),
          )
        },
        test("formats custom failures with and without a field prefix") {
          val failure = ValidationFailure.Custom("Expected an integer, got 'abc'")

          assertTrue(
            ValidationErrorDescriptor.defaultDescriptor.describe(error(failure)) == "Expected an integer, got 'abc'",
            ValidationErrorDescriptor.defaultDescriptor.describe(error(failure, Field("age"))) ==
              "age: Expected an integer, got 'abc'",
          )
        },
      ),
      suite("path formatting")(
        test("quotes fields containing the full non-empty delimiter") {
          val path = Path.empty.addField("a:b").addField("c::d").addField("e.f")

          assertTrue(
            path.prettify("::") == "a:b::\"c::d\"::e.f",
            path.prettify("") == "a:bc::de.f",
          )
        },
      ),
      suite("descriptor integration")(
        test("preserves original map keys for a custom descriptor") {
          given Validator[Map[Int, Option[String]], Map[Int, String]] =
            required[String].label("name").keyValuePairs[Int]
          val descriptor: ValidationErrorDescriptor[Path] = _.path

          validateZIOWithDescriptor(descriptor)(Map(42 -> Option.empty[String])).exit.map { result =>
            assertTrue(result == Exit.fail(Chunk(Path(Vector(Key(42), Field("name"))))))
          }
        },
        test("uses the default descriptor when validating") {
          given Validator[Option[String], String] = labeled("field")(required[String])

          validateZIOWithDefaultDescriptor(Option.empty[String]).exit.map { result =>
            assertTrue(result == Exit.fail(Chunk("field is required")))
          }
        },
        test("formats both failures from a composed validator") {
          given Validator[String, (String, Int)] = labeled("field")(notEmpty ++ notBlank.map(_.length))

          validateZIOWithDefaultDescriptor("").exit.map { result =>
            assertTrue(
              result match {
                case Exit.Failure(cause) =>
                  cause.failureOption.exists(messages =>
                    messages.size == 2 && messages.toSet == Set("field must not be empty", "field must not be blank"),
                  )
                case Exit.Success(_) => false
              },
            )
          }
        },
      ),
    )
}
