# validazio

`validazio` is a Scala library for validating values and models. Validators can be composed to collect errors from independent rules and can transform input data into a separate validated type. The library also provides ZIO integration.

## Add as a dependency

`validazio` is built for Scala `3.9.0`; the current project version is `0.4.9`. In an sbt project, declare the dependency as follows:

```scala
libraryDependencies += "io.github.michofilip" %% "validazio" % "0.4.9"
```

This resolves to the module coordinates `io.github.michofilip:validazio_3:0.4.9`. The public registry has not been selected and this version has not been published, so the dependency cannot yet be downloaded. Registry-specific resolver and installation instructions can be added after the destination is chosen and the artifact is published.

## Your first validation

This example defines independent rules for the fields of `User`. `Validator.forType` creates a field-validator builder for the model. `field` selects a field and applies its label to errors produced by the rules inside its block.

```scala
package validazio

import validazio.*
import zio.*

object UserValidation extends ZIOAppDefault {

  case class User(
      username: String,
      password: String,
      age: Int,
      accepted: Boolean,
  )

  given Validator[User, User] = {
    val user = Validator.forType[User]

    val usernameValidator = user.field("username", _.username) {
      allDiscard(
        notBlank,
        minLength(3),
        maxLength(20, inclusive = false),
      )
    }

    val passwordValidator = user.field("password", _.password) {
      allDiscard(
        minLength(8),
        containsRegex("[a-z]", "must contain a lowercase character"),
        containsRegex("[A-Z]", "must contain an uppercase character"),
        containsRegex("[0-9]", "must contain a digit"),
        containsRegex("[_@#$%&]", "must contain a special character"),
        containsRegex("^\\S*$", "must not contain a whitespace character"),
      )
    }

    val ageValidator = user.field("age", _.age) {
      allDiscard(
        min(18),
        max(100, inclusive = false),
      )
    }

    val acceptedValidator = user.field("accepted", _.accepted) {
      isTrue.unit
    }

    checkAll(
      usernameValidator,
      passwordValidator,
      ageValidator,
      acceptedValidator,
    )
  }

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = {
    val validUser = User("username", "Pa$$w0rd", 20, accepted = true)
    val invalidUser = User("", "", 0, accepted = false)

    for {
      validResult   <- validateZIOWithDefaultDescriptor(validUser).exit
      _             <- ZIO.log(s"validUser: $validResult")
      invalidResult <- validateZIOWithDefaultDescriptor(invalidUser).exit
      _             <- ZIO.log(s"invalidUser: $invalidResult")
    } yield ()
  }
}
```

`allDiscard` runs all supplied rules and discards their output values while retaining their validation results. `checkAll` combines validators for the same input model, allowing errors from multiple fields and rules to be accumulated rather than stopping at the first failure.

`validateZIOWithDefaultDescriptor` runs the validator available as a `given` and uses `ValidationErrorDescriptor.defaultDescriptor` to describe errors as strings in ZIO's error channel (`Chunk[String]`). In the example, `.exit` lets the program log both success and failure without stopping after the first result. This is a convenient presentation layer, not the only representation of validation errors: `validateZIO` exposes them as `Chunk[ValidationError]`, and `validateZIOWithDescriptor` accepts a custom descriptor.

## Transforming nested models

A validator does not have to return the same type it receives. The following example, based on `Example03.scala`, validates each `Child` and transforms a `Parent` into a `ParentValid`. Missing optional collections become empty collections; an absent required child fails validation.

```scala
package validazio

import validazio.*
import zio.*

object ParentValidation extends ZIOAppDefault {

  case class Child(name: Option[String] = None)

  case class ChildValid(name: String)

  given Validator[Child, ChildValid] = {
    val child = Validator.forType[Child]
    val nameValidator = child.field("name", _.name) {
      required
    }
    nameValidator.map(ChildValid.apply)
  }

  case class Parent(
      requiredChild: Option[Child] = None,
      optionalChild: Option[Child] = None,
      listOfChildren: Option[List[Child]] = None,
      setOfChildren: Option[Set[Child]] = None,
      mapOfChildren: Option[Map[String, Child]] = None,
  )

  case class ParentValid(
      requiredChild: ChildValid,
      optionalChild: Option[ChildValid],
      listOfChildren: List[ChildValid],
      setOfChildren: Set[ChildValid],
      mapOfChildren: Map[String, ChildValid],
  )

  given Validator[Parent, ParentValid] = {
    val parent = Validator.forType[Parent]

    val requiredChildValidator = parent.field("requiredChild", _.requiredChild) {
      required >> valid[Child, ChildValid]
    }

    val optionalChildValidator = parent.field("optionalChild", _.optionalChild) {
      valid[Child, ChildValid].optional
    }

    val listOfChildrenValidator = parent.field("listOfChildren", _.listOfChildren) {
      valid[Child, ChildValid].list.optional.map(_.getOrElse(List.empty))
    }

    val setOfChildrenValidator = parent.field("setOfChildren", _.setOfChildren) {
      valid[Child, ChildValid].set.optional.map(_.getOrElse(Set.empty))
    }

    val mapOfChildrenValidator = parent.field("mapOfChildren", _.mapOfChildren) {
      valid[Child, ChildValid].keyValuePairs[String].optional.map(_.getOrElse(Map.empty))
    }

    (
      requiredChildValidator
        ++ optionalChildValidator
        ++ listOfChildrenValidator
        ++ setOfChildrenValidator
        ++ mapOfChildrenValidator
    ).map(ParentValid.apply)
  }

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = {
    val child = Child(name = Some("Ala"))
    val parent = Parent(requiredChild = Some(child))

    for {
      result <- validateZIOWithDefaultDescriptor(parent).exit
      _      <- ZIO.log(s"parentValid: $result")
    } yield ()
  }
}
```

The `Child` validator turns `Option[String]` into a required `String`, then maps the validated value to `ChildValid`. The parent validator applies that conversion to each nested shape and assembles the outputs into `ParentValid`. The final `.map(ParentValid.apply)` builds the new model from the outputs of the field validators.

## Composing validators

These operators have different input/output behavior:

- `++` runs both validators against the same input and combines their outputs as a tuple. It is useful for independent checks or transformations.
- `>>` passes the first validator's output to a fixed next validator and returns the second validator's output.
- `<<` runs the second validator on the first validator's output, but keeps the first validator's output as the overall result.
- `flatMap` passes the first output to a function that chooses the next validator; the chosen validator's output becomes the overall result.

```scala
val bothBounds: Validator[Int, (Int, Int)] = min(0) ++ max(100)

val requiredAdultAge: Validator[Option[Int], Int] =
  required[Int] >> min(18)

val checkedNumber: Validator[Option[Int], Int] =
  required[Int] << min(0).map(_ => "non-negative")

val boundedBySign: Validator[Int, Int] =
  id[Int].flatMap { value =>
    if (value >= 0) max(100) else min(-100)
  }
```

In `checkedNumber`, the second validator checks the required integer and maps its result to a label, while `<<` preserves the integer. In `boundedBySign`, `flatMap` selects the upper- or lower-bound validator based on the intermediate value. `>>` is the fixed-validator form of sequential composition; use `flatMap` when the next validator depends on the value.

## Error paths and messages

Each `ValidationError` stores a typed `failure` and a `path`. A path is made of field names, collection indices, and map keys; `prettify` renders those segments for display.

```scala
val fieldPath = Path.empty
  .addField("children")
  .addIndex(2)
  .addField("name")
fieldPath.prettify() // children[2].name

val mapPath = Path.empty
  .addField("settings")
  .addKey("primary.email")
mapPath.prettify() // settings["primary.email"]
```

String map keys are quoted in brackets. Field names are joined with dots; names containing the delimiter or characters that need escaping are quoted as well.

`field` adds its label only while running the validator passed to it. Rules composed inside that field block share the field path. A rule composed after `field` runs at the parent path:

```scala
case class User(age: Option[Int])
val user = Validator.forType[User]

val ageChecksInsideField = user.field("age", _.age) {
  required[Int] >> min(18)
}

val onlyRequiredInsideField = user.field("age", _.age)(required[Int]) >> min(18)
```

For `User(Some(15))`, the first expression reports the `age` path, while the second expression's `min(18)` reports the root path (`value` in the default descriptor). With `None`, `required` fails inside the field in both expressions, so both errors point to `age`.

`ValidationFailure` retains the kind and data of a failure—for example, `Min` stores its bound and inclusivity, and `ContainsRegex` stores the expression and description. `ValidationErrorDescriptor.defaultDescriptor` converts that structured error into a readable string; an empty path is presented as `value`.

```scala
val error = ValidationError(
  ValidationFailure.Min(18, inclusive = true),
  Path.empty.addField("age"),
)

ValidationErrorDescriptor.defaultDescriptor.describe(error)
// age must be more than or equal to 18
```

Use `validateZIO` when the caller needs the `ValidationError` values, or provide a different `ValidationErrorDescriptor[T]` to choose another presentation. The default strings are a display format, not a replacement for the structured failure and path.

### Set transformations

The `set` validator transforms each element and collects the outputs into a new `Set`. If distinct inputs transform to equal outputs, the resulting set deduplicates them and may contain fewer elements than the input:

```scala
val lowercase: Validator[String, String] = id[String].map(_.toLowerCase)
val lowercaseSet: Validator[Set[String], Set[String]] = lowercase.set

// Set("A", "a") validates to Set("a")
```