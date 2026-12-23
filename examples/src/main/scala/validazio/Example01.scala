package validazio

import validazio.*
import zio.*

object Example01 extends ZIOAppDefault {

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
        containsRegex("[@#$%&_]", "must contain a special character"),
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

    id << allDiscard(
      usernameValidator,
      passwordValidator,
      ageValidator,
      acceptedValidator,
    )
  }

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = {
    val user = User(
      username = "username",
      password = "Pa$$w0rd",
      age = 20,
      accepted = true,
    )

    val userIncorrect = User(
      username = "",
      password = "",
      age = 0,
      accepted = false,
    )

    for {
      user          <- validateZIOWithDefaultDescriptor(user).exit
      _             <- ZIO.log(s"user: $user")
      userIncorrect <- validateZIOWithDefaultDescriptor(userIncorrect).exit
      _             <- ZIO.log(s"userIncorrect: $userIncorrect")
    } yield ()
  }
}
