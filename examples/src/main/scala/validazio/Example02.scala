package validazio

import validazio.*
import zio.*

object Example02 extends ZIOAppDefault {

  case class Foo(
      field1: Option[String] = None,
      field2: Option[String] = None,
      field3: Option[String] = None,
  )

  case class FooValid(
      field1: String,
      field2: String,
      field3: Option[String],
  )

  given Validator[Foo, FooValid] = {
    val foo = Validator.forType[Foo]

    val field1Validator = foo.field("field1", _.field1) {
      required << minLength(3)
    }

    val field2Validator = foo.field("field2", _.field2) {
      required << minLength(3)
    }

    val field3Validator = foo.field("field3", _.field3) {
      id << minLength(3).optional
    }

    (
      field1Validator
        ++ field2Validator
        ++ field3Validator
    ).map(FooValid.apply)
  }

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = {
    val foo = Foo(
      field1 = Some("foo"),
      field2 = Some("foo"),
      field3 = Some("foo"),
    )

    for {
      fooValid <- validateZIOWithDefaultDescriptor(foo).exit
      _        <- ZIO.log(s"fooValid: $fooValid")
    } yield ()
  }
}
