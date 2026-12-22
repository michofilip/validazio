package validazio

import validazio.*
import zio.*

object Example05 extends ZIOAppDefault {

  val environment = "TEST"

  case class Foo(
      field1: Option[String] = None,
      field2: Option[String] = None,
      field3: Option[String] = None,
  )

  private def fooValidator(environment: String): Validator[Foo, Foo] = {
    val foo = Validator.forType[Foo]

    val field1Validator = foo.field("field1", _.field1) {
      required.when(_ => environment == "TEST")
    }

    val field2Validator = foo.field("field2", _.field2) {
      required.unless(_ => environment == "PROD")
    }

    val field3Validator = foo.field("field3", _.field3) {
      required >> minLength(5).unless(_ == "TEST")
    }

    id << allDiscard(
      field1Validator,
      field2Validator,
      field3Validator,
    )
  }

  given Validator[Foo, Foo] = fooValidator(environment)

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = {
    val foo = Foo(
      field1 = Some("foo"),
      field2 = Some("foo"),
      field3 = Some("TEST"),
    )

    val fooIncorrect = Foo(
      field1 = None,
      field2 = None,
      field3 = Some("foo"),
    )

    for {
      foo          <- validateZIOWithDefaultDescriptor(foo).exit
      _            <- ZIO.log(s"foo: $foo")
      fooIncorrect <- validateZIOWithDefaultDescriptor(fooIncorrect).exit
      _            <- ZIO.log(s"fooIncorrect: $fooIncorrect")
    } yield ()
  }
}
