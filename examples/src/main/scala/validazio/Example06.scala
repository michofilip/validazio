package validazio

import validazio.*
import zio.*

object Example06 extends ZIOAppDefault {
  case class Foo(
      field: Option[String] = None,
  )

  given Validator[Foo, Foo] = {
    val foo = Validator.forType[Foo]

    val fieldValidator = foo.field("field", _.field) {
      required.flatMap { tekst =>
        if (tekst.startsWith("#")) minLength(5)
        else minLength(3)
      }
    }

    id << fieldValidator
  }

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = {
    val foo = Foo(
      field = Some("aaa"),
    )

    val fooIncorrect = Foo(
      field = Some("#aaa"),
    )

    for {
      foo          <- validateZIOWithDefaultDescriptor(foo).exit
      _            <- ZIO.log(s"foo: $foo")
      fooIncorrect <- validateZIOWithDefaultDescriptor(fooIncorrect).exit
      _            <- ZIO.log(s"fooIncorrect: $fooIncorrect")
    } yield ()
  }

}
