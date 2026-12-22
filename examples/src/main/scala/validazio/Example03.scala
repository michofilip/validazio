package validazio

import validazio.*
import zio.*

object Example03 extends ZIOAppDefault {

  case class Child(
      name: Option[String] = None,
  )

  case class ChildValid(
      name: String,
  )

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
    val child1 = Child(name = Some("Ala"))
    val child2 = Child(name = Some("Ela"))
    val child3 = Child(name = Some("Ola"))
    val child4 = Child(name = Some("Ula"))
    val parent = Parent(
      requiredChild = Some(child1),
      optionalChild = Some(child2),
      listOfChildren = Some(List(child3, child4)),
      setOfChildren = Some(Set(child3, child4)),
      mapOfChildren = Some(
        Map(
          "Ala" -> child1,
          "Ela" -> child2,
          "Ola" -> child3,
          "Ula" -> child4,
        ),
      ),
    )

    for {
      parentValid <- validateZIOWithDefaultDescriptor(parent).exit
      _           <- ZIO.log(s"parentValid: $parentValid")
    } yield ()
  }
}
