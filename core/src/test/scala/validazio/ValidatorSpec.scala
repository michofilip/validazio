package validazio

import validazio.PathSegment.*
import validazio.Validator
import zio.*
import zio.prelude.Validation
import zio.test.*

object ValidatorSpec extends ZIOSpecDefault {
  private case class Child(name: Option[String])
  private case class Parent(
      requiredChild: Option[Child],
      listOfChildren: List[Child],
      mapOfChildren: Map[String, Child],
  )

  private val child         = required[String].label("name").contraMap[Child](_.name)
  private val requiredChild = labeled("requiredChild")(required[Child] >> child)
  private given Validator[Parent, (String, List[String], Map[String, String])] =
    requiredChild.contraMap[Parent](_.requiredChild) ++
      labeled("listOfChildren")(child.list).contraMap[Parent](_.listOfChildren) ++
      labeled("mapOfChildren")(child.keyValuePairs[String]).contraMap[Parent](_.mapOfChildren)

  private val invalidParent = Parent(
    Some(Child(None)),
    List(Child(Some("Ola")), Child(None)),
    Map("Ala" -> Child(None), "Ela" -> Child(None)),
  )

  private def missing(segments: PathSegment*): ValidationError =
    ValidationError(ValidationFailure.Required, Path(segments.toVector))

  override def spec: Spec[TestEnvironment & Scope, Any] = {
    suite("validazio")(
      suite("validateZIO evaluation")(
        test("validates when each effect execution occurs") {
          var evaluations           = 0
          given Validator[Int, Int] = condition[Int](_ => { evaluations += 1; true }, "condition")
          val effect                = validateZIO(42)

          for {
            before      <- ZIO.succeed(evaluations)
            first       <- effect
            afterFirst  <- ZIO.succeed(evaluations)
            second      <- effect
            afterSecond <- ZIO.succeed(evaluations)
          } yield assertTrue(
            before == 0,
            first == 42,
            afterFirst == 1,
            second == 42,
            afterSecond == 2,
          )
        },
        test("reports predicate exceptions as defects when the effect runs") {
          val expected              = new IllegalStateException("predicate failed")
          given Validator[Int, Int] = condition[Int](_ => throw expected, "condition")
          val effect                = validateZIO(42)

          effect.exit.map { result =>
            assertTrue(result.causeOption.exists(cause => cause.isDie && cause.defects.contains(expected)))
          }
        },
        test("keeps a false predicate in the validation error channel") {
          val description           = "condition"
          given Validator[Int, Int] = condition[Int](_ => false, description)

          validateZIO(42).flip.map { errors =>
            assertTrue(errors == Chunk(ValidationError(ValidationFailure.Custom(description), Path.empty)))
          }
        },
      ),
      suite("custom validation failures")(
        test("preserves a typed failure, its path, and its description") {
          final case class InvalidInteger(value: String) extends ValidationFailure.Custom {
            override def description: String = s"Expected an integer, got '$value'"
          }

          given Validator[String, Int] = Validator.fromFunction[String, Int] { value =>
            Validation.fromOptionWith(InvalidInteger(value))(value.toIntOption)
          }.label("age")

          validateZIO("abc").flip.map { errors =>
            assertTrue(
              errors == Chunk(ValidationError(InvalidInteger("abc"), Path(Vector(Field("age"))))),
              ValidationFailureDescriptor.defaultDescriptor.describe(errors.head) ==
                "age: Expected an integer, got 'abc'",
            )
          }
        },
      ),
      suite("validation paths")(
        test("distinguishes a missing child from a missing name") {
          given Validator[Option[Child], String] = requiredChild
          val field                              = Field("requiredChild")

          for {
            absent  <- validateZIO(Option.empty[Child]).flip
            unnamed <- validateZIO(Option(Child(None))).flip
          } yield assertTrue(absent == Chunk(missing(field)), unnamed == Chunk(missing(field, Field("name"))))
        },
        test("accumulates list errors at their original zero-based indices") {
          given Validator[List[Child], List[String]] = child.list

          for {
            errors <- validateZIO(List(Child(None), Child(Some("Ola")), Child(None))).flip
          } yield assertTrue(
            errors == Chunk(missing(Index(0), Field("name")), missing(Index(2), Field("name"))),
          )
        },
        test("allows an absent optional child and adds no segment for a present one") {
          given Validator[Option[Child], Option[String]] = child.optional

          for {
            absent  <- validateZIO(Option.empty[Child])
            unnamed <- validateZIO(Option(Child(None))).flip
          } yield assertTrue(absent.isEmpty, unnamed == Chunk(missing(Field("name"))))
        },
        test("does not index set elements") {
          given Validator[Set[Child], Set[String]] = labeled("children")(child.set)

          for {
            errors <- validateZIO(Set(Child(None))).flip
          } yield assertTrue(errors == Chunk(missing(Field("children"), Field("name"))))
        },
        test("preserves the original keys when transforming map values") {
          given Validator[Map[Int, Child], Map[Int, String]] = child.keyValuePairs[Int]

          for {
            result <- validateZIO(Map(5 -> Child(Some("Ala")), 3 -> Child(Some("Ela"))))
          } yield assertTrue(result == Map(5 -> "Ala", 3 -> "Ela"))
        },
        test("passes the original key to a custom descriptor") {
          given Validator[Map[Int, Child], Map[Int, String]] = child.keyValuePairs[Int]
          val descriptor: ValidationFailureDescriptor[Path]  = _.path

          for {
            paths <- validateZIOWithDescriptor(descriptor)(Map(42 -> Child(None))).flip
          } yield assertTrue(paths == Chunk(Path(Vector(Key(42), Field("name")))))
        },
        test("keeps separate paths for all failures in the same parent") {
          val name     = Field("name")
          val expected = Set(
            missing(Field("requiredChild"), name),
            missing(Field("listOfChildren"), Index(1), name),
            missing(Field("mapOfChildren"), Key("Ala"), name),
            missing(Field("mapOfChildren"), Key("Ela"), name),
          )

          for {
            errors <- validateZIO(invalidParent).flip
          } yield assertTrue(errors.size == expected.size, errors.toSet == expected)
        },
        test("uses value only in the message for an empty path") {
          given Validator[Option[Int], Int] = required

          for {
            errors <- validateZIO(Option.empty[Int]).flip
          } yield assertTrue(
            errors == Chunk(ValidationError(ValidationFailure.Required, Path.empty)),
            errors.map(ValidationFailureDescriptor.defaultDescriptor.describe) == Chunk("value is required"),
          )
        },
        test("escapes string keys and renders other keys without quotes") {
          val error = missing(Key(42), Key("A\"l\\a"), Field("name"))

          assertTrue(
            ValidationFailureDescriptor.defaultDescriptor.describe(error) == """[42]["A\"l\\a"].name is required""",
          )
        },
        test("distinguishes child fields, list indices and map keys in messages") {
          for {
            errors <- validateZIOWithDefaultDescriptor(invalidParent).flip
          } yield assertTrue(
            errors.toList.sorted == List(
              "requiredChild.name is required",
              "listOfChildren[1].name is required",
              "mapOfChildren[\"Ala\"].name is required",
              "mapOfChildren[\"Ela\"].name is required",
            ).sorted,
          )
        },
        test("prefixes a condition with its field name") {
          given Validator[Int, Int] = labeled("age")(condition(_ > 0, "must be positive"))

          for {
            errors <- validateZIOWithDefaultDescriptor(0).flip
          } yield assertTrue(errors == Chunk("age: must be positive"))
        },
      ),
      suite("conditional validation")(
        test("supports constant predicates in when and unless") {
          val enabled          = required[String].when(_ => true)
          val disabled         = required[String].when(_ => false)
          val skippedByUnless  = required[String].unless(_ => true)
          val requiredByUnless = required[String].unless(_ => false)

          val enabledResult = {
            given Validator[Option[String], Option[String]] = enabled
            validateZIO[Option[String], Option[String]](None).exit
          }
          val disabledResult = {
            given Validator[Option[String], Option[String]] = disabled
            validateZIO[Option[String], Option[String]](None).exit
          }
          val skippedResult = {
            given Validator[Option[String], Option[String]] = skippedByUnless
            validateZIO[Option[String], Option[String]](None).exit
          }
          val requiredResult = {
            given Validator[Option[String], Option[String]] = requiredByUnless
            validateZIO[Option[String], Option[String]](None).exit
          }

          for {
            enabledExit  <- enabledResult
            disabledExit <- disabledResult
            skippedExit  <- skippedResult
            requiredExit <- requiredResult
          } yield assertTrue(
            enabledExit == Exit.fail(Chunk(missing())),
            disabledExit == Exit.succeed(None),
            skippedExit == Exit.succeed(None),
            requiredExit == Exit.fail(Chunk(missing())),
          )
        },
        test("evaluates an input-dependent predicate for each input") {
          given Validator[Int, Option[Int]] = id[Int].when(_ > 0)

          for {
            included <- validateZIO(42)
            skipped  <- validateZIO(-1)
          } yield assertTrue(included == Some(42), skipped.isEmpty)
        },
        test("inverts an input-dependent unless predicate once per input") {
          var evaluations                   = 0
          given Validator[Int, Option[Int]] = id[Int].unless(value => { evaluations += 1; value > 0 })

          for {
            skipped       <- validateZIO(42)
            afterSkipped  <- ZIO.succeed(evaluations)
            included      <- validateZIO(-1)
            afterIncluded <- ZIO.succeed(evaluations)
          } yield assertTrue(
            skipped.isEmpty,
            afterSkipped == 1,
            included == Some(-1),
            afterIncluded == 2,
          )
        },
        test("preserves the path when an enabled conditional validator fails") {
          given Validator[Option[String], Option[String]] =
            labeled("name")(required[String].when(_ => true))

          for {
            errors <- validateZIO[Option[String], Option[String]](None).flip
          } yield assertTrue(errors == Chunk(missing(Field("name"))))
        },
      ),
      suite("provides function")(
        suite("'id' that")(
          test("succeeds with the same value") {
            given Validator[Int, Int] = id

            for {
              res <- validateZIOWithDefaultDescriptor(42).exit
            } yield assertTrue {
              res == Exit.succeed(42)
            }
          },
        ),
        suite("'required' that")(
          test("succeeds with content of an option if Some") {
            given Validator[Option[Int], Int] = required

            for {
              res <- validateZIOWithDefaultDescriptor(Option(42)).exit
            } yield assertTrue {
              res == Exit.succeed(42)
            }
          },
          test("fails if None") {
            given Validator[Option[Int], Int] = labeled("value")(required)

            for {
              res <- validateZIOWithDefaultDescriptor(Option.empty[Int]).exit
            } yield assertTrue {
              res == Exit.fail(Chunk("value is required"))
            }
          },
        ),
        suite("'condition' that")(
          test("succeeds if predicate is true") {
            given Validator[Int, Int] = condition(_ == 42, "must be 42")

            for {
              res <- validateZIOWithDefaultDescriptor(42).exit
            } yield assertTrue {
              res == Exit.succeed(42)
            }
          },
          test("fails if predicate is false") {
            given Validator[Int, Int] = condition(_ == 42, "value must be 42")

            for {
              res <- validateZIOWithDefaultDescriptor(0).exit
            } yield assertTrue {
              res == Exit.fail(Chunk("value must be 42"))
            }
          },
        ),
        suite("'min' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is greater than min value") {
              given Validator[Int, Int] = min(0)

              for {
                res <- validateZIOWithDefaultDescriptor(1).exit
              } yield assertTrue {
                res == Exit.succeed(1)
              }
            },
            test("succeeds if value is equal to min value") {
              given Validator[Int, Int] = min(0)

              for {
                res <- validateZIOWithDefaultDescriptor(0).exit
              } yield assertTrue {
                res == Exit.succeed(0)
              }
            },
            test("fails if value is smaller than min value") {
              given Validator[Int, Int] = min(0)

              for {
                res <- validateZIOWithDefaultDescriptor(-1).exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value must be more then or equal to 0"))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is greater than min value") {
              given Validator[Int, Int] = min(0, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor(1).exit
              } yield assertTrue {
                res == Exit.succeed(1)
              }
            },
            test("fails if value is equal to min value") {
              given Validator[Int, Int] = min(0, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor(0).exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value must be more then 0"))
              }
            },
            test("fails if value is smaller than min value") {
              given Validator[Int, Int] = min(0, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor(-1).exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value must be more then 0"))
              }
            },
          ),
        ),
        suite("'max' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is smaller than max value") {
              given Validator[Int, Int] = max(0)

              for {
                res <- validateZIOWithDefaultDescriptor(-1).exit
              } yield assertTrue {
                res == Exit.succeed(-1)
              }
            },
            test("succeeds if value is equal to max value") {
              given Validator[Int, Int] = max(0)

              for {
                res <- validateZIOWithDefaultDescriptor(0).exit
              } yield assertTrue {
                res == Exit.succeed(0)
              }
            },
            test("fails if value is greater than max value") {
              given Validator[Int, Int] = max(0)

              for {
                res <- validateZIOWithDefaultDescriptor(1).exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value must be less then or equal to 0"))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is greater than max value") {
              given Validator[Int, Int] = max(0, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor(-1).exit
              } yield assertTrue {
                res == Exit.succeed(-1)
              }
            },
            test("fails if value is equal to max value") {
              given Validator[Int, Int] = max(0, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor(0).exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value must be less then 0"))
              }
            },
            test("fails if value is smaller than max value") {
              given Validator[Int, Int] = max(0, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor(1).exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value must be less then 0"))
              }
            },
          ),
        ),
        suite("'notEmpty' that")(
          test("succeeds if value is not empty string") {
            given Validator[String, String] = notEmpty

            for {
              res <- validateZIOWithDefaultDescriptor("test").exit
            } yield assertTrue {
              res == Exit.succeed("test")
            }
          },
          test("fails if value is empty string") {
            given Validator[String, String] = notEmpty

            for {
              res <- validateZIOWithDefaultDescriptor("").exit
            } yield assertTrue {
              res == Exit.fail(Chunk("value must not be empty"))
            }
          },
        ),
        suite("'notBlank' that")(
          test("succeeds if value is not blank string") {
            given Validator[String, String] = notBlank

            for {
              res <- validateZIOWithDefaultDescriptor("test").exit
            } yield assertTrue {
              res == Exit.succeed("test")
            }
          },
          test("fails if value is blank string") {
            given Validator[String, String] = notBlank

            for {
              res <- validateZIOWithDefaultDescriptor("   ").exit
            } yield assertTrue {
              res == Exit.fail(Chunk("value must not be blank"))
            }
          },
          test("fails if value is empty string") {
            given Validator[String, String] = notBlank

            for {
              res <- validateZIOWithDefaultDescriptor("").exit
            } yield assertTrue {
              res == Exit.fail(Chunk("value must not be blank"))
            }
          },
        ),
        suite("'minLength' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is a string with length greater than min length") {
              given Validator[String, String] = minLength(3)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("succeeds if value is a string with length equal to min length") {
              given Validator[String, String] = minLength(4)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length smaller than min length") {
              given Validator[String, String] = minLength(5)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value length must be longer then or equal to 5"))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is a string with length greater than min length") {
              given Validator[String, String] = minLength(3, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length equal to min length") {
              given Validator[String, String] = minLength(4, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value length must be longer then 4"))
              }
            },
            test("fails if value is a string with length smaller than min length") {
              given Validator[String, String] = minLength(5, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value length must be longer then 5"))
              }
            },
          ),
        ),
        suite("'maxLength' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is a string with length smaller than max length") {
              given Validator[String, String] = maxLength(5)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("succeeds if value is a string with length equal to max length") {
              given Validator[String, String] = maxLength(4)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length greater than max length") {
              given Validator[String, String] = maxLength(3)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value length must be shorter then or equal to 3"))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is a string with length smaller than max length") {
              given Validator[String, String] = maxLength(5, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length equal to max length") {
              given Validator[String, String] = maxLength(4, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value length must be shorter then 4"))
              }
            },
            test("fails if value is a string with length greater than max length") {
              given Validator[String, String] = maxLength(3, inclusive = false)

              for {
                res <- validateZIOWithDefaultDescriptor("test").exit
              } yield assertTrue {
                res == Exit.fail(Chunk("value length must be shorter then 3"))
              }
            },
          ),
        ),
        suite("'regExr' that")(
          test("succeeds if value is a string that satisfies regex") {
            given Validator[String, String] = regExr("[0-9]", "must contain a digit")

            for {
              res <- validateZIOWithDefaultDescriptor("test1").exit
            } yield assertTrue {
              res == Exit.succeed("test1")
            }
          },
          test("fails if value is a string that does not satisfy regex") {
            given Validator[String, String] = regExr("[0-9]", "must contain a digit")

            for {
              res <- validateZIOWithDefaultDescriptor("test").exit
            } yield assertTrue {
              res == Exit.fail(Chunk("value must contain a digit"))
            }
          },
        ),
        suite("'all' that")(
          test("succeeds if all validators succeed") {
            given Validator[String, List[String]] = all(
              regExr("[a-z]", "must contain a lowercase character"),
              regExr("[A-Z]", "must contain an uppercase character"),
              regExr("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIOWithDefaultDescriptor("Test1").exit
            } yield assertTrue {
              res == Exit.succeed(List("Test1", "Test1", "Test1"))
            }
          },
          test("fails if any of validators fail") {
            given Validator[String, List[String]] = all(
              regExr("[a-z]", "must contain a lowercase character"),
              regExr("[A-Z]", "must contain an uppercase character"),
              regExr("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIOWithDefaultDescriptor("test").exit
            } yield assertTrue {
              res == Exit.fail(
                Chunk(
                  "value must contain an uppercase character",
                  "value must contain a digit",
                ),
              )
            }
          },
        ),
        suite("'allDiscard' that")(
          test("succeeds if all validators succeed and discards results") {
            given Validator[String, Unit] = allDiscard(
              regExr("[a-z]", "must contain a lowercase character"),
              regExr("[A-Z]", "must contain an uppercase character"),
              regExr("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIOWithDefaultDescriptor("Test1").exit
            } yield assertTrue {
              res == Exit.succeed(())
            }
          },
          test("fails if any of validators fail") {
            given Validator[String, Unit] = allDiscard(
              regExr("[a-z]", "must contain a lowercase character"),
              regExr("[A-Z]", "must contain an uppercase character"),
              regExr("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIOWithDefaultDescriptor("test").exit
            } yield assertTrue {
              res == Exit.fail(
                Chunk(
                  "value must contain an uppercase character",
                  "value must contain a digit",
                ),
              )
            }
          },
        ),
      ),
    )
  }
}
