package validazio

import validazio.PathSegment.*
import validazio.Validator
import zio.*
import zio.prelude.Validation
import zio.test.*

import java.util.regex.PatternSyntaxException

object ValidatorSpec extends ZIOSpecDefault {
  private final case class InvalidInteger(value: String) extends ValidationFailure.Custom {
    override def description: String = s"Expected an integer, got '$value'"
  }

  private case class Child(name: Option[String])
  private case class Parent(
      requiredChild: Option[Child],
      listOfChildren: List[Child],
      mapOfChildren: Map[String, Child],
  )

  private val child         = required[String].label("name").contramap[Child](_.name)
  private val requiredChild = labeled("requiredChild")(required[Child] >> child)
  private given Validator[Parent, (String, List[String], Map[String, String])] =
    requiredChild.contramap[Parent](_.requiredChild) ++
      labeled("listOfChildren")(child.list).contramap[Parent](_.listOfChildren) ++
      labeled("mapOfChildren")(child.keyValuePairs[String]).contramap[Parent](_.mapOfChildren)

  private val invalidParent = Parent(
    Some(Child(None)),
    List(Child(Some("Ola")), Child(None)),
    Map("Ala" -> Child(None), "Ela" -> Child(None)),
  )

  private def missing(segments: PathSegment*): ValidationError =
    ValidationError(ValidationFailure.Required, Path(segments.toVector))

  private def failed(failure: ValidationFailure, segments: PathSegment*): Exit[Chunk[ValidationError], Nothing] =
    Exit.fail(Chunk(ValidationError(failure, Path(segments.toVector))))

  private def guardedSequence: LazyList[Int] =
    LazyList(1, 2, 3).lazyAppendedAll(throw new IllegalStateException("unexpected tail evaluation"))

  private def integerParser(parse: String => Option[Int] = _.toIntOption): Validator[String, Int] =
    Validator.fromFunction[String, Int] { value =>
      Validation.fromOptionWith(InvalidInteger(value))(parse(value))
    }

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

          validateZIO(42).exit.map { result =>
            assertTrue(result == failed(ValidationFailure.Custom(description)))
          }
        },
      ),
      suite("custom validation failures")(
        test("preserves a typed failure and its path") {
          given Validator[String, Int] = integerParser().label("age")

          validateZIO("abc").exit.map { result =>
            assertTrue(result == failed(InvalidInteger("abc"), Field("age")))
          }
        },
        test("accumulates multiple fromFunction failures at the validator path") {
          val validator = Validator
            .fromFunction[String, Unit] { _ =>
              Validation
                .validateAll(
                  List(
                    Validation.fail(ValidationFailure.Custom("first failure")),
                    Validation.fail(ValidationFailure.Custom("second failure")),
                  ),
                )
                .map(_ => ())
            }
            .label("input")
          given Validator[String, Unit] = validator
          val expected                  = Set(
            ValidationError(ValidationFailure.Custom("first failure"), Path(Vector(Field("input")))),
            ValidationError(ValidationFailure.Custom("second failure"), Path(Vector(Field("input")))),
          )

          validateZIO("value").exit.map { result =>
            assertTrue(
              result match {
                case Exit.Failure(cause) =>
                  cause.failureOption.exists(errors => errors.size == expected.size && errors.toSet == expected)
                case Exit.Success(_) => false
              },
            )
          }
        },
      ),
      suite("validation paths")(
        test("uses the field path only for rules composed inside field") {
          case class User(age: Option[Int])

          val user   = Validator.forType[User]
          val age    = user.field("age", _.age)(required[Int])
          val minAge = ValidationFailure.Min(18, inclusive = true)

          def checkScope(inside: Validator[User, Int], outside: Validator[User, Int]): TestResult = {
            def at(parent: Path): TestResult = {
              val field   = parent.addField("age")
              val missing = Validation.fail(ValidationError(ValidationFailure.Required, field))

              assertTrue(
                inside.validate(User(Some(18)), parent) == Validation.succeed(18),
                outside.validate(User(Some(18)), parent) == Validation.succeed(18),
                inside.validate(User(None), parent) == missing,
                outside.validate(User(None), parent) == missing,
                inside.validate(User(Some(15)), parent) == Validation.fail(ValidationError(minAge, field)),
                outside.validate(User(Some(15)), parent) == Validation.fail(ValidationError(minAge, parent)),
              )
            }

            at(Path.empty) && at(Path.empty.addField("profile"))
          }

          checkScope(user.field("age", _.age)(required[Int] >> min(18)), age >> min(18)) &&
          checkScope(user.field("age", _.age)(required[Int] << min(18)), age << min(18)) &&
          checkScope(user.field("age", _.age)(required[Int].flatMap(_ => min(18))), age.flatMap(_ => min(18)))
        },
        test("distinguishes a missing child from a missing name") {
          given Validator[Option[Child], String] = requiredChild
          val field                              = Field("requiredChild")

          for {
            absent  <- validateZIO(Option.empty[Child]).exit
            unnamed <- validateZIO(Option(Child(None))).exit
          } yield assertTrue(
            absent == failed(ValidationFailure.Required, field),
            unnamed == failed(ValidationFailure.Required, field, Field("name")),
          )
        },
        test("accumulates list errors at their original zero-based indices") {
          given Validator[List[Child], List[String]] = child.list

          for {
            result <- validateZIO(List(Child(None), Child(Some("Ola")), Child(None))).exit
          } yield assertTrue(
            result == Exit.fail(Chunk(missing(Index(0), Field("name")), missing(Index(2), Field("name")))),
          )
        },
        test("preserves key, index, and field segments for nested map lists") {
          given Validator[Map[String, List[Child]], Map[String, List[String]]] = child.list.keyValuePairs[String]
          val expected                                                         = Set(
            missing(Key("team"), Index(1), Field("name")),
            missing(Key("guests"), Index(0), Field("name")),
          )

          validateZIO(Map("team" -> List(Child(Some("Ola")), Child(None)), "guests" -> List(Child(None)))).exit.map {
            result =>
              assertTrue(
                result match {
                  case Exit.Failure(cause) =>
                    cause.failureOption.exists(errors => errors.size == expected.size && errors.toSet == expected)
                  case Exit.Success(_) => false
                },
              )
          }
        },
        test("succeeds with empty lists, sets, and maps") {
          val listResult = {
            given Validator[List[Child], List[String]] = child.list
            validateZIO(List.empty[Child]).exit
          }
          val setResult = {
            given Validator[Set[Child], Set[String]] = child.set
            validateZIO(Set.empty[Child]).exit
          }
          val mapResult = {
            given Validator[Map[Int, Child], Map[Int, String]] = child.keyValuePairs[Int]
            validateZIO(Map.empty[Int, Child]).exit
          }

          for {
            list <- listResult
            set  <- setResult
            map  <- mapResult
          } yield assertTrue(
            list == Exit.succeed(List.empty[String]),
            set == Exit.succeed(Set.empty[String]),
            map == Exit.succeed(Map.empty[Int, String]),
          )
        },
        test("allows an absent optional child and adds no segment for a present one") {
          given Validator[Option[Child], Option[String]] = child.optional

          for {
            absent  <- validateZIO(Option.empty[Child]).exit
            unnamed <- validateZIO(Option(Child(None))).exit
          } yield assertTrue(
            absent == Exit.succeed(None),
            unnamed == failed(ValidationFailure.Required, Field("name")),
          )
        },
        test("does not index set elements") {
          given Validator[Set[Child], Set[String]] = labeled("children")(child.set)

          for {
            result <- validateZIO(Set(Child(None))).exit
          } yield assertTrue(result == failed(ValidationFailure.Required, Field("children"), Field("name")))
        },
        test("deduplicates values transformed into the same set element") {
          given Validator[Set[String], Set[String]] = id[String].map(_.trim).set

          validateZIO(Set("abc", " abc")).map(result => assertTrue(result == Set("abc")))
        },
        test("preserves multiple set errors that share a path") {
          given Validator[Set[String], Set[String]] = notBlank.set
          val expected                              = ValidationError(ValidationFailure.NotBlank, Path.empty)

          validateZIO(Set(" ", "\t")).exit.map { result =>
            assertTrue(
              result match {
                case Exit.Failure(cause) =>
                  cause.failureOption.exists(errors => errors.size == 2 && errors.toSet == Set(expected))
                case Exit.Success(_) => false
              },
            )
          }
        },
        test("preserves the original keys when transforming map values") {
          given Validator[Map[Int, Child], Map[Int, String]] = child.keyValuePairs[Int]

          for {
            result <- validateZIO(Map(5 -> Child(Some("Ala")), 3 -> Child(Some("Ela"))))
          } yield assertTrue(result == Map(5 -> "Ala", 3 -> "Ela"))
        },
        test("passes the original key to a custom descriptor") {
          given Validator[Map[Int, Child], Map[Int, String]] = child.keyValuePairs[Int]
          val descriptor: ValidationErrorDescriptor[Path]    = _.path

          for {
            result <- validateZIOWithDescriptor(descriptor)(Map(42 -> Child(None))).exit
          } yield assertTrue(result == Exit.fail(Chunk(Path(Vector(Key(42), Field("name"))))))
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
            result <- validateZIO(invalidParent).exit
          } yield assertTrue(
            result match {
              case Exit.Failure(cause) =>
                cause.failureOption.exists(errors => errors.size == expected.size && errors.toSet == expected)
              case Exit.Success(_) => false
            },
          )
        },
        test("reports a required failure at an empty path") {
          given Validator[Option[Int], Int] = required

          for {
            result <- validateZIO(Option.empty[Int]).exit
          } yield assertTrue(result == failed(ValidationFailure.Required))
        },
        test("prefixes a condition with its field name") {
          given Validator[Int, Int] = labeled("age")(condition(_ > 0, "must be positive"))

          for {
            result <- validateZIO(0).exit
          } yield assertTrue(result == failed(ValidationFailure.Custom("must be positive"), Field("age")))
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
            result <- validateZIO[Option[String], Option[String]](None).exit
          } yield assertTrue(result == failed(ValidationFailure.Required, Field("name")))
        },
      ),
      suite("built-in validators")(
        suite("'id' that")(
          test("succeeds with the same value") {
            given Validator[Int, Int] = id

            for {
              res <- validateZIO(42).exit
            } yield assertTrue {
              res == Exit.succeed(42)
            }
          },
        ),
        suite("'required' that")(
          test("succeeds with content of an option if Some") {
            given Validator[Option[Int], Int] = required

            for {
              res <- validateZIO(Option(42)).exit
            } yield assertTrue {
              res == Exit.succeed(42)
            }
          },
          test("fails if None") {
            given Validator[Option[Int], Int] = labeled("value")(required)

            for {
              res <- validateZIO(Option.empty[Int]).exit
            } yield assertTrue {
              res == failed(ValidationFailure.Required, Field("value"))
            }
          },
        ),
        suite("'condition' that")(
          test("succeeds if predicate is true") {
            given Validator[Int, Int] = condition(_ == 42, "must be 42")

            for {
              res <- validateZIO(42).exit
            } yield assertTrue {
              res == Exit.succeed(42)
            }
          },
          test("fails if predicate is false") {
            given Validator[Int, Int] = condition(_ == 42, "value must be 42")

            for {
              res <- validateZIO(0).exit
            } yield assertTrue {
              res == failed(ValidationFailure.Custom("value must be 42"))
            }
          },
        ),
        suite("'isTrue' that")(
          test("succeeds for true") {
            given Validator[Boolean, Boolean] = isTrue

            validateZIO(true).exit.map(result => assertTrue(result == Exit.succeed(true)))
          },
          test("fails for false") {
            given Validator[Boolean, Boolean] = isTrue

            validateZIO(false).exit.map(result => assertTrue(result == failed(ValidationFailure.IsTrue)))
          },
        ),
        suite("'isFalse' that")(
          test("succeeds for false") {
            given Validator[Boolean, Boolean] = isFalse

            validateZIO(false).exit.map(result => assertTrue(result == Exit.succeed(false)))
          },
          test("fails for true") {
            given Validator[Boolean, Boolean] = isFalse

            validateZIO(true).exit.map(result => assertTrue(result == failed(ValidationFailure.IsFalse)))
          },
        ),
        suite("'min' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is greater than min value") {
              given Validator[Int, Int] = min(0)

              for {
                res <- validateZIO(1).exit
              } yield assertTrue {
                res == Exit.succeed(1)
              }
            },
            test("succeeds if value is equal to min value") {
              given Validator[Int, Int] = min(0)

              for {
                res <- validateZIO(0).exit
              } yield assertTrue {
                res == Exit.succeed(0)
              }
            },
            test("fails if value is smaller than min value") {
              given Validator[Int, Int] = min(0)

              for {
                res <- validateZIO(-1).exit
              } yield assertTrue {
                res == failed(ValidationFailure.Min(0, inclusive = true))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is greater than min value") {
              given Validator[Int, Int] = min(0, inclusive = false)

              for {
                res <- validateZIO(1).exit
              } yield assertTrue {
                res == Exit.succeed(1)
              }
            },
            test("fails if value is equal to min value") {
              given Validator[Int, Int] = min(0, inclusive = false)

              for {
                res <- validateZIO(0).exit
              } yield assertTrue {
                res == failed(ValidationFailure.Min(0, inclusive = false))
              }
            },
            test("fails if value is smaller than min value") {
              given Validator[Int, Int] = min(0, inclusive = false)

              for {
                res <- validateZIO(-1).exit
              } yield assertTrue {
                res == failed(ValidationFailure.Min(0, inclusive = false))
              }
            },
          ),
        ),
        suite("'max' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is smaller than max value") {
              given Validator[Int, Int] = max(0)

              for {
                res <- validateZIO(-1).exit
              } yield assertTrue {
                res == Exit.succeed(-1)
              }
            },
            test("succeeds if value is equal to max value") {
              given Validator[Int, Int] = max(0)

              for {
                res <- validateZIO(0).exit
              } yield assertTrue {
                res == Exit.succeed(0)
              }
            },
            test("fails if value is greater than max value") {
              given Validator[Int, Int] = max(0)

              for {
                res <- validateZIO(1).exit
              } yield assertTrue {
                res == failed(ValidationFailure.Max(0, inclusive = true))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is smaller than max value") {
              given Validator[Int, Int] = max(0, inclusive = false)

              for {
                res <- validateZIO(-1).exit
              } yield assertTrue {
                res == Exit.succeed(-1)
              }
            },
            test("fails if value is equal to max value") {
              given Validator[Int, Int] = max(0, inclusive = false)

              for {
                res <- validateZIO(0).exit
              } yield assertTrue {
                res == failed(ValidationFailure.Max(0, inclusive = false))
              }
            },
            test("fails if value is greater than max value") {
              given Validator[Int, Int] = max(0, inclusive = false)

              for {
                res <- validateZIO(1).exit
              } yield assertTrue {
                res == failed(ValidationFailure.Max(0, inclusive = false))
              }
            },
          ),
        ),
        suite("sequence size")(
          List(true, false).map { inclusive =>
            suite(s"when parameter `inclusive` is $inclusive")(
              test("minSize checks lists below, at and above the limit") {
                given Validator[List[Int], List[Int]] = minSize(2, inclusive)
                val failure                           = failed(ValidationFailure.MinSize(2, inclusive))

                for {
                  below <- validateZIO(List(1)).exit
                  at    <- validateZIO(List(1, 2)).exit
                  above <- validateZIO(List(1, 2, 3)).exit
                } yield assertTrue(
                  below == failure,
                  at == (if (inclusive) Exit.succeed(List(1, 2)) else failure),
                  above == Exit.succeed(List(1, 2, 3)),
                )
              },
              test("maxSize checks lists below, at and above the limit") {
                given Validator[List[Int], List[Int]] = maxSize(2, inclusive)
                val failure                           = failed(ValidationFailure.MaxSize(2, inclusive))

                for {
                  below <- validateZIO(List(1)).exit
                  at    <- validateZIO(List(1, 2)).exit
                  above <- validateZIO(List(1, 2, 3)).exit
                } yield assertTrue(
                  below == Exit.succeed(List(1)),
                  at == (if (inclusive) Exit.succeed(List(1, 2)) else failure),
                  above == failure,
                )
              },
              test("minSize returns the original LazyList without forcing its tail") {
                given Validator[LazyList[Int], LazyList[Int]] = minSize(2, inclusive)
                val value                                     = guardedSequence

                validateZIO(value).map(result => assertTrue(result eq value))
              },
              test("maxSize rejects a LazyList without forcing its tail") {
                given Validator[LazyList[Int], LazyList[Int]] = maxSize(2, inclusive)

                validateZIO(guardedSequence).exit.map { result =>
                  assertTrue(result == failed(ValidationFailure.MaxSize(2, inclusive)))
                }
              },
            )
          },
        ),
        suite("set size")(
          List(true, false).map { inclusive =>
            suite(s"when parameter `inclusive` is $inclusive")(
              test("minSetSize checks sets below, at and above the limit") {
                given Validator[Set[Int], Set[Int]] = minSetSize(2, inclusive)
                val failure                         = failed(ValidationFailure.MinSetSize(2, inclusive))

                for {
                  below <- validateZIO(Set(1)).exit
                  at    <- validateZIO(Set(1, 2)).exit
                  above <- validateZIO(Set(1, 2, 3)).exit
                } yield assertTrue(
                  below == failure,
                  at == (if (inclusive) Exit.succeed(Set(1, 2)) else failure),
                  above == Exit.succeed(Set(1, 2, 3)),
                )
              },
              test("maxSetSize checks sets below, at and above the limit") {
                given Validator[Set[Int], Set[Int]] = maxSetSize(2, inclusive)
                val failure                         = failed(ValidationFailure.MaxSetSize(2, inclusive))

                for {
                  below <- validateZIO(Set(1)).exit
                  at    <- validateZIO(Set(1, 2)).exit
                  above <- validateZIO(Set(1, 2, 3)).exit
                } yield assertTrue(
                  below == Exit.succeed(Set(1)),
                  at == (if (inclusive) Exit.succeed(Set(1, 2)) else failure),
                  above == failure,
                )
              },
            )
          },
        ),
        suite("'notEmpty' that")(
          test("succeeds if value is not empty string") {
            given Validator[String, String] = notEmpty

            for {
              res <- validateZIO("test").exit
            } yield assertTrue {
              res == Exit.succeed("test")
            }
          },
          test("fails if value is empty string") {
            given Validator[String, String] = notEmpty

            for {
              res <- validateZIO("").exit
            } yield assertTrue {
              res == failed(ValidationFailure.NotEmpty)
            }
          },
        ),
        suite("'notBlank' that")(
          test("succeeds if value is not blank string") {
            given Validator[String, String] = notBlank

            for {
              res <- validateZIO("test").exit
            } yield assertTrue {
              res == Exit.succeed("test")
            }
          },
          test("fails if value is blank string") {
            given Validator[String, String] = notBlank

            for {
              res <- validateZIO("   ").exit
            } yield assertTrue {
              res == failed(ValidationFailure.NotBlank)
            }
          },
          test("fails if value is empty string") {
            given Validator[String, String] = notBlank

            for {
              res <- validateZIO("").exit
            } yield assertTrue {
              res == failed(ValidationFailure.NotBlank)
            }
          },
        ),
        suite("'minLength' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is a string with length greater than min length") {
              given Validator[String, String] = minLength(3)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("succeeds if value is a string with length equal to min length") {
              given Validator[String, String] = minLength(4)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length smaller than min length") {
              given Validator[String, String] = minLength(5)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == failed(ValidationFailure.MinLength(5, inclusive = true))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is a string with length greater than min length") {
              given Validator[String, String] = minLength(3, inclusive = false)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length equal to min length") {
              given Validator[String, String] = minLength(4, inclusive = false)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == failed(ValidationFailure.MinLength(4, inclusive = false))
              }
            },
            test("fails if value is a string with length smaller than min length") {
              given Validator[String, String] = minLength(5, inclusive = false)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == failed(ValidationFailure.MinLength(5, inclusive = false))
              }
            },
          ),
        ),
        suite("'maxLength' that")(
          suite("when parameter `inclusive` is true")(
            test("succeeds if value is a string with length smaller than max length") {
              given Validator[String, String] = maxLength(5)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("succeeds if value is a string with length equal to max length") {
              given Validator[String, String] = maxLength(4)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length greater than max length") {
              given Validator[String, String] = maxLength(3)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == failed(ValidationFailure.MaxLength(3, inclusive = true))
              }
            },
          ),
          suite("when parameter `inclusive` is false")(
            test("succeeds if value is a string with length smaller than max length") {
              given Validator[String, String] = maxLength(5, inclusive = false)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == Exit.succeed("test")
              }
            },
            test("fails if value is a string with length equal to max length") {
              given Validator[String, String] = maxLength(4, inclusive = false)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == failed(ValidationFailure.MaxLength(4, inclusive = false))
              }
            },
            test("fails if value is a string with length greater than max length") {
              given Validator[String, String] = maxLength(3, inclusive = false)

              for {
                res <- validateZIO("test").exit
              } yield assertTrue {
                res == failed(ValidationFailure.MaxLength(3, inclusive = false))
              }
            },
          ),
        ),
        suite("'containsRegex' that")(
          test("succeeds if value is a string that satisfies regex") {
            given Validator[String, String] = containsRegex("[0-9]", "must contain a digit")

            for {
              res <- validateZIO("test1").exit
            } yield assertTrue {
              res == Exit.succeed("test1")
            }
          },
          test("fails if value is a string that does not satisfy regex") {
            given Validator[String, String] = containsRegex("[0-9]", "must contain a digit")

            for {
              res <- validateZIO("test").exit
            } yield assertTrue {
              res == failed(ValidationFailure.ContainsRegex("[0-9]", "must contain a digit"))
            }
          },
          test("checks each input independently when reusing the same validator") {
            given Validator[String, String] = containsRegex("[0-9]", "must contain a digit")

            for {
              first  <- validateZIO("a1b").exit
              second <- validateZIO("abc").exit
              third  <- validateZIO("c2d").exit
            } yield assertTrue(
              first == Exit.succeed("a1b"),
              second == failed(ValidationFailure.ContainsRegex("[0-9]", "must contain a digit")),
              third == Exit.succeed("c2d"),
            )
          },
          test("reports invalid regex syntax as a defect only when the effect runs") {
            given Validator[String, String] = containsRegex("[", "invalid regex")
            val effect                      = validateZIO("abc")

            effect.exit.map { result =>
              assertTrue(result.causeOption.exists { cause =>
                cause.failureOption.isEmpty && cause.defects.exists(_.isInstanceOf[PatternSyntaxException])
              })
            }
          },
        ),
        suite("'all' that")(
          test("succeeds with an empty list of validators") {
            given Validator[String, List[String]] = all[String, String]()

            validateZIO("value").exit.map(result => assertTrue(result == Exit.succeed(List.empty[String])))
          },
          test("succeeds if all validators succeed") {
            given Validator[String, List[String]] = all(
              containsRegex("[a-z]", "must contain a lowercase character"),
              containsRegex("[A-Z]", "must contain an uppercase character"),
              containsRegex("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIO("Test1").exit
            } yield assertTrue {
              res == Exit.succeed(List("Test1", "Test1", "Test1"))
            }
          },
          test("fails if any of validators fail") {
            given Validator[String, List[String]] = all(
              containsRegex("[a-z]", "must contain a lowercase character"),
              containsRegex("[A-Z]", "must contain an uppercase character"),
              containsRegex("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIO("test").exit
            } yield assertTrue(
              res match {
                case Exit.Failure(cause) =>
                  cause.failureOption.exists(errors =>
                    errors.size == 2 && errors.toSet == Set(
                      ValidationError(
                        ValidationFailure.ContainsRegex("[A-Z]", "must contain an uppercase character"),
                        Path.empty,
                      ),
                      ValidationError(ValidationFailure.ContainsRegex("[0-9]", "must contain a digit"), Path.empty),
                    ),
                  )
                case Exit.Success(_) => false
              },
            )
          },
        ),
        suite("'allDiscard' that")(
          test("succeeds with an empty list of validators") {
            given Validator[String, Unit] = allDiscard[String]()

            validateZIO("value").exit.map(result => assertTrue(result == Exit.succeed(())))
          },
          test("succeeds if all validators succeed and discards results") {
            given Validator[String, Unit] = allDiscard(
              containsRegex("[a-z]", "must contain a lowercase character"),
              containsRegex("[A-Z]", "must contain an uppercase character"),
              containsRegex("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIO("Test1").exit
            } yield assertTrue {
              res == Exit.succeed(())
            }
          },
          test("fails if any of validators fail") {
            given Validator[String, Unit] = allDiscard(
              containsRegex("[a-z]", "must contain a lowercase character"),
              containsRegex("[A-Z]", "must contain an uppercase character"),
              containsRegex("[0-9]", "must contain a digit"),
            )

            for {
              res <- validateZIO("test").exit
            } yield assertTrue(
              res match {
                case Exit.Failure(cause) =>
                  cause.failureOption.exists(errors =>
                    errors.size == 2 && errors.toSet == Set(
                      ValidationError(
                        ValidationFailure.ContainsRegex("[A-Z]", "must contain an uppercase character"),
                        Path.empty,
                      ),
                      ValidationError(ValidationFailure.ContainsRegex("[0-9]", "must contain a digit"), Path.empty),
                    ),
                  )
                case Exit.Success(_) => false
              },
            )
          },
        ),
        suite("'checkAll' that")(
          test("succeeds with the original input when all rules succeed") {
            val rules: Seq[Validator[String, ?]] = Seq(
              notEmpty,
              minLength(3).map(_.length),
              containsRegex("[a-z]", "must contain a lowercase character"),
            )
            given Validator[String, String]       = validazio.checkAll(rules*)
            val legacy: Validator[String, String] = id[String] << allDiscard(rules*)

            for {
              res <- validateZIO("abc").exit
            } yield assertTrue(
              res == Exit.succeed("abc"),
              legacy.validate("abc") == Validation.succeed("abc"),
            )
          },
          test("accumulates errors from every failing rule") {
            val rules: Seq[Validator[String, ?]] = Seq(
              minLength(3),
              containsRegex("[A-Z]", "must contain an uppercase character"),
              containsRegex("[0-9]", "must contain a digit"),
            )
            given Validator[String, String]       = validazio.checkAll(rules*)
            val legacy: Validator[String, String] = id[String] << allDiscard(rules*)

            for {
              res <- validateZIO("ab").exit
            } yield assertTrue(
              res match {
                case Exit.Failure(cause) =>
                  cause.failureOption.exists(errors =>
                    errors.size == 3 && errors.toSet == Set(
                      ValidationError(ValidationFailure.MinLength(3, inclusive = true), Path.empty),
                      ValidationError(
                        ValidationFailure.ContainsRegex("[A-Z]", "must contain an uppercase character"),
                        Path.empty,
                      ),
                      ValidationError(ValidationFailure.ContainsRegex("[0-9]", "must contain a digit"), Path.empty),
                    ),
                  )
                case Exit.Success(_) => false
              },
              legacy.validate("ab") == validazio.checkAll(rules*).validate("ab"),
            )
          },
          test("treats an empty rule list as the identity") {
            given Validator[Int, Int]       = validazio.checkAll[Int]()
            val legacy: Validator[Int, Int] = id[Int] << allDiscard()

            for {
              res <- validateZIO(42).exit
            } yield assertTrue(
              res == Exit.succeed(42),
              legacy.validate(42) == Validation.succeed(42),
            )
          },
        ),
      ),
      suite("validator composition")(
        suite("++")(
          test("accumulates failures and preserves both successful results") {
            given Validator[String, (String, Int)] = labeled("field")(notEmpty ++ notBlank.map(_.length))
            val bothFailures                       = Set(
              ValidationError(ValidationFailure.NotEmpty, Path(Vector(Field("field")))),
              ValidationError(ValidationFailure.NotBlank, Path(Vector(Field("field")))),
            )

            for {
              empty  <- validateZIO("").exit
              blank  <- validateZIO(" ").exit
              result <- validateZIO("abc").exit
            } yield assertTrue(
              empty match {
                case Exit.Failure(cause) =>
                  cause.failureOption.exists(errors =>
                    errors.size == 2 &&
                      errors.toSet == bothFailures &&
                      errors.forall(_.path.segments == Vector(Field("field"))),
                  )
                case Exit.Success(_) => false
              },
              blank == failed(ValidationFailure.NotBlank, Field("field")),
              result == Exit.succeed(("abc", 3)),
            )
          },
        ),
        suite(">>")(
          test("validates the parsed result only after required succeeds") {
            var parserCalls = 0
            val parser      = integerParser { value =>
              parserCalls += 1
              value.toIntOption
            }
            given Validator[Option[String], Int] = labeled("field")(required[String] >> parser)

            for {
              missing      <- validateZIO(Option.empty[String]).exit
              afterMissing <- ZIO.succeed(parserCalls)
              parsed       <- validateZIO[Option[String], Int](Some("007")).exit
              afterParse   <- ZIO.succeed(parserCalls)
              invalid      <- validateZIO[Option[String], Int](Some("abc")).exit
              afterInvalid <- ZIO.succeed(parserCalls)
            } yield assertTrue(
              missing == failed(ValidationFailure.Required, Field("field")),
              afterMissing == 0,
              parsed == Exit.succeed(7),
              afterParse == 1,
              invalid == failed(InvalidInteger("abc"), Field("field")),
              afterInvalid == 2,
            )
          },
        ),
        suite("<<")(
          test("validates the parsed result and keeps the required text") {
            var parserCalls = 0
            val parser      = integerParser { value =>
              parserCalls += 1
              value.toIntOption
            }
            given Validator[Option[String], String] = labeled("field")(required[String] << parser)

            for {
              missing      <- validateZIO(Option.empty[String]).exit
              afterMissing <- ZIO.succeed(parserCalls)
              parsed       <- validateZIO[Option[String], String](Some("007")).exit
              afterParse   <- ZIO.succeed(parserCalls)
              invalid      <- validateZIO[Option[String], String](Some("abc")).exit
              afterInvalid <- ZIO.succeed(parserCalls)
            } yield assertTrue(
              missing == failed(ValidationFailure.Required, Field("field")),
              afterMissing == 0,
              parsed == Exit.succeed("007"),
              afterParse == 1,
              invalid == failed(InvalidInteger("abc"), Field("field")),
              afterInvalid == 2,
            )
          },
        ),
        suite("flatMap")(
          test("parses a string before converting to boolean and skips conversion on parse failure") {
            var booleanStageCalls = 0
            val booleanStage      = Validator.fromFunction[Int, Boolean] { value =>
              booleanStageCalls += 1
              Validation.succeed(value % 2 == 0)
            }
            given Validator[String, Boolean] = integerParser().flatMap(_ => booleanStage)

            for {
              parsed            <- validateZIO("42").exit
              callsAfterSuccess <- ZIO.succeed(booleanStageCalls)
              invalid           <- validateZIO("not an integer").exit
              callsAfterFailure <- ZIO.succeed(booleanStageCalls)
            } yield assertTrue(
              parsed == Exit.succeed(true),
              callsAfterSuccess == 1,
              invalid == failed(InvalidInteger("not an integer")),
              callsAfterFailure == 1,
            )
          },
          test("selects a length rule for each present value and returns its input") {
            var selections                          = 0
            given Validator[Option[String], String] = labeled("field") {
              required[String].flatMap { value =>
                selections += 1
                if (value.startsWith("#")) minLength(5)
                else minLength(3)
              }
            }

            for {
              missing         <- validateZIO(Option.empty[String]).exit
              afterMissing    <- ZIO.succeed(selections)
              hashTooShort    <- validateZIO[Option[String], String](Some("#aaa")).exit
              afterHashFail   <- ZIO.succeed(selections)
              plainTooShort   <- validateZIO[Option[String], String](Some("aa")).exit
              afterPlainFail  <- ZIO.succeed(selections)
              hashValid       <- validateZIO[Option[String], String](Some("#aaaa")).exit
              afterHashValid  <- ZIO.succeed(selections)
              plainValid      <- validateZIO[Option[String], String](Some("aaa")).exit
              afterPlainValid <- ZIO.succeed(selections)
            } yield assertTrue(
              missing == failed(ValidationFailure.Required, Field("field")),
              afterMissing == 0,
              hashTooShort == failed(ValidationFailure.MinLength(5, inclusive = true), Field("field")),
              afterHashFail == 1,
              plainTooShort == failed(ValidationFailure.MinLength(3, inclusive = true), Field("field")),
              afterPlainFail == 2,
              hashValid == Exit.succeed("#aaaa"),
              afterHashValid == 3,
              plainValid == Exit.succeed("aaa"),
              afterPlainValid == 4,
            )
          },
        ),
      ),
    )
  }
}
