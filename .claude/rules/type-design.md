---
paths: "**/*.scala"
description: "Type design: smart constructors, Validated, sealed/final, typeclass placement, orphan instances"
---
# Type Design

## Smart constructors

A `case class` with a public constructor allows invalid values anywhere. Use `private` constructor + companion `apply` returning `Either` or `Option`.

```scala
// Bad — anyone can construct Email("not-an-email")
case class Email(value: String)

// Good
final class Email private (val value: String)
object Email {
  def apply(s: String): Either[String, Email] =
    if (s.contains("@")) Right(new Email(s.trim))
    else Left(s"Invalid email: $s")
}
```

Prefer `final class` over `case class` when the invariant must hold — `case class` `copy` is still public and bypasses validation.

## `Validated` / `ValidatedNel` for accumulating errors

`Either` short-circuits on the first failure. Use `cats.data.Validated` when validating independent fields to collect all errors at once.

```scala
import cats.data.{Validated, ValidatedNel}
import cats.syntax.all.*

def validate(name: String, email: String): ValidatedNel[String, User] =
  (
    Validated.condNel(name.nonEmpty, name, "name required"),
    Email(email).toValidatedNel
  ).mapN(User.apply)
```

Use `Validated` for: form validation, config parsing, batch input.
Use `Either` for: sequential steps where step N depends on step N−1.

## `sealed` on all ADT hierarchies

Every `trait` or `abstract class` used as a sum type must be `sealed`. Without it the compiler cannot check exhaustiveness and external code can add cases.

```scala
// Bad — open, no exhaustiveness check
trait Shape
// Good
sealed trait Shape
```

## `final` on case classes

Without `final` the JIT cannot devirtualize dispatch and inline calls.

```scala
final case class Point(x: Double, y: Double)

@inline final def clamp(v: Int, lo: Int, hi: Int): Int =
  if (v < lo) lo else if (v > hi) hi else v
```

Flag case classes lacking `final` unless explicitly designed as base types.

## Typeclass instance placement

Instances defined outside the companion object require explicit imports and risk ambiguous resolution.

```scala
// Bad — callers must import manually
object ShowInstances { given Show[User] = ... }

// Good — always in implicit scope
object User { given Show[User] = ... }
```

## Orphan instances

Defining an instance for a type you don't own (neither the type nor the typeclass is yours) breaks coherence.

```scala
// Bad — own neither String nor Show
given Show[String] = s => s"'$s'"

// Good — wrap in a newtype you own
opaque type QuotedString = String
object QuotedString { given Show[QuotedString] = s => s"'$s'" }
```
