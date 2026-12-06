---
paths: "**/*.scala"
description: "cats typeclass usage: traverse, mapN/parMapN, NonEmptyList, EitherT vs IO[Either]"
---
# cats Typeclasses

## `traverse` instead of manual effect loops

Never write a manual fold to sequence effects over a collection when `traverse` expresses it directly.

```scala
// Bad — manual accumulation
def processAll(items: List[Item]): IO[List[Result]] =
  items.foldLeft(IO.pure(List.empty[Result])) { (acc, item) =>
    acc.flatMap(rs => process(item).map(r => rs :+ r))
  }

// Good
def processAll(items: List[Item]): IO[List[Result]] =
  items.traverse(process)
```

`traverse` = `map` + `sequence`. Use it whenever you have `F[A]` and `A => G[B]` and want `G[F[B]]`.

## `mapN` / `parMapN` for independent effects

A `for`-comprehension implies each step depends on the previous. When bindings are independent, use `mapN` (sequential) or `parMapN` (concurrent).

```scala
// Bad — sequential for no reason; reader infers false dependency
for {
  a <- fetchA
  b <- fetchB  // doesn't use a
} yield (a, b)

// Good — explicit independence, runs concurrently
(fetchA, fetchB).parMapN((a, b) => (a, b))
```

Flag `for`-comprehensions where later bindings don't reference earlier ones.

## `NonEmptyList` / `NonEmptyChain` for guaranteed non-empty

Encode "at least one element" in the type rather than defending at runtime.

```scala
// Bad — List can be empty; callers must guard
def validate(rules: List[Rule]): Either[String, Result] = ...

// Good — compiler enforces the invariant
import cats.data.NonEmptyList
def validate(rules: NonEmptyList[Rule]): Either[String, Result] = ...
```

## `EitherT[IO, E, A]` vs `IO[Either[E, A]]`

Use `IO[Either[E, A]]` for shallow chains or single transformations at a boundary.
Use `EitherT[IO, E, A]` for pipelines with multiple sequential Either-returning steps — avoids `.flatMap(IO.fromEither(...))` noise.

```scala
// EitherT for deep pipelines
def registerFlow(req: Request): EitherT[IO, AppError, Response] =
  for {
    input <- EitherT.fromEither[IO](validate(req))
    user  <- EitherT(findUser(input.id))
    _     <- EitherT(checkPermission(user))
  } yield Response.ok(user)
```

Flag deeply nested `flatMap(IO.fromEither(...))` chains as a candidate for `EitherT`.
