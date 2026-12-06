---
paths: "**/*.scala"
description: "Never-do table: banned Scala patterns and their correct replacements"
---
# Anti-Patterns — Never Do

| Bad | Good |
|---|---|
| `isInstanceOf` / `asInstanceOf` | pattern match |
| `Option.get`, `Try.get`, `.head` on unknown list | `fold`, `getOrElse`, `IO.fromOption` |
| `throw` for recoverable failures | `Either[E, A]` |
| `throw` inside `IO { }` / `IO.blocking { }` | `IO.raiseError(domainError)` |
| Nested `.flatMap` chains | `for`-comprehension |
| `Await.result` outside tests | native `IO` |
| `ExecutionContext.Implicits.global` | `IO.blocking` or explicit EC |
| `case class A extends case class B` | composition |
| `Boolean` flag parameters | `enum` with named cases |
| `Seq[A]` return type | `List[A]` or `Vector[A]` |
| `var` at class level | `Ref[IO, A]` |
| `Future[Either[E, A]]` | `IO[Either[E, A]]` or `EitherT[IO, E, A]` |
| `Thread.sleep` | `IO.sleep` |
| `IO.delay(blockingCall())` | `IO.blocking(blockingCall())` |
| `fiber.start.void` | `Supervisor[IO]` or join/cancel |
| `lazy val` on cheap values | plain `val` |
| `xs.size == 0` on List | `xs.isEmpty` |
| Deep non-tail recursion | `@tailrec` accumulator or `cats.Eval` |
| `Double`/`Float` for money | `BigDecimal` |
| `null` from Java without wrapping | `Option(javaValue)` |
| `return` inside a lambda | restructure with `find`/`fold`/`match` |
| `???` in production code | implement it |
| `for` comprehension when effects are independent | `parMapN` / `parTraverse` |
