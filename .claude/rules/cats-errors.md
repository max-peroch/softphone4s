---
paths: "**/*.scala"
description: "Error handling: recoverable vs unrecoverable, Either, EitherT, NonFatal, bracketFull"
---
# Error Handling

**Recoverable failures** → return `Either[E, A]`; lift into `IO` with `IO.fromEither`. The caller sees the failure in the type and decides what to do.

**Unrecoverable failures** → let `IO` raise; `IOApp` reports and terminates.

```scala
// Recoverable
def findUser(id: UserId): IO[Either[AppError, User]] =
  db.find(id).map(_.toRight(AppError.NotFound(id.toString)))

// Deep chain of Either-returning steps — use EitherT to avoid flatMap(IO.fromEither) noise
def registerFlow(req: Request): EitherT[IO, AppError, Response] =
  for {
    input <- EitherT.fromEither[IO](validate(req))
    user  <- EitherT(findUser(input.id))
    _     <- EitherT(checkPermission(user))
  } yield Response.ok(user)
```

Model domain errors as a sealed `enum`, not `Throwable` subclasses:
```scala
enum AppError {
  case NotFound(what: String)
  case InvalidInput(msg: String)
  case Conflict(msg: String)
  case Unauthorized
}
```

Never `throw` inside an `IO` block even though the exception is captured — use `IO.raiseError` so the error path is explicit in the type:
```scala
// Bad — throw is silently captured, error path invisible
IO { mixer.getLine(info) match {
  case tdl: TargetDataLine => tdl
  case other => throw AudioError.UnexpectedLineType(...)
}}

// Good — pattern match yields IO, error path is typed
IO(mixer.getLine(info)).flatMap {
  case tdl: TargetDataLine => IO.pure(tdl)
  case other => IO.raiseError(AudioError.UnexpectedLineType(...))
}

// Better — use a for-comprehension when steps chain
for {
  raw <- IO(mixer.getLine(info))
  tdl <- raw match {
    case tdl: TargetDataLine => IO.pure(tdl)
    case other => IO.raiseError[TargetDataLine](AudioError.UnexpectedLineType(...))
  }
  _ <- IO { tdl.open(fmt); tdl.start() }
} yield tdl
```

At Java/library boundaries, convert exceptions with `NonFatal` — never `catch { case _: Throwable => }`:
```scala
IO.delay(javaCall()).handleErrorWith {
  case NonFatal(e) => IO.raiseError(AppError.ExternalFailure(e.getMessage))
}
```

When you need to inspect the outcome (commit vs rollback pattern):
```scala
IO.bracketFull(IO(open())) { r =>
  use(r)
} { (r, outcome) =>
  outcome match {
    case Outcome.Succeeded(_) => IO(r.commit())
    case _                    => IO(r.rollback())
  }
}
```
