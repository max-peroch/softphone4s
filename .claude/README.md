# Claude Configuration

## rules/

Loaded automatically when editing matching files. All rules target `**/*.scala`; `scala-3-idioms` and `code-style` also apply to `**/*.sbt`.

| File | Description |
|---|---|
| `scala-3-idioms.md` | Scala 2 → 3 migration: enum, given/using, extension, opaque type, derives, export |
| `type-design.md` | Smart constructors, Validated, sealed/final, typeclass placement, orphan instances |
| `code-hygiene.md` | return in lambdas, ???, null interop, wildcard shadowing, protected, explicit types |
| `cats-io.md` | IO constructors, composing operators, IO.blocking vs IO.delay |
| `cats-errors.md` | Recoverable vs unrecoverable, Either, EitherT, NonFatal, bracketFull |
| `cats-resource.md` | Resource.make, composition, lifecycle patterns |
| `cats-concurrency.md` | parMapN, parTraverse, fibers, Supervisor, uncancelable |
| `cats-state.md` | Ref, Deferred, Queue, Topic, Channel, Semaphore |
| `cats-typeclasses.md` | traverse, mapN/parMapN, NonEmptyList, EitherT vs IO[Either] |
| `cats-app.md` | IOApp entry point, scribe-cats logging |
| `fs2-streams.md` | Stream construction, transforms, compile, Channel, Pipe |
| `code-style.md` | Collections, performance, tailrec, code organization, PureConfig, testing |
| `anti-patterns.md` | Never-do table of banned patterns and their replacements |

## skills/

Invoked on demand via `/scala-audit`.

| File | Description |
|---|---|
| `scala-audit.md` | Structured code review: walks all rule files, produces severity-tagged findings |
