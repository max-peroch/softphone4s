---
paths: "**/*.scala"
description: "IOApp entry point pattern and scribe-cats effectful logging"
---
# IOApp & Logging

## IOApp

```scala
object Main extends IOApp.Simple {
  def run: IO[Unit] =
    appResource.use { deps => mainLoop(deps) }
}
```

`IOApp` sets up the runtime, handles `SIGINT`/`SIGTERM` by cancelling the root `IO`, and reports unhandled errors. Use `IOApp.Simple` when no CLI args or custom exit codes are needed; otherwise `IOApp` with `def run(args: List[String]): IO[ExitCode]`.

Never call `unsafeRunSync` except at the `IOApp` boundary or in tests.

## scribe-cats logging

```scala
import scribe.cats.io.*

for {
  _ <- info"Server starting on ${cfg.host}:${cfg.port}"
  _ <- debug"Processing $item"
  _ <- warn"Slow response: ${elapsed}ms"
  _ <- error"Unhandled: $cause"
} yield ()
```

All log calls return `IO[Unit]` — safe in for-comprehensions, no blocking.
