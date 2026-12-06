---
paths: "**/*.scala"
description: "Resource.make for safe acquire/release; composition and lifecycle patterns"
---
# Resource Management

`Resource[IO, A]` guarantees release even on error or cancellation. Always use it for anything that needs cleanup.

```scala
// Explicit acquire/release
val conn: Resource[IO, Connection] =
  Resource.make(IO(open()))(c => IO(c.close()))

// AutoCloseable shorthand
val file: Resource[IO, InputStream] =
  Resource.fromAutoCloseable(IO(new FileInputStream(path)))

// Lift IO with no cleanup (config, pure values)
val cfg: Resource[IO, Config] =
  Resource.eval(IO(ConfigSource.default.loadOrThrow[AppConfig]))

// Compose — released in reverse acquisition order
val deps: Resource[IO, AppDeps] =
  for {
    cfg   <- Resource.eval(IO(ConfigSource.default.loadOrThrow[AppConfig]))
    db    <- Database.make(cfg.db)
    cache <- Cache.make(cfg.cache)
  } yield AppDeps(cfg, db, cache)

deps.use { d => runApp(d) }   // release on scope exit
deps.useForever               // run until cancelled (IOApp root)
```

**Never** substitute `io.guarantee(cleanup)` for `Resource.make` — it does not protect against cancellation during acquisition.
