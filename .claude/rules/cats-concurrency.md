---
paths: "**/*.scala"
description: "cats-effect concurrency: parMapN, parTraverse, fibers, Supervisor, uncancelable"
---
# Concurrency

Prefer high-level combinators over raw fibers:

```scala
IO.both(taskA, taskB)                   // IO[(A, B)] — both must succeed
IO.race(taskA, taskB)                   // IO[Either[A, B]] — loser is cancelled
(taskA, taskB).parMapN((a, b) => ...)   // combine two independent effects
xs.parTraverse(process)                 // IO[List[B]] — parallel, unbounded
xs.parTraverseN(10)(fetch)              // IO[List[B]] — parallel, bounded
List(io1, io2).parSequence              // IO[List[A]]
```

Use `parMapN` / `parTraverse` whenever effects are **independent** — a sequential `for`-comprehension implies each step depends on the previous.

## Manual fibers — always join or cancel
```scala
for {
  fiber  <- longTask.start
  _      <- doOtherWork
  result <- fiber.joinWithNever   // suspends until done; propagates error
} yield result

// Don't need the result:
for {
  fiber <- background.start
  _     <- doWork
  _     <- fiber.cancel           // cancels + waits for finalizers
} yield ()
```

**Never** `task.start.void` — orphaned fiber. For background tasks scoped to a lifetime, use `Supervisor`:

```scala
Supervisor[IO](await = true).use { sv =>
  sv.supervise(backgroundTask) >> mainWork
  // backgroundTask is auto-cancelled when Supervisor resource closes
}
```

## Protect critical sections
```scala
IO.uncancelable { poll =>
  acquire.flatMap { r =>
    poll(use(r)).guarantee(IO(r.close()))
    // poll re-enables cancellation for the use phase
  }
}
```
