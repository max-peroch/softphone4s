---
paths: "**/*.scala"
description: "IO constructors, composing operators, and the IO.blocking vs IO.delay rule"
---
# IO

## Constructors
```scala
IO.pure(a)              // already-evaluated pure value
IO.delay(expr)          // suspend synchronous, non-blocking computation
IO.blocking(expr)       // blocking JVM call — shifts to blocking pool
IO.interruptible(expr)  // blocking + cancellable
IO.raiseError(e)        // raise a Throwable
IO.unit                 // IO[Unit]
IO.never                // never completes (e.g. keep-alive loop)
IO.sleep(duration)      // semantic delay — never Thread.sleep

IO.fromEither(either)   // Left → raiseError; Right → pure
IO.fromOption(opt, e)   // None → raiseError(e); Some → pure
IO.fromTry(t)           // Failure → raiseError; Success → pure
```

**Critical**: use `IO.blocking` (not `IO.delay`) for any call that blocks a thread — JDBC, file I/O, external processes. `IO.delay` runs on the compute pool and will starve it.

## For-comprehensions over flatMap chains

Prefer `for`-comprehensions over nested `.flatMap` calls for any chain of two or more steps. Reserve `.flatMap` for single-step transforms where a for-comp would add noise.

```scala
// Bad — nested flatMap, hard to follow
IO(getLine(info)).flatMap {
  case tdl: TargetDataLine => IO { tdl.open(fmt); tdl.start() }.as(tdl)
  case other               => IO.raiseError(AudioError.UnexpectedLineType(...))
}

// Good — for-comprehension, each step visible
for {
  raw <- IO(getLine(info))
  tdl <- raw match {
    case tdl: TargetDataLine => IO.pure(tdl)
    case other               => IO.raiseError[TargetDataLine](AudioError.UnexpectedLineType(...))
  }
  _ <- IO { tdl.open(fmt); tdl.start() }
} yield tdl
```

## Composing
```scala
io.map(f)
io.flatMap(a => IO(...))
io.as(b)                         // replace result with b
io.void                          // discard result, IO[Unit]
io >> io2                        // sequence, discard left result
io <* io2                        // run both, keep left result
io.guarantee(finalizer)          // finalizer always runs
io.guaranteeCase(oc => ...)      // inspect Outcome (succeeded/errored/cancelled)
io.attempt                       // IO[Either[Throwable, A]] — never raises
io.handleError(e => fallback)    // recover with a pure value
io.handleErrorWith(e => IO(...)) // recover with another IO
io.adaptError { case e: X => Y } // remap/narrow the error type
io.onError(e => log(e))          // side-effect on error, re-raise
io.redeem(e => ..., a => ...)    // fold both paths, pure result
io.redeemWith(e => IO(...), a => IO(...))
```
