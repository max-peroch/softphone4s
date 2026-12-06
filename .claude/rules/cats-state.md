---
paths: "**/*.scala"
description: "Shared state primitives: Ref, Deferred, Queue, Topic, Channel, Semaphore"
---
# Shared State

```scala
// Ref — atomic mutable cell (compare-and-set; never do IO inside update)
Ref.of[IO, Int](0).flatMap { ref =>
  ref.update(_ + 1)              // atomic update
  ref.modify(n => (n + 1, n))   // update + return derived value
  ref.get                        // read
}

// Deferred — one-shot promise; get suspends fiber until complete is called
Deferred[IO, Result].flatMap { d =>
  (compute >>= d.complete).start >> d.get
}

// Queue — one consumer per item
cats.effect.std.Queue.unbounded[IO, Job]   // or .bounded(n) / .dropping(n)

// Topic — broadcast; every subscriber gets every item
fs2.Topic[IO, Event]

// Channel — push items into a Stream from outside
fs2.concurrent.Channel.unbounded[IO, A]

// Semaphore — limit concurrent access
cats.effect.std.Semaphore[IO](10).flatMap { sem =>
  xs.parTraverse(x => sem.permit.surround(process(x)))
}
```

| Need | Use |
|---|---|
| Shared mutable value | `Ref[IO, A]` |
| One-shot signal/result | `Deferred[IO, A]` |
| Work queue (one consumer) | `cats.effect.std.Queue` |
| Broadcast (all consumers) | `fs2.Topic` |
| Push to stream | `fs2.concurrent.Channel` |
| Limit concurrency count | `cats.effect.std.Semaphore` |
| Background tasks scoped to lifetime | `Supervisor[IO]` |
