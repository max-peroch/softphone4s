---
paths: "**/*.scala"
description: "fs2 Stream construction, transforms, compile, Channel, and Pipe patterns"
---
# fs2 Streams

## Constructing
```scala
Stream.emit(a)                   // single element
Stream.emits(list)               // from collection
Stream.eval(io)                  // from IO[A] — emits one element
Stream.exec(io)                  // from IO[Unit] — emits nothing, runs effect
Stream.resource(res)             // from Resource; releases on stream end
Stream.repeatEval(io)            // repeat io forever, emit each result
Stream.awakeEvery[IO](1.second)  // emit Unit on interval
```

## Transforming
```scala
stream.map(f)
stream.evalMap(a => IO(...))         // effectful map, sequential
stream.parEvalMap(n)(a => IO(...))   // effectful map, up to n concurrent
stream.evalTap(a => log(a))          // side-effect, pass element through
stream.filter(pred)
stream.take(n) / stream.takeWhile(pred)
stream.through(pipe)                 // apply a Pipe[IO, A, B]
stream1.merge(stream2)               // interleave (non-deterministic order)
stream1.zip(stream2)                 // pair elements
Stream.parJoinN(10)(streamOfStreams) // bounded fan-in
```

## Running
```scala
stream.compile.toList     // IO[List[A]]
stream.compile.drain      // IO[Unit]
stream.compile.last       // IO[Option[A]]
stream.compile.count      // IO[Long]
stream.compile.fold(z)(f) // IO[B]
```

## Channel — push into a stream from outside
```scala
Channel.unbounded[IO, Event].flatMap { ch =>
  val producer = events.traverse_(e => ch.send(e)) >> ch.close
  val consumer = ch.stream.through(processEvents).compile.drain
  producer.both(consumer).void
}
```

## Resource + Stream (standard pattern in this project)
```scala
def run(cfg: Config): Stream[IO, Unit] =
  Stream.resource(SomeResource.make(cfg)).flatMap { r =>
    Stream.repeatEval(r.poll).evalMap(handleEvent)
  }
```

The resource is acquired once when the stream starts and released when it ends — normally, on error, or on cancellation.

## Pipes
A `Pipe[IO, A, B]` is `Stream[IO, A] => Stream[IO, B]`. Define reusable transforms as named pipes:
```scala
val parseLines: Pipe[IO, String, Event] =
  _.evalMap(line => IO(Event.parse(line)))

rawStream.through(parseLines)
```
