---
paths: ["**/*.scala", "**/*.sbt"]
description: "Collections, performance, tailrec, code organization, PureConfig, and testing conventions"
---
# Code Style

## Collections & Performance

- `Vector` for general-purpose indexed; `List` for prepend-heavy only
- `isEmpty` / `nonEmpty` — never `size == 0` on `List` (O(n))
- `xs.find(p)` not `xs.filter(p).head`; `xs.count(p)` not `xs.filter(p).size`
- `xs.flatMap(f)` not `xs.map(f).flatten`
- `xs.iterator.map(f).filter(g)` avoids intermediate collection allocations
- `xs.iterator.zipWithIndex` not `xs.zipWithIndex` — avoids allocating `(A, Int)` pairs
- `Array[Int]` / `Array[Double]` for hot numeric work (no boxing)
- `BigDecimal` for monetary values — never `Double` or `Float`
- `Int` arithmetic that could overflow → cast to `.toLong` before multiplying
- Bulk-building a collection: use `List.newBuilder` / `ArrayBuffer`, not repeated `:+` (O(n²))
- Annotate tail-recursive helpers `@tailrec`; never leave deep recursion without it
- Mutual recursion is not TCO'd — merge into one function with a discriminator, or trampoline
- `lazy val` on cheap values → plain `val` (synchronized init guard costs more than the value)
- `def f: A => B = ...` hot path → `val f: A => B = ...` (allocates once, not per reference)
- Load-bearing annotations — never remove without understanding the cost:
  - `@tailrec` — compiler stops verifying tail-call form
  - `@specialized` — removes primitive boxing avoidance
  - `@inline final` — can lose JIT inlining

## Code Organization

- **Package names**: concept-based (`sip`, `audio`, `config`, `modem`) — never `util`, `common`, `core`, `io`
- **One top-level type per file**, named after it; bundle sealed hierarchies in one file
- **No** `*Types.scala`, `*Helpers.scala`, `*Utils.scala`
- **Visibility**: `private[pkg]` by default; widen only when a caller requires it
- All public `def`s and `val`s have explicit return types

## PureConfig

```scala
import pureconfig.*
import pureconfig.generic.derivation.default.*

final case class AppConfig(
  host: String,
  port: Int,
  timeout: FiniteDuration
) derives ConfigReader
```

Load at startup: `Resource.eval(IO(ConfigSource.default.loadOrThrow[AppConfig]))`

## Testing

- Extend `CatsEffectSuite` for effectful tests
- Use `ResourceFunFixture` to acquire/release per-test resources
- Never `Await.result` — use munit-cats-effect's native async support

```scala
class MySpec extends CatsEffectSuite {
  test("ref increments") {
    for {
      ref <- Ref.of[IO, Int](0)
      _   <- ref.update(_ + 1)
      v   <- ref.get
    } yield assertEquals(v, 1)
  }
}
```
