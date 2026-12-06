---
name: scala-audit
description: "Structured Scala code review: walks all rule files and produces severity-tagged findings with original/proposed snippets"
---
# Scala Code Audit

Review the provided Scala code and produce structured findings. Apply every rule from `.claude/rules/` — they are the authoritative source. This skill defines the procedure and output format only.

## When to activate

- "review my Scala", "audit this file", "find anti-patterns", "make this idiomatic"
- Pasted Scala code with improvement/cleanup intent
- Before a PR or refactor

## Output format per finding

**Title** | **Severity** (high / medium / low) | **Location** (file:line if known)

```scala
// Original
```

```scala
// Proposed
```

**Rationale** — why this matters (cite the relevant rule file).
**Performance** — `equivalent` / `improved` / `needs-benchmark` / `regression` with reasoning.
**Caveats** — semantic changes, cross-build concerns, or library constraints.

One finding per concern. Do not bundle unrelated changes.

---

## Checklist — what to look for

Work through each rule file in order. For each, flag violations as findings.

| Rule file | What to check |
|---|---|
| `scala-3-idioms.md` | Scala 2 constructs that have a Scala 3 replacement |
| `type-design.md` | Missing smart constructors, `Validated` vs `Either`, unsealed hierarchies, non-`final` case classes, misplaced or orphan typeclass instances |
| `code-hygiene.md` | `return` in lambdas, `???` in production, unguarded Java `null`, wildcard shadowing, `protected`, missing explicit return types |
| `cats-io.md` | `IO.delay` on blocking calls, missing `IO.blocking` |
| `cats-errors.md` | `throw` for recoverable failures, missing `NonFatal` at boundaries, deep `flatMap(IO.fromEither)` chains |
| `cats-resource.md` | `guarantee` used instead of `Resource.make` |
| `cats-concurrency.md` | `fiber.start.void`, sequential `for` for independent effects, missing `Supervisor` for background tasks |
| `cats-state.md` | `var` at class level, raw `AtomicReference`, IO inside `Ref.update` |
| `cats-typeclasses.md` | Manual effect loops replaceable by `traverse`, false sequential `for`, missing `NonEmptyList`, deep `EitherT` candidates |
| `fs2-streams.md` | Missing `Stream.resource` for lifecycle, missing `Pipe` abstraction for reused transforms |
| `code-style.md` | Collection API smells, `@tailrec` missing, `lazy val` on cheap values, `def` vs `val` for hot function values, load-bearing annotation removal, `BigDecimal` / `Int` overflow |
| `anti-patterns.md` | Any entry in the never-do table |

---

## Severity guide

- **high** — correctness risk, runtime exception, data loss, or resource leak
- **medium** — API contract broken, significant performance regression, serious idiom violation
- **low** — style improvement, minor allocation saving, Scala 3 migration opportunity
