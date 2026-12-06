---
paths: "**/*.scala"
description: "Code hygiene: return in lambdas, ???, null interop, wildcard shadowing, protected, explicit types"
---
# Code Hygiene

## `return` keyword

`return` inside a lambda throws `NonLocalReturnControl`, silently escaping the enclosing method with the wrong value. It is never needed in idiomatic Scala.

```scala
// Bad — throws NonLocalReturnControl, doesn't return from foreach
def firstEven(xs: List[Int]): Option[Int] = {
  xs.foreach { x => if (x % 2 == 0) return Some(x) }
  None
}

// Good
def firstEven(xs: List[Int]): Option[Int] = xs.find(_ % 2 == 0)
```

## `???` in production code

`???` throws `NotImplementedError` at runtime. Only acceptable in stubs and `abstract` declarations.

## `null` from Java interop

Convert `null` at the Java boundary — never let it propagate into Scala code.

```scala
// Bad
val name: String = javaService.getName()  // may be null

// Good
val name: Option[String] = Option(javaService.getName())
```

## Wildcard import shadowing

Two wildcard imports in the same scope can silently shadow each other. The last import wins. Flag `java.util.*` alongside Scala collection imports — `java.util.List` shadows `scala.List`.

## `protected` visibility

In FP-style Scala `protected` is almost always wrong. It leaks implementation details to subclasses and conflicts with composition-over-inheritance. Use `private` or `private[pkg]` instead. Only acceptable when a type is explicitly designed as an extension point.

## Missing explicit return types on public API

Without explicit return types, inferred types leak implementation details and can widen silently on refactor.

```scala
// Bad — return type inferred, drifts with implementation
def users = db.query[User](...)

// Good
def users: IO[List[User]] = db.query[User](...)
```

All public `def`s and `val`s must have explicit type annotations.
