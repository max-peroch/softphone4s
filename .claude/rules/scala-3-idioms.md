---
paths: ["**/*.scala", "**/*.sbt"]
description: "Scala 2 → 3 migration: enum, given/using, extension, opaque type, derives, export"
---
# Scala 3 Idioms — Always Prefer

| Scala 2 form | Scala 3 replacement |
|---|---|
| `sealed trait T; case object A extends T` | `enum T { case A, B }` |
| `implicit val`/`implicit def` typeclass | `given`/`using` |
| `implicit class Ops(val x: X) extends AnyVal` | `extension (x: X) def op ...` |
| `final case class Id(value: Long) extends AnyVal` | `opaque type Id = Long` inside companion |
| `object Foo { implicit val show = ... }` boilerplate | `case class Foo(...) derives Show, Eq` |
| `package object utils { ... }` | top-level definitions |
| Hand-written forwarder methods | `export member.{method1, method2}` |
| `object App extends App` | `@main def app(): Unit = ...` |

`opaque type` erases to the underlying JVM type — zero runtime cost. Opaque types do not inherit the underlying type's methods; add them via `extension`.

`derives` requires the library to provide a `derived` method. This project supports it via cats, pureconfig-generic-scala3.
