package org.lemon.advent.lib

import scala.annotation.StaticAnnotation

/** Has the build write a copy of a generic class for each listed type, with primitive fields and arithmetic. This walks
  * through how the lib's `Point` uses it, one step at a time.
  *
  * === The starting point ===
  * An ordinary generic class and its companion:
  * {{{
  * case class Point[N: Integral](x: N, y: N):
  *   def shiftUp(n: N): Point[N] = copy(y = y - n)
  *   def +(rhs: Point[N]): Point[N] = Point(x + rhs.x, y + rhs.y)
  *
  * object Point:
  *   given [N: Integral]: Ordering[Point[N]] = Ordering.by[Point[N], N](_.x).orElseBy(_.y)
  *   def origin[N: Integral]: Point[N] = Point(`0`, `0`)
  * }}}
  * A `Point[Int]` boxes its fields, and `+` goes through `Integral[Int]`.
  *
  * === 1. Mark the type parameter ===
  * The class becomes a template. It's renamed `GenericPoint`, it and its companion are made private, and `N` lists the
  * types to copy it to. In the template:
  * {{{
  * private case class GenericPoint[@specialize(Int, Long) N: Integral](x: N, y: N):
  *   def shiftUp(n: N): Point[N] = copy(y = y - n)
  *   def +(rhs: Point[N]): Point[N] = Point(x + rhs.x, y + rhs.y)
  * }}}
  * The build generates a private copy for each listed type, with `N` replaced. `IntPoint`:
  * {{{
  * private case class IntPoint(x: Int, y: Int):
  *   def shiftUp(n: Int): Point[Int] = copy(y = y - n)
  *   def +(rhs: Point[Int]): Point[Int] = Point(x + rhs.x, y + rhs.y)
  * }}}
  * It also generates a public `Point` in place of the old class. The type `Point[N]` is the copy for `N`, simplified:
  * {{{
  * type Point[N] = N match
  *   case Int => IntPoint
  *   case Long => LongPoint
  *   case _ => GenericPoint[N]
  * }}}
  * The object `Point` has the companion's methods for each copy, so `Point(1, 2)` makes an `IntPoint`, and
  * `Point.origin[Long]` a `LongPoint`. Callers keep writing `Point[Int]` and `Point(x, y)`.
  *
  * The template's signatures keep using `Point[N]`, so the copies' methods take and return their own public type.
  * Every public method declares its result type, because the build copies signatures and doesn't infer them.
  *
  * === 2. Extend `PointOps[N]` ===
  * Code with an abstract `N` can't tell which class a `Point[N]` is, so it can't call `x` or `+` on one. The build
  * generates a trait with the template's fields and public methods, and the template extends it. In the template:
  * {{{
  * private case class GenericPoint[@specialize(Int, Long) N: Integral](x: N, y: N) extends PointOps[N]:
  * }}}
  * The build generates the trait, and bounds `Point[N]` by it. Abridged:
  * {{{
  * trait PointOps[N]:
  *   def x: N
  *   def y: N
  *   def +(rhs: Point[N]): Point[N]
  *
  * type Point[N] <: PointOps[N] = N match ...
  * }}}
  *
  * === 3. Convert the template to `Point[N]` ===
  * In the template, `copy(y = y - n)` is a `GenericPoint[N]`, but `shiftUp` returns a `Point[N]`. A `GenericPoint`
  * only ever exists for types other than `Int` and `Long`, where `Point[N]` is `GenericPoint[N]`. The compiler can't
  * see that for an abstract `N`, so the companion converts one to the other. In the template:
  * {{{
  * private object GenericPoint:
  *   given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]] // specialize: template
  * }}}
  * The copies don't need it, since an `IntPoint` already is a `Point[Int]`. The comment `// specialize: template` at
  * the end of the line leaves the line out of the copies.
  *
  * === 4. Write numbers for every copy ===
  * The copies need `0` for `Int` and `0L` for `Long`. The template writes the lib's `` `0` `` and `` `1` ``, and
  * `fromInt[N](n)` for other numbers. In the template:
  * {{{
  * private object GenericPoint:
  *   def origin[N: Integral]: Point[N] = GenericPoint(`0`, `0`)
  * }}}
  * The build generates:
  * {{{
  * def origin: Point[Int] = IntPoint(0, 0) // in IntPoint
  * def origin: Point[Long] = LongPoint(0L, 0L) // in LongPoint
  * }}}
  *
  * === 5. The companion ===
  * The companion's methods declare `[N: Integral]`, as `origin` does. The object `Point` gets each of them, and picks
  * the copy by `N`. Its givens and extensions, such as the `Ordering`, go to `PointOps`'s companion, once per copy,
  * where the compiler finds them for a `Point[Int]` or a `Point[Long]`.
  *
  * === 6. Code for some copies only ===
  * A line ending in `// specialize: override [Int]` gets `override` in the listed copies. `Interval` needs it, because
  * its `Int` copy's `take` overrides `Iterable`'s `take(n: Int)`, and its `Long` copy's doesn't. In the template:
  * {{{
  * def take(n: N): Interval[N] = slice(`0`, n) // specialize: override [Int]
  * }}}
  * The build generates:
  * {{{
  * override def take(n: Int): Interval[Int] = slice(0, n) // in IntInterval
  * def take(n: Long): Interval[Long] = slice(0L, n) // in LongInterval
  * }}}
  *
  * A block of commented-out code opened by `// specialize: [Int]` is uncommented in the listed copies, and left out of
  * the others. It ends at the next block or at `// specialize: end`. In the template:
  * {{{
  * override def hashCode: Int =
  *   // specialize: [Int]
  *   // x * 0x9e3779b9 + y
  *   // specialize: [Long]
  *   // scala.runtime.Statics.longHash(x) * 0x9e3779b9 + scala.runtime.Statics.longHash(y)
  *   // specialize: end
  *   x.## * 0x9e3779b9 + y.## // specialize: template
  * }}}
  * The build generates:
  * {{{
  * override def hashCode: Int = // in IntPoint
  *   x * 0x9e3779b9 + y
  *
  * override def hashCode: Int = // in LongPoint
  *   scala.runtime.Statics.longHash(x) * 0x9e3779b9 + scala.runtime.Statics.longHash(y)
  * }}}
  *
  * The generator is in `project/specialize`.
  */
private class specialize(types: Specializable*) extends StaticAnnotation
