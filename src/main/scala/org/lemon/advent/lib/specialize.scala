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
  *
  * object PointOps:
  *   private[geometry] given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]]
  * }}}
  * The conversion is for the template's own code. There, `copy(y = y - n)` is a `GenericPoint[N]`, and `shiftUp`
  * returns a `Point[N]`. A `GenericPoint` only ever exists for types other than `Int` and `Long`, where `Point[N]` is
  * `GenericPoint[N]`, but the compiler can't see that for an abstract `N`.
  *
  * A private field stays out of `PointOps[N]`, and the object `Point` has no `unapply` then. To reach another
  * instance's private members, the template types it as its own class, `GenericPoint[N]`, which is `IntPoint` in the
  * `Int` copy.
  *
  * === 3. Write numbers for every copy ===
  * The copies need `0` for `Int` and `0L` for `Long`. The template writes the lib's `` `0` `` and `` `1` ``, and
  * `fromInt[N](n)` for other numbers. In the template:
  * {{{
  * private object GenericPoint:
  *   def origin[N: Integral]: Point[N] = Point(`0`, `0`)
  * }}}
  * The build generates:
  * {{{
  * def origin: Point[Int] = Point(0, 0) // in IntPoint
  * def origin: Point[Long] = Point(0L, 0L) // in LongPoint
  * }}}
  *
  * === 4. The companion ===
  * The companion's methods declare `[N: Integral]`, as `origin` does. The object `Point` gets each of them, and picks
  * the copy by `N`. Its givens and extensions, such as the `Ordering`, go to the copies' companions, and `PointOps`'s
  * companion picks one by `N` in the same way. The compiler finds them there for a `Point` of any type.
  *
  * === 5. Code for some copies only ===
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
  * the others. The code after `// specialize: else` is for the template and the rest of the copies, so it isn't
  * commented out. `// specialize: end` closes the block. In the template:
  * {{{
  * override def hashCode: Int =
  *   // specialize: [Int]
  *   // x * 0x9e3779b9 + y
  *   // specialize: else
  *   x.## * 0x9e3779b9 + y.##
  *   // specialize: end
  * }}}
  * The build generates:
  * {{{
  * override def hashCode: Int = // in IntPoint
  *   x * 0x9e3779b9 + y
  *
  * override def hashCode: Int = // in LongPoint
  *   x.## * 0x9e3779b9 + y.##
  * }}}
  *
  * The generator is in `project/specialize`.
  */
private class specialize(types: Specializable*) extends StaticAnnotation
