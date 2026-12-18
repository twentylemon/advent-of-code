package org.lemon.advent.lib

import scala.annotation.StaticAnnotation

/** Marks the type parameter of a template class `GenericX` for the build to copy the class to each listed type:
  * `@specialize(Int, Long)` generates the private classes `IntX` and `LongX`, whose fields and arithmetic are
  * primitive. Callers use the public types the build generates with them, in `X.scala`:
  *   - the match type `X[N]`, which is `IntX` for `Int`, `LongX` for `Long`, and the template for other types;
  *   - the object `X`, with an overload of each of the template's constructors for each copy, an `inline` one for
  *     any `N`, and `unapply`;
  *   - the trait `XOps[N]`, with the members available for any `N`, and in its companion the givens and extensions.
  *
  * A template reads like the class it replaces:
  * {{{
  * private object GenericPoint:
  *   given [N]: Conversion[GenericPoint[N], Point[N]] = _.asInstanceOf[Point[N]] // specialize: template
  *   def origin[N: Integral]: Point[N] = GenericPoint(`0`, `0`)
  *
  * private case class GenericPoint[@specialize(Int, Long) N: Integral](x: N, y: N) extends PointOps[N]:
  *   def +(rhs: Point[N]): Point[N] = Point(x + rhs.x, y + rhs.y)
  * }}}
  *   - the class and its companion are private, and the class extends `XOps[N]`;
  *   - signatures use the public types, such as `Point[N]`, and the companion converts the class to its public type;
  *   - the companion's methods declare `[N: Integral]`, and every public method declares its result type;
  *   - literals are backticked, such as `` `0` ``, and other constants are `fromInt[N](n)`, so the copies get `0` and
  *     `0L`.
  *
  * Comments mark code for some copies only, listing them by type:
  *   - a line ending in `// specialize: override [Int]` gets `override` in the listed copies;
  *   - a block of commented-out code opened by `// specialize: [Long]` and closed by `// specialize: end` is
  *     uncommented in the listed copies;
  *   - a line ending in `// specialize: template` is left out of the copies.
  *
  * The generator is in `project/specialize`.
  */
private class specialize(types: Specializable*) extends StaticAnnotation
