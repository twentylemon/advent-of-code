package org.lemon.advent.lib.geometry

/** A 2d rectangle with generic integral bounds.
  * @tparam N the numeric type for coordinates
  */
type Rect[N] <: RectOps[N] = N match
  case Int => IntRect & RectOps[N]
  case Long => LongRect & RectOps[N]
  case _ => GenericRect[N]
