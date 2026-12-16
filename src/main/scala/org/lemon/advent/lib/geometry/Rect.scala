package org.lemon.advent.lib.geometry

/** A 2d rectangle with generic integral bounds.
  * @tparam N the numeric type for coordinates
  */
type Rect[N] = N match
  case Int => IntRect
  case Long => LongRect
  case _ => GenericRect[N]
