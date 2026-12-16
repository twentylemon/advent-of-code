package org.lemon.advent.lib.geometry

/** A 2d rectangle. `Int` and `Long` rectangles are the generated [[IntRect]] and [[LongRect]].
  * Any other integral type is a [[GenericRect]].
  */
type Rect[N] = N match
  case Int => IntRect
  case Long => LongRect
  case _ => GenericRect[N]
