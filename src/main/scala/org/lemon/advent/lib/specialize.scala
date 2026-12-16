package org.lemon.advent.lib

import scala.annotation.StaticAnnotation

/** Has the build copy a `GenericX` class for each listed type, as `IntX`, `LongX`, and so on, with the annotated
  * type parameter replaced by that type.
  */
private class specialize(types: Specializable*) extends StaticAnnotation
