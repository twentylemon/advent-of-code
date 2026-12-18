package org.lemon.advent

import org.scalacheck.Arbitrary

/** A type the `@specialize` lib types are tested with. `copy` prefixes the generated class its values build. */
class Num[N](val copy: String, val min: Option[N], val toBigInt: N => BigInt)(using
    val integral: Integral[N],
    val arbitrary: Arbitrary[N],
)

object Num:
  given Num[Int] = Num(copy = "Int", min = Some(Int.MinValue), toBigInt = BigInt(_))
  given Num[Long] = Num(copy = "Long", min = Some(Long.MinValue), toBigInt = BigInt(_))
  given Num[BigInt] = Num(copy = "Generic", min = None, toBigInt = identity)
