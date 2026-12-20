package org.lemon.advent

import org.scalacheck.{Arbitrary, Gen}

/** A type the numeric lib types are tested with. `min` and `max` are the type's limits, or limits well past `Long`'s for
  * `BigInt`, which has none.
  */
class Num[N](
    val min: N,
    val max: N,
    val toBigInt: N => BigInt,
    val fromBigInt: BigInt => N,
)(using
    val integral: Integral[N],
    val arb: Arbitrary[N],
    val choose: Gen.Choose[N],
)

object Num:
  given Num[Int] = Num(min = Int.MinValue, max = Int.MaxValue, toBigInt = BigInt(_), fromBigInt = _.toInt)
  given Num[Long] = Num(min = Long.MinValue, max = Long.MaxValue, toBigInt = BigInt(_), fromBigInt = _.toLong)
  given Num[BigInt] =
    Num(min = -BigInt(2).pow(100), max = BigInt(2).pow(100), toBigInt = identity, fromBigInt = identity)
