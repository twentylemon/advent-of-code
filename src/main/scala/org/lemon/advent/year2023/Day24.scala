package org.lemon.advent.year2023

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import scala.collection.parallel.CollectionConverters.*

private object Day24:

  case class Hail(position: Point3, velocity: Point3)

  def parse(input: String) = input.linesIterator.map {
    case s"$x, $y, $z @ $vx, $vy, $vz" => Hail(
        position = Point3(x.trim.toLong, y.trim.toLong, z.trim.toLong),
        velocity = Point3(vx.trim.toLong, vy.trim.toLong, vz.trim.toLong)
      )
  }.toSeq

  def futureIntersection2d(lhs: Hail, rhs: Hail): Option[(Double, Double)] =
    val (x1, y1) = (BigInt(lhs.position.x), BigInt(lhs.position.y))
    val (x2, y2) = (x1 + lhs.velocity.x, y1 + lhs.velocity.y)
    val (x3, y3) = (BigInt(rhs.position.x), BigInt(rhs.position.y))
    val (x4, y4) = (x3 + rhs.velocity.x, y3 + rhs.velocity.y)

    val denominator = lhs.velocity.xy.cross(rhs.velocity.xy)
    if denominator == 0 then None
    else
      val x = ((x1 * y2 - y1 * x2) * (x3 - x4) - (x1 - x2) * (x3 * y4 - y3 * x4)).doubleValue / denominator.toDouble
      val y = ((x1 * y2 - y1 * x2) * (y3 - y4) - (y1 - y2) * (x3 * y4 - y3 * x4)).doubleValue / denominator.toDouble
      Option.when(
        lhs.velocity.x.sign == (x - x1.doubleValue).sign && lhs.velocity.y.sign == (y - y1.doubleValue).sign &&
          rhs.velocity.x.sign == (x - x3.doubleValue).sign && rhs.velocity.y.sign == (y - y3.doubleValue).sign
      )((x, y))

  def part1(input: String, min: Double = 200000000000000.0, max: Double = 400000000000000.0) =
    val hail = parse(input)
    hail.pairs
      .flatMap(futureIntersection2d)
      .count((x, y) => x >= min && x <= max && y >= min && y <= max)

  def reframe(hail: Hail, velocity: Point3): Hail = hail.copy(velocity = hail.velocity - velocity)
  def reframe(hail: Seq[Hail], velocity: Point3): Seq[Hail] = LazyList.from(hail).map(reframe(_, velocity))

  def round(intersection: (Double, Double)) =
    def round(x: Double) = BigDecimal(x).setScale(0, BigDecimal.RoundingMode.HALF_UP).toBigInt
    (round(intersection._1), round(intersection._2))

  def chuck(stones: Seq[Hail]): Option[(BigInt, BigInt)] =
    val (first, second) = (stones.head, stones.tail.head)
    futureIntersection2d(first, second)
      .map(round)
      .flatMap(intersection =>
        val allAtPoint =
          stones.iterator.drop(2).forall(futureIntersection2d(first, _).map(round).contains(intersection))
        Option.when(allAtPoint)(intersection)
      )

  def t(hail: Hail, intersection: (BigInt, BigInt)) =
    val (x, y) = intersection
    if hail.velocity.x == 0 then (y - hail.position.y) / hail.velocity.y
    else (x - hail.position.x) / hail.velocity.x

  def z(stones: Seq[Hail], intersection: (BigInt, BigInt)): Option[BigInt] =
    def cross(lhs: Hail, rhs: Hail): BigInt =
      val tl = t(lhs, intersection)
      val tr = t(rhs, intersection)
      (tl * lhs.velocity.z + lhs.position.z - (tr * rhs.velocity.z + rhs.position.z)) / (tl - tr)

    val (first, second) = (stones.head, stones.tail.head)
    val at = cross(first, second)
    val allAtPoint = stones.iterator.drop(2).forall(cross(first, _) == at)
    Option.when(allAtPoint)(at)

  def part2(input: String, expand: Int = 1) =
    val hail = parse(input)
    val xRange = expand * hail.map(_.velocity.x).min to expand * hail.map(_.velocity.x).max
    val yRange = expand * hail.map(_.velocity.y).min to expand * hail.map(_.velocity.y).max

    (for vx <- xRange; vy <- yRange yield Point3(vx, vy, 0)).par
      .flatMap(velocity =>
        val stones = reframe(hail, velocity)
        for
          at <- chuck(stones)
          vz <- z(stones, at)
        yield at._1 + at._2 + t(stones.head, at) * (BigInt(stones.head.velocity.z) - vz) + stones.head.position.z
      )
      .head
