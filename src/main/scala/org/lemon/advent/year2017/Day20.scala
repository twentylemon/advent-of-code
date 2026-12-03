package org.lemon.advent.year2017

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import scala.collection.immutable.TreeMap
import scala.math.Ordering.Implicits.seqOrdering

private object Day20:

  case class Particle(p: Point3[Long], v: Point3[Long], a: Point3[Long]):
    def position(t: Long) = p + v * t + a * (t * (t + 1) / 2)

    def -(rhs: Particle) = Particle(p - rhs.p, v - rhs.v, a - rhs.a)

    def polynomials = Seq((p.x, v.x, a.x), (p.y, v.y, a.y), (p.z, v.z, a.z))
      .map((p, v, a) => Seq(a, 2 * v + a, 2 * p))

    def longTermDistance = polynomials
      .map(coeffs => if coeffs.find(_ != 0).exists(_ < 0) then coeffs.map(-_) else coeffs)
      .transpose
      .map(_.sum)

  def parse(input: String) =
    def point(s: String) = s.csv.map(_.toLong) match
      case Seq(x, y, z) => Point3(x, y, z)
    input.linesIterator.map {
      case s"p=<$p>, v=<$v>, a=<$a>" => Particle(point(p), point(v), point(a))
    }.toSeq

  def part1(input: String) =
    parse(input).zipWithIndex.minBy((particle, _) => particle.longTermDistance)._2

  def roots(coeffs: Seq[Long]): Set[Long] = coeffs match
    case Seq(0, 0, _) => Set.empty
    case Seq(0, b, c) => if c % b == 0 then Set(-c / b) else Set.empty
    case Seq(a, b, c) =>
      val discriminant = b * b - 4 * a * c
      val root = math.sqrt(discriminant.toDouble).round
      if discriminant < 0 || root * root != discriminant then Set.empty
      else Set(-b + root, -b - root).filter(_ % (2 * a) == 0).map(_ / (2 * a))

  def collisionTimes(diff: Particle) = diff.polynomials
    .filter(_.exists(_ != 0))
    .map(roots(_).filter(_ >= 0))
    .reduceOption(_ intersect _)
    .getOrElse(Set.empty)

  def part2(input: String) =
    val particles = parse(input)
    val destroyed = particles.zipWithIndex.pairs
      .flatMap { case ((lhs, i), (rhs, j)) => collisionTimes(lhs - rhs).map(t => (t, lhs.position(t)) -> Set(i, j)) }
      .toSeq
      .groupMapReduce(_._1)(_._2)(_ ++ _)
      .to(TreeMap)
      .foldLeft(Set.empty[Int]) { case (destroyed, (_, group)) =>
        val alive = group -- destroyed
        if alive.size > 1 then destroyed ++ alive else destroyed
      }
    particles.size - destroyed.size
