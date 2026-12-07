package org.lemon.advent.lib.expressions

import org.lemon.advent.lib.*

import scala.math.Fractional.Implicits.*
import scala.math.Numeric.Implicits.*
import scala.math.Ordering.Implicits.*

object Linear:
  def constant[T: Numeric](value: T): Linear[T] = Linear(Map.empty, value)

  def of[T: Numeric](name: String): Linear[T] = Linear(Map(name -> `1`), `0`)

  /** Solves every constraint `name = expression` at once, as a system of linear equations.
    *
    * @param constraints the constraints, each of whose expressions must [[Expression.linearize linearize]]
    * @param tolerance weights and constants within this of zero count as zero
    * @return the value of every name the constraints determine, or `None` if they contradict each other
    * @throws IllegalArgumentException if a constraint is not linear
    */
  def solve[T: Fractional](constraints: Iterable[(String, Expression[T])], tolerance: T): Option[Map[String, T]] =
    def negligible(k: T) = Fractional[T].abs(k) <= tolerance
    def substitute(linear: Linear[T], name: String, value: Linear[T]) = linear.terms.get(name) match
      case Some(k) =>
        val substituted = Linear(linear.terms - name, linear.constant) + value * k
        substituted.copy(terms = substituted.terms.filterNot((_, k) => negligible(k)))
      case None => linear

    val equations = constraints.map((name, expression) =>
      expression.linearize.map(Linear.of(name) - _)
        .getOrElse(throw IllegalArgumentException(s"constraint on $name is not linear: $expression"))
    )
    val start = Option((Map.empty[String, Linear[T]], Map.empty[String, Set[String]]))
    val solved = equations.foldLeft(start)((state, equation) =>
      state.flatMap((solved, usedBy) =>
        val reduced = equation.terms.keys.filter(solved.contains)
          .foldLeft(equation)((reduced, name) => substitute(reduced, name, solved(name)))
        if reduced.terms.isEmpty then Option.when(negligible(reduced.constant))((solved, usedBy))
        else
          val (pivot, k) = reduced.terms.maxBy((_, k) => Fractional[T].abs(k))
          val value = Linear(reduced.terms - pivot, reduced.constant) * (`-1` / k)
          val affected = usedBy.getOrElse(pivot, Set.empty).map(name => name -> substitute(solved(name), pivot, value))
          val users = affected.map(_._1) + pivot
          val uses = value.terms.keys.map(name => name -> (usedBy.getOrElse(name, Set.empty) ++ users))
          Some((solved ++ affected + (pivot -> value), usedBy - pivot ++ uses))
      )
    )
    solved.map(_._1.collect { case (name, linear) if linear.terms.isEmpty => name -> linear.constant })

  /** Solves every constraint `name = expression` at once, as a system of linear equations. Weights and constants count
    * as zero only when they are exactly zero.
    *
    * @param constraints the constraints, each of whose expressions must [[Expression.linearize linearize]]
    * @return the value of every name the constraints determine, or `None` if they contradict each other
    * @throws IllegalArgumentException if a constraint is not linear
    */
  def solve[T: Fractional](constraints: Iterable[(String, Expression[T])]): Option[Map[String, T]] =
    solve(constraints, `0`)

/** The sum of each name times its weight in `terms`, plus `constant`. */
case class Linear[T: Numeric](terms: Map[String, T], constant: T):
  def +(rhs: Linear[T]): Linear[T] =
    val (big, small) = if terms.size >= rhs.terms.size then (terms, rhs.terms) else (rhs.terms, terms)
    val summed = small.foldLeft(big) { case (sum, (name, k)) =>
      val total = sum.getOrElse(name, `0`) + k
      if total == `0` then sum - name else sum.updated(name, total)
    }
    Linear(summed, constant + rhs.constant)

  def unary_- : Linear[T] = Linear(terms.view.mapValues(-_).toMap, -constant)

  def -(rhs: Linear[T]): Linear[T] = this + -rhs

  def *(k: T): Linear[T] =
    if k == `0` then Linear.constant(`0`)
    else Linear(terms.view.mapValues(_ * k).toMap, constant * k)
