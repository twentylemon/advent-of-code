package org.lemon.advent.lib.expressions

import scala.math.Ordering.Implicits.*

/** The sum of each name times its weight in `terms`, plus `constant`. */
case class Linear[T: Numeric](terms: Map[String, T], constant: T):
  import scala.math.Numeric.Implicits.*

  private def weight(name: String): T = terms.getOrElse(name, Numeric[T].zero)

  def +(rhs: Linear[T]): Linear[T] =
    val summed = (terms.keySet ++ rhs.terms.keySet).map(name => name -> (weight(name) + rhs.weight(name)))
    Linear(summed.filter((_, k) => k != Numeric[T].zero).toMap, constant + rhs.constant)

  def unary_- : Linear[T] = Linear(terms.view.mapValues(-_).toMap, -constant)

  def -(rhs: Linear[T]): Linear[T] = this + -rhs

  def *(k: T): Linear[T] =
    if k == Numeric[T].zero then Linear.constant(k)
    else Linear(terms.view.mapValues(_ * k).toMap, constant * k)

object Linear:
  def constant[T: Numeric](value: T): Linear[T] = Linear(Map.empty, value)

  def of[T: Numeric](name: String): Linear[T] = Linear(Map(name -> Numeric[T].one), Numeric[T].zero)

  /** Solves every definition `name = expression` at once, as a system of linear equations. A name may have any number
    * of definitions.
    *
    * @param definitions the definitions, each of which must [[Expression.linearize linearize]]
    * @param tolerance weights and constants within this of zero count as zero
    * @return the value of every name the definitions determine, or `None` if they contradict each other
    * @throws IllegalArgumentException if a definition is not linear
    */
  def solve[T: Fractional](definitions: Seq[(String, Expression[T])], tolerance: T): Option[Map[String, T]] =
    import scala.math.Fractional.Implicits.*
    def negligible(k: T) = k.abs <= tolerance
    def substitute(linear: Linear[T], name: String, value: Linear[T]) = linear.terms.get(name) match
      case Some(k) =>
        val substituted = Linear(linear.terms - name, linear.constant) + value * k
        substituted.copy(terms = substituted.terms.filterNot((_, k) => negligible(k)))
      case None => linear

    val equations = definitions.map((name, expression) =>
      expression.linearize.map(Linear.of(name) - _)
        .getOrElse(throw IllegalArgumentException(s"definition of $name is not linear: $expression"))
    )
    val solved = equations.foldLeft(Option(Map.empty[String, Linear[T]]))((solved, equation) =>
      solved.flatMap(solved =>
        val reduced = equation.terms.keys.filter(solved.contains)
          .foldLeft(equation)((reduced, name) => substitute(reduced, name, solved(name)))
        if reduced.terms.isEmpty then Option.when(negligible(reduced.constant))(solved)
        else
          val (pivot, k) = reduced.terms.maxBy((_, k) => k.abs)
          val value = Linear(reduced.terms - pivot, reduced.constant) * (-Fractional[T].one / k)
          Some(solved.view.mapValues(substitute(_, pivot, value)).toMap + (pivot -> value))
      )
    )
    solved.map(_.collect { case (name, linear) if linear.terms.isEmpty => name -> linear.constant })
