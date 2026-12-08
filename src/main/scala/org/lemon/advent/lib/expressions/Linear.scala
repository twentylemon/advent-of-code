package org.lemon.advent.lib.expressions

import org.lemon.advent.lib.*

import scala.math.Fractional.Implicits.*

object Linear:
  def constant[T: Fractional](value: T): Linear[T] = Linear(Map.empty, value)

  def of[T: Fractional](name: String): Linear[T] = Linear(Map(name -> `1`), `0`)

  /** Solves every constraint `name = expression` at once, as a system of linear equations.
    *
    * @param constraints the constraints, each of whose expressions must [[Expression.linearize linearize]]
    * @return the value of every name the constraints determine, or `None` if they contradict each other
    * @throws IllegalArgumentException if a constraint is not linear
    */
  def solve[T: Fractional](constraints: Iterable[(String, Expression[T])]): Option[Map[String, T]] =
    def substitute(linear: Linear[T], name: String, value: Linear[T]) = linear.terms.get(name) match
      case Some(k) => Linear(linear.terms - name, linear.constant) + value * k
      case None => linear

    val equations = constraints.toSeq.flatMap((name, expression) => expression.linearize.map(Linear.of(name) - _))
    require(
      equations.size == constraints.size,
      constraints.collect { case (n, e) if e.linearize.isEmpty => s"$n = $e" }.mkString("not linear: ", ", ", ""),
    )
    val start = Option((Map.empty[String, Linear[T]], Map.empty[String, Set[String]]))
    val eliminated = equations.foldLeft(start)((state, equation) =>
      state.flatMap((solved, usedBy) =>
        val reduced = equation.terms.keys.filter(solved.contains)
          .foldLeft(equation)((reduced, name) => substitute(reduced, name, solved(name)))
        if reduced.terms.isEmpty then Option.when(reduced.constant == `0`)((solved, usedBy))
        else
          val (pivot, k) = reduced.terms.maxBy((_, k) => k.abs)
          val value = Linear(reduced.terms - pivot, reduced.constant) * (`-1` / k)
          val affected = usedBy.getOrElse(pivot, Set.empty).map(name => name -> substitute(solved(name), pivot, value))
          val uses = value.terms.keys.map(n => n -> (usedBy.getOrElse(n, Set.empty) ++ affected.map(_._1) + pivot))
          Some((solved ++ affected + (pivot -> value), usedBy - pivot ++ uses))
      )
    )
    eliminated.map((solved, usedBy) =>
      solved.collect { case (name, linear) if linear.terms.isEmpty => name -> linear.constant }
    )

/** A sum of names, each scaled by a constant, plus a constant, such as `2x - y + 3`. */
case class Linear[T: Fractional](terms: Map[String, T], constant: T):
  def +(rhs: Linear[T]): Linear[T] =
    val sum = rhs.terms.foldLeft(terms) { case (sum, (name, k)) =>
      val total = sum.getOrElse(name, `0`) + k
      if total == `0` then sum - name else sum.updated(name, total)
    }
    Linear(sum, constant + rhs.constant)

  def unary_- : Linear[T] = Linear(terms.view.mapValues(-_).toMap, -constant)

  def -(rhs: Linear[T]): Linear[T] = this + -rhs

  def *(k: T): Linear[T] =
    if k == `0` then Linear.constant(`0`)
    else Linear(terms.view.mapValues(_ * k).toMap, constant * k)
