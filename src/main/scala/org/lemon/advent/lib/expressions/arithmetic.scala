package org.lemon.advent.lib.expressions

import scala.math.Integral.Implicits.*
import scala.math.Numeric.Implicits.*

case class Add[T: Numeric](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left + right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Add(lhs, rhs)
  override def linearize(using Numeric[T]) = for l <- lhs.linearize; r <- rhs.linearize yield l + r

case class Subtract[T: Numeric](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left - right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Subtract(lhs, rhs)
  override def linearize(using Numeric[T]) = for l <- lhs.linearize; r <- rhs.linearize yield l - r

case class Multiply[T: Numeric](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left * right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Multiply(lhs, rhs)
  override def linearize(using Numeric[T]) =
    for
      l <- lhs.linearize
      r <- rhs.linearize
      if l.terms.isEmpty || r.terms.isEmpty
    yield if l.terms.isEmpty then r * l.constant else l * r.constant

case class Divide[T: Integral](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left / right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Divide(lhs, rhs)

case class Quotient[T: Fractional](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  import scala.math.Fractional.Implicits.*

  override def apply(left: T, right: T) = left / right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Quotient(lhs, rhs)
  override def linearize(using Numeric[T]) =
    for
      l <- lhs.linearize
      r <- rhs.linearize
      if r.terms.isEmpty
    yield l * (Fractional[T].one / r.constant)

case class Negate[T: Numeric](operand: Expression[T]) extends UnaryOperation[T]:
  override def apply(operand: T) = -operand
  override def copy(operand: Expression[T]) = Negate(operand)
  override def linearize(using Numeric[T]) = operand.linearize.map(-_)
