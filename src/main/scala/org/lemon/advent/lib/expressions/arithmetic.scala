package org.lemon.advent.lib.expressions

import org.lemon.advent.lib.*

import scala.math.Fractional.Implicits.*
import scala.math.Numeric.Implicits.*

case class Add[T: Numeric](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left + right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Add(lhs, rhs)
  override def linearize(using Fractional[T]) = for l <- lhs.linearize; r <- rhs.linearize yield l + r

case class Subtract[T: Numeric](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left - right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Subtract(lhs, rhs)
  override def linearize(using Fractional[T]) = for l <- lhs.linearize; r <- rhs.linearize yield l - r

case class Multiply[T: Numeric](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left * right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Multiply(lhs, rhs)
  override def linearize(using Fractional[T]) =
    for
      l <- lhs.linearize
      r <- rhs.linearize
      if l.terms.isEmpty || r.terms.isEmpty
    yield if l.terms.isEmpty then r * l.constant else l * r.constant

case class Divide[T: Fractional](lhs: Expression[T], rhs: Expression[T]) extends BinaryOperation[T]:
  override def apply(left: T, right: T) = left / right
  override def copy(lhs: Expression[T], rhs: Expression[T]) = Divide(lhs, rhs)
  override def linearize(using Fractional[T]) =
    for
      l <- lhs.linearize
      r <- rhs.linearize
      if r.terms.isEmpty
    yield l * (`1` / r.constant)

case class Negate[T: Numeric](operand: Expression[T]) extends UnaryOperation[T]:
  override def apply(operand: T) = -operand
  override def copy(operand: Expression[T]) = Negate(operand)
  override def linearize(using Fractional[T]) = operand.linearize.map(-_)
