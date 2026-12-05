package org.lemon.advent.year2022

import org.lemon.advent.lib.*

private object Day11:

  case class Monkey(
      id: Int,
      items: Seq[BigInt],
      op: String,
      operand: Option[Int],
      divisor: Int,
      ifTrue: Int,
      ifFalse: Int,
      totalInspected: Int = 0
  )

  def parseDivisor(test: String): Int = test.strip match
    case s"Test: divisible by $n" => n.toInt

  def parseMonkey(in: String) =
    val lines = in.linesIterator.map(_.strip).toSeq
    val id = lines(0) match { case s"Monkey $i:" => i.toInt }
    val items = lines(1).strip match { case s"Starting items: $list" => list.csv.map(_.toBigInt) }
    val (op, operand) = lines(2) match { case s"Operation: new = old $op $rhs" => (op, rhs.toIntOption) }
    val divisor = parseDivisor(lines(3))
    Monkey(
      id = id,
      items = items,
      op = op,
      operand = operand,
      divisor = divisor,
      ifTrue = lines(4).wsv.last.toInt,
      ifFalse = lines(5).wsv.last.toInt,
    )

  def inspect(monkey: Monkey)(old: BigInt) =
    val rhs = monkey.operand.map(BigInt(_)).getOrElse(old)
    monkey.op match
      case "+" => old + rhs
      case "*" => old * rhs

  def target(monkey: Monkey)(worry: BigInt) = if worry % monkey.divisor == 0 then monkey.ifTrue else monkey.ifFalse

  def turn(relax: BigInt => BigInt)(id: Int)(monkeys: Map[Int, Monkey]): Map[Int, Monkey] =
    val monkey = monkeys(id)
    val toQueue = monkey.items
      .map(inspect(monkey))
      .map(relax)
      .groupBy(target(monkey))
      .map((i, queue) => monkeys(i).copy(items = monkeys(i).items ++ queue))
      .map(m => m.id -> m)
      .toMap
    monkeys ++ toQueue ++ Map(id -> monkey.copy(
      items = Seq(),
      totalInspected = monkey.totalInspected + monkey.items.size
    ))

  def round(relax: BigInt => BigInt)(monkeys: Map[Int, Monkey]): Map[Int, Monkey] =
    monkeys.keysIterator.toSeq.sorted.foldLeft(monkeys)((m, id) => turn(relax)(id)(m))

  def part1(input: String) =
    val monkeys = input.chunks.map(parseMonkey).map(m => m.id -> m).toMap
    val ending = Iterator.iterate(monkeys)(round(_ / 3)).nth(20)
    ending.values.map(_.totalInspected).toSeq.sorted.takeRight(2).product

  def part2(input: String) =
    val monkeys = input.chunks.map(parseMonkey).map(m => m.id -> m).toMap
    val mod = monkeys.values.map(_.divisor).product
    val ending = Iterator.iterate(monkeys)(round(_ % mod)).nth(10000)
    ending.values.map(_.totalInspected).toSeq.sorted.takeRight(2).map(_.toLong).product
