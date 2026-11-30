package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.annotation.tailrec

private object Day07:

  def parse(input: String): Map[String, (Int, Seq[String])] =
    input.linesIterator
      .map {
        case s"$name ($weight) -> $holding" => name -> (weight.toInt, holding.csv)
        case s"$name ($weight)" => name -> (weight.toInt, Seq.empty)
      }
      .toMap

  def findRoot(towers: Map[String, (Int, Seq[String])]): String =
    @tailrec
    def root(name: String): String =
      towers.find { case (_, (_, holding)) => holding.contains(name) } match
        case Some((holder, _)) => root(holder)
        case None => name

    root(towers.keys.head)

  def part1(input: String) =
    findRoot(parse(input))

  def branchWeight(towers: Map[String, (Int, Seq[String])])(name: String): Int =
    val (weight, holding) = towers(name)
    weight + holding.map(branchWeight(towers)).sum

  def correctedWeight(towers: Map[String, (Int, Seq[String])])(name: String): Option[Int] =
    val (_, holding) = towers(name)
    val byBranchWeight = holding.groupBy(branchWeight(towers))

    if byBranchWeight.size <= 1 then holding.flatMap(correctedWeight(towers)).headOption
    else
      for
        (branch, names) <- byBranchWeight.find((_, names) => names.size == 1)
        other <- byBranchWeight.keys.find(_ != branch)
        odd = names.head
        (weight, _) = towers(odd)
      yield correctedWeight(towers)(odd).getOrElse(weight - branch + other)

  def part2(input: String) =
    val towers = parse(input)
    correctedWeight(towers)(findRoot(towers)).get
