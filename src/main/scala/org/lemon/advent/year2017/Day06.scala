package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.math.Integral.Implicits.*

private object Day06:

  def parse(input: String) = input.wsv.map(_.toInt).toIndexedSeq

  def redistribute(banks: Seq[Int]) =
    val blocks = banks.max
    val fullest = banks.indexOf(blocks)
    val (each, extra) = blocks /% banks.size

    banks.updated(fullest, 0).zipWithIndex.map { (bank, index) =>
      val distance = (index - fullest - 1) +% banks.size
      bank + each + (if distance < extra then 1 else 0)
    }

  def part1(input: String) =
    val cycle = findCycle(parse(input))(redistribute)
    cycle.offset + cycle.period

  def part2(input: String) =
    findCycle(parse(input))(redistribute).period
