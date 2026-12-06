package org.lemon.advent.year2015

import org.lemon.advent.lib.*

import scala.collection.parallel.CollectionConverters.*

private object Day04:

  def fiveZeros(input: String)(idx: Int) =
    val hash = s"$input$idx".md5
    Option.when(hash(0) == 0 && hash(1) == 0 && (hash(2) & 0xf0) == 0)(idx)

  def sixZeros(input: String)(idx: Int) =
    val hash = s"$input$idx".md5
    Option.when(hash(0) == 0 && hash(1) == 0 && hash(2) == 0)(idx)

  def part1(input: String) =
    val md = fiveZeros(input)
    Iterator.from(1)
      .grouped(100_000)
      .flatMap(_.par.flatMap(md).seq.minOption)
      .next()

  def part2(input: String) =
    val md = sixZeros(input)
    Iterator.from(1)
      .grouped(100_000)
      .flatMap(_.par.flatMap(md).seq.minOption)
      .next()
