package org.lemon.advent.year2017

import org.lemon.advent.lib.*

private object Day21:

  def parse(input: String) = input.linesIterator
    .map { case s"$from => $to" => from.split("/").toSeq -> to.split("/").toSeq }
    .toMap

  def orientations(pattern: Seq[String]) = Iterator.iterate(pattern)(_.reverse.transpose.map(_.mkString))
    .take(4)
    .flatMap(rotated => Seq(rotated, rotated.map(_.reverse)))

  def enhance(rules: Map[Seq[String], Seq[String]])(grid: Seq[String]) =
    val size = if grid.size % 2 == 0 then 2 else 3
    grid.grouped(size)
      .flatMap(band =>
        band.map(_.grouped(size).toSeq)
          .transpose
          .map(orientations(_).collectFirst(rules).get)
          .transpose
          .map(_.mkString)
      )
      .toSeq

  def part1(input: String, iterations: Int = 5) =
    Iterator.iterate(Seq(".#.", "..#", "###"))(enhance(parse(input)))
      .nth(iterations)
      .map(_.count(_ == '#'))
      .sum

  def blocks(grid: Seq[String]) = grid.grouped(3)
    .flatMap(_.map(_.grouped(3).toSeq).transpose)

  def part2(input: String) =
    val step = enhance(parse(input))
    val patterns = Iterator.iterate(Map(Seq(".#.", "..#", "###") -> 1L))(
      _.toSeq
        .flatMap((pattern, n) => blocks(Iterator.iterate(pattern)(step).nth(3)).map(_ -> n))
        .groupMapReduce(_._1)(_._2)(_ + _)
    )
    patterns
      .nth(18 / 3)
      .map((pattern, n) => n * pattern.map(_.count(_ == '#')).sum)
      .sum
