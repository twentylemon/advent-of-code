package org.lemon.advent.year2026

import org.lemon.advent.lib.*

private object Day01:

  def parse(input: String) =
    input.linesIterator.map(_.toInt).toSeq

  def part1(input: String) =
    val counts = parse(input).frequencies
    counts.keys.toSeq.sortBy(counts).reverse.take(3).product

  def part2(input: String) =
    val counts = parse(input).frequencies
    counts.keys.toSeq.sortBy(counts).take(3).product
