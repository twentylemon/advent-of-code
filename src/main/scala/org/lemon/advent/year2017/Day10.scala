package org.lemon.advent.year2017

import org.lemon.advent.lib.*

import scala.annotation.tailrec

private object Day10:

  def reverse(knot: Seq[Int], pos: Int, length: Int): Seq[Int] =
    val end = pos + length
    val selected = knot.slice(pos, end) ++ knot.take(end - knot.size)
    val (tail, wrapped) = selected.reverse.splitAt(knot.size - pos)
    knot.patch(pos, tail, tail.size).patch(0, wrapped, wrapped.size)

  def knotHash(lengths: Seq[Int], size: Int, rounds: Int): Seq[Int] =
    @tailrec
    def loop(knot: Seq[Int], lengths: List[Int], pos: Int, skip: Int): Seq[Int] =
      lengths match
        case length :: rest =>
          loop(reverse(knot, pos, length), rest, (pos + length + skip) % size, skip + 1)
        case Nil => knot

    loop((0 until size).toVector, List.fill(rounds)(lengths).flatten, pos = 0, skip = 0)

  def part1(input: String, size: Int = 256) =
    val lengths = input.csv.map(_.toInt)
    knotHash(lengths, size, rounds = 1).take(2).product

  def part2(input: String) =
    val lengths = input.trim.map(_.toInt) ++ Seq(17, 31, 73, 47, 23)
    val sparse = knotHash(lengths, size = 256, rounds = 64)
    val dense = sparse.grouped(16).map(_.fold(0)(_ ^ _))
    dense.map(_.toHexString.padLeft(2, '0')).mkString
