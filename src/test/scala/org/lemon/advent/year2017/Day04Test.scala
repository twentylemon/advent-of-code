package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day04.*

class Day04Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "aa bb cc dd ee" -> 1,
      "aa bb cc dd aa" -> 0,
      "aa bb cc dd aaa" -> 1,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2017)(4))) shouldBe 383
  }

  for
    (input, expected) <- Seq(
      "abcde fghij" -> 1,
      "abcde xyz ecdab" -> 0,
      "a ab abc abd abf abj" -> 1,
      "iiii oiii ooii oooi oooo" -> 1,
      "oiii ioii iioi iiio" -> 0,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2017)(4))) shouldBe 265
  }
