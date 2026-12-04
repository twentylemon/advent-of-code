package org.lemon.advent.year2022

import org.lemon.advent.*
import org.lemon.advent.year2022.Day06.*

class Day06Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "mjqjpqmgbljsphdztnvjfqwrcgsmlb" -> 7,
      "bvwbjplbgvbhsrlpgdmjqwftvncz" -> 5,
      "nppdvjthqldpwncqszvftbrmjlhg" -> 6,
      "nznrnfrfntjfmvfwmzdfjlvtqnbhcprsg" -> 10,
      "zcfzfwzzqfrljwzlrfnpqdbhtmscgvjw" -> 11,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2022)(6))) shouldBe 1892
  }

  for
    (input, expected) <- Seq(
      "mjqjpqmgbljsphdztnvjfqwrcgsmlb" -> 19,
      "bvwbjplbgvbhsrlpgdmjqwftvncz" -> 23,
      "nppdvjthqldpwncqszvftbrmjlhg" -> 23,
      "nznrnfrfntjfmvfwmzdfjlvtqnbhcprsg" -> 29,
      "zcfzfwzzqfrljwzlrfnpqdbhtmscgvjw" -> 26,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2022)(6))) shouldBe 2313
  }
