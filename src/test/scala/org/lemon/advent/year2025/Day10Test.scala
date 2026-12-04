package org.lemon.advent.year2025

import org.lemon.advent.*
import org.lemon.advent.year2025.Day10.*

class Day10Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}" -> 2,
      "[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}" -> 3,
      "[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}" -> 2,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1 example") {
    val in = """|[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
                |[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}
                |[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}
                |""".stripMargin
    part1(in) shouldBe 7
  }

  test("part 1") {
    part1(read(file(2025)(10))) shouldBe 399
  }

  for
    (input, expected) <- Seq(
      "[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}" -> 10,
      "[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}" -> 12,
      "[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}" -> 11,
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2 example") {
    val in = """|[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
                |[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}
                |[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}
                |""".stripMargin
    part2(in) shouldBe 33
  }

  test("part 2") {
    part2(read(file(2025)(10))) shouldBe 15631
  }
