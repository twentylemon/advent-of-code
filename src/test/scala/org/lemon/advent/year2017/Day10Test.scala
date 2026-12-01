package org.lemon.advent.year2017

import org.lemon.advent.*
import org.lemon.advent.year2017.Day10.*

class Day10Test extends UnitTest:

  test("part 1 example") {
    val in = "3,4,1,5"
    part1(in, size = 5) shouldBe 12
  }

  test("part 1") {
    part1(read(file(2017)(10))) shouldBe 8536
  }

  for
    (input, expected) <- Seq(
      "" -> "a2582a3a0e66e6e86e3812dcb672a272",
      "AoC 2017" -> "33efeb34ea91902bb2f59c9920caa6cd",
      "1,2,3" -> "3efbe78a8d82f29979031a4aa0b16a9d",
      "1,2,4" -> "63960835bcdc130f0b66d7ff4f6a5a8e",
    )
  do
    test(s"part 2 example $input") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2017)(10))) shouldBe "aff593797989d665349efe11bb4fd99b"
  }
