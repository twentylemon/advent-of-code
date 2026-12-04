package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day04.*

class Day04Test extends UnitTest:

  for
    (input, expected) <- Seq(
      "rgbrgbrgbr" -> 3,
      "?rv" -> 2,
      "o??v???y" -> 5,
      "??bg?v??" -> 4,
      "??b?????" -> 1,
      "???" -> 1,
      """|rgbrgbrgbr
         |?rv
         |o??v???y
         |??bg?v??
         |??b?????
         |???""".stripMargin -> 16,
    )
  do
    test(s"part 1 example $input") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2026)(4))) shouldBe 7754
  }

  // test("part 2 example") {
  //   val in = """|rro??
  //               |?g
  //               |?g???
  //               |??r?????
  //               |??g?
  //               |??
  //               |yy?v?o
  //               |???v
  //               |b?g??
  //               |?y??v?or
  //               |????r?o
  //               |??
  //               |?????
  //               |?r??v?r""".stripMargin
  //   part2(in) shouldBe 16
  // }

  // test("part 2") {
  //   part2(read(file(2026)(4))) shouldBe 0
  // }
