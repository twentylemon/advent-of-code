package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day04.*

class Day04Test extends UnitTest:

  test("part 1 example") {
    val in = """|rgbrgbrgbr
                |?rv
                |o??v???y
                |??bg?v??
                |??b?????
                |???""".stripMargin
    part1(in) shouldBe 16
  }

  test("part 1") {
    part1(read(file(2026)(4))) shouldBe 7754
  }

  test("part 2 example") {
    val in = """|rro??
                |?g
                |?g???
                |??r?????
                |??g?
                |??
                |yy?v?o
                |???v
                |b?g??
                |?y??v?or
                |????r?o
                |??
                |?????
                |?r??v?r""".stripMargin
    part2(in) shouldBe 16
  }

  test("part 2") {
    part2(read(file(2026)(4))) shouldBe 1526
  }
