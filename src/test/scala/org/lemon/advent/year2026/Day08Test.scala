package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day08.*

class Day08Test extends UnitTest:

  test("part 1 example") {
    val in = """|Seed: abcde
                |Password start: 60
                |Password length: 8""".stripMargin
    part1(in) shouldBe "dceacbed"
  }

  test("part 1") {
    part1(read(file(2026)(8))) shouldBe "dfkhtpfbdhtpvkpf"
  }

  test("part 2 example") {
    val in = """|Seed: abcde
                |Password start: 60
                |Password length: 8""".stripMargin
    part2(in) shouldBe "edebcaac"
  }

  test("part 2") {
    part2(read(file(2026)(8))) shouldBe "kfpvdhtpvkbdhtfp"
  }
