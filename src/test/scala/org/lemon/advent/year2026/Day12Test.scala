package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day12.*

class Day12Test extends UnitTest:

  test("part 1 example") {
    val in = """|Room "T":
                |
                |92tt9
                |2929t
                |TTt2T
                |ttt29
                |99t9t
                |
                |##.##
                |##..#
                |..#..
                |#...#
                |##.##
                |
                |
                |Room "t":
                |
                |t9tt9
                |9t2tt
                |t9t9t
                |tt22t
                |9tt29
                |
                |##.##
                |##..#
                |..#..
                |#..##
                |##.##
                |
                |
                |Room "9":
                |
                |92229
                |ttt9t
                |t2ttt
                |t9t29
                |9tt9t
                |
                |##.##
                |###.#
                |..#..
                |#.###
                |##.##
                |
                |
                |Room "2":
                |
                |92299
                |222t2
                |222t2
                |9t222
                |29229
                |
                |##.##
                |#..##
                |..#..
                |##..#
                |##.##""".stripMargin
    part1(in) shouldBe 19472200
  }

  test("part 1") {
    part1(read(file(2026)(12))) shouldBe 932095641549056L
  }
