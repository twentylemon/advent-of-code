package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day03.*

class Day03Test extends UnitTest:

  for
    ((input, expected), i) <- Seq(
      """|#...#
         |.....
         |.....
         |.....
         |#...#""".stripMargin -> 1,
      """|.#..#
         |.....
         |.....
         |.#..#
         |.....""".stripMargin -> 1,
      """|.....
         |.....
         |.##..
         |.##..
         |.....""".stripMargin -> 1,
      """|#.###
         |.##.#
         |##.##
         |.#.#.
         |.##.#""".stripMargin -> 1,
      """|#..#
         |.##.
         |.##.
         |#..#""".stripMargin -> 2,
      """|#...#
         |.....
         |..#.#
         |.....
         |#.#.#""".stripMargin -> 2,
      """|#...#..
         |.......
         |..#...#
         |.......
         |#...#..
         |.......
         |..#...#""".stripMargin -> 2,
      """|.##..
         |.##.#
         |.....
         |#.##.
         |..##.""".stripMargin -> 2,
      """|#.#.#
         |.....
         |#.#.#
         |.....
         |#.#.#""".stripMargin -> 5,
      """|#####
         |#####
         |#####
         |#####
         |#####""".stripMargin -> 30,
    ).zipWithIndex
  do
    test(s"part 1 example $i") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2026)(3))) shouldBe 312
  }

  for
    ((input, expected), i) <- Seq(
      """|#...#
         |.....
         |.....
         |.....
         |#...#""".stripMargin -> 1,
      """|.#...
         |....#
         |.....
         |#....
         |...#.""".stripMargin -> 1,
      """|..#..
         |.....
         |#...#
         |.....
         |..#..""".stripMargin -> 1,
      """|....#..
         |.......
         |#......
         |.......
         |......#
         |.......
         |..#....""".stripMargin -> 1,
      """|#..#..#
         |.......
         |.......
         |#..#..#
         |.......
         |.......
         |#..#..#""".stripMargin -> 6,
      """|..#....
         |....#..
         |.#....#
         |...#...
         |#....#.
         |..#....
         |....#..""".stripMargin -> 6,
      """|#.###
         |.##.#
         |##.##
         |.#.#.
         |.##.#""".stripMargin -> 5,
      """|#######
         |#######
         |#######
         |#######
         |#######
         |#######
         |#######""".stripMargin -> 196,
    ).zipWithIndex
  do
    test(s"part 2 example $i") {
      part2(input) shouldBe expected
    }

  test("part 2") {
    part2(read(file(2026)(3))) shouldBe 1417
  }
