package org.lemon.advent.year2026

import org.lemon.advent.*
import org.lemon.advent.year2026.Day09.*

class Day09Test extends UnitTest:

  for
    ((input, expected), i) <- Seq(
      """|...#..
         |......
         |F...F.
         |L..7..
         |......
         |...#..""".stripMargin -> 290521,
      """|F-7
         ||#|
         |L-J""".stripMargin -> 50104,
      """|..........
         |.|.F..|...
         |..|....-..
         |...L.F-..J
         |L...#...-.
         |.....-...|
         |..7#L..|..
         ||.........
         |..||..-.-.
         |..........""".stripMargin -> 1853455,
    ).zipWithIndex
  do
    test(s"part 1 example $i") {
      part1(input) shouldBe expected
    }

  test("part 1") {
    part1(read(file(2026)(9))) shouldBe 8008943636L
  }

  // for
  //   ((input, expected), i) <- Seq(
  //     """|...#..
  //        |......
  //        |F...F.
  //        |L..7..
  //        |......
  //        |...#..""".stripMargin -> 662985,
  //     """|..........
  //        |.|.F..|...
  //        |..|....-..
  //        |...L.F-..J
  //        |L...#...-.
  //        |.....-...|
  //        |..7#L..|..
  //        ||.........
  //        |..||..-.-.
  //        |..........""".stripMargin -> 2663193,
  //   ).zipWithIndex
  // do
  //   test(s"part 2 example $i") {
  //     part2(input) shouldBe expected
  //   }

  // test("part 2") {
  //   part2(read(file(2026)(9))) shouldBe 0
  // }
