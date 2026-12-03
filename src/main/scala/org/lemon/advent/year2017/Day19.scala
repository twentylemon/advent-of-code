package org.lemon.advent.year2017

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

import scala.annotation.tailrec

private object Day19:

  def parse = Coord.gridToMap

  def walk(path: Map[Coord, Char]) =
    val grid = path.withDefaultValue(' ')

    @tailrec
    def loop(pos: Coord, dir: Direction, letters: String, steps: Int): (String, Int) =
      val next = pos + dir
      grid(next) match
        case '|' | '-' => loop(next, dir, letters, steps + 1)
        case '+' =>
          loop(next, Seq(dir.turnLeft, dir.turnRight).find(d => grid(next + d) != ' ').get, letters, steps + 1)
        case letter if letter.isLetter => loop(next, dir, letters + letter, steps + 1)
        case _ => (letters, steps)

    loop(Area(grid).topRow.find(grid(_) == '|').get, Direction.Down, "", 1)

  def part1(input: String) =
    walk(parse(input))._1

  def part2(input: String) =
    walk(parse(input))._2
