package org.lemon.advent.year2026

private object Day02:

  def part1(input: String) =
    val waypoints = LazyList.continually("roygbv").flatten.tail
    input.trim.foldLeft((waypoints, 0)) { case ((waypoints, travelled), colour) =>
      val distance = waypoints.indexOf(colour) + 1
      (waypoints.drop(distance), travelled + distance)
    }._2

  def part2(input: String) =
    part1(input.trim.sortBy("rvbgyo".indexOf(_)))
