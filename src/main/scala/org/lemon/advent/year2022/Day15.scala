package org.lemon.advent.year2022

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*

private object Day15:

  case class Sensor(sensor: Coord, beacon: Coord):
    val distance = sensor `manhattan` beacon

  def parseSensor(line: String) = line match
    case s"Sensor at x=$xs, y=$ys: closest beacon is at x=$xb, y=$yb" =>
      Sensor(sensor = (xs.toInt, ys.toInt), beacon = (xb.toInt, yb.toInt))

  def coverage(sensor: Sensor, row: Int) =
    val diff = (sensor.sensor.y - row).abs
    if diff <= sensor.distance then
      Interval(sensor.sensor.x - sensor.distance + diff, sensor.sensor.x + sensor.distance - diff)
    else Interval.empty

  def coverageTree(sensors: Seq[Sensor], row: Int) =
    sensors.foldLeft(Diet.empty)((diet, sensor) => diet + coverage(sensor, row))

  def part1(input: String, row: Int) =
    val sensors = input.linesIterator.map(parseSensor).toSeq
    val diet = coverageTree(sensors, row)
    diet.iterator.map(i => i.end - i.start).sum

  def part2(input: String, range: Range): Long =
    val sensors = input.linesIterator.map(parseSensor).toSeq
    val (diet, row) = range.iterator.map(coverageTree(sensors, _)).zipWithIndex.find(!_._1(range)).get
    diet.gaps.next().start * 4000000L + row
