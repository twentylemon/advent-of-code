package org.lemon.advent.year2023

import org.lemon.advent.lib.*

private object Day19:

  type Gear = Map[Char, Int]

  enum Op:
    case Gt, Lt

    def apply(value: Int, lit: Int): Boolean = this match
      case Gt => value > lit
      case Lt => value < lit

    def split(range: Interval[Int], lit: Int) = this match
      case Gt => range.span(_ <= lit).swap
      case Lt => range.span(_ < lit)

  import Op.*

  case class Flow(v: Char, op: Op, lit: Int, dest: String)

  def parseGears(input: String) = input.linesIterator.map {
    case s"{x=$x,m=$m,a=$a,s=$s}" => Map('x' -> x.toInt, 'm' -> m.toInt, 'a' -> a.toInt, 's' -> s.toInt)
  }.toSeq

  def parseFlow(flow: String) = flow.csv.map {
    case s"$v>$n:$dest" => Flow(v = v.head, op = Gt, lit = n.toInt, dest = dest)
    case s"$v<$n:$dest" => Flow(v = v.head, op = Lt, lit = n.toInt, dest = dest)
    case otherwise => Flow(v = 'x', op = Gt, lit = -1, dest = otherwise)
  }

  def parseFlows(input: String) = input.linesIterator.map {
    case s"$name{$flow}" => (name, parseFlow(flow))
  }.toMap

  def parse(input: String) =
    val Seq(flows, gears) = input.chunks
    (parseFlows(flows), parseGears(gears))

  def accepted(gear: Gear, workflows: Map[String, Seq[Flow]], at: String): Boolean =
    if at == "R" then false
    else if at == "A" then true
    else
      workflows(at).find { case Flow(v, op, lit, _) => op(gear(v), lit) }
        .map(f => accepted(gear, workflows, f.dest))
        .get

  def part1(input: String) =
    val (flows, gears) = parse(input)
    gears
      .filter(accepted(_, flows, "in"))
      .flatMap(_.values)
      .sum

  def countAccepted(flow: Seq[Flow], ranges: Map[Char, Interval[Int]], workflows: Map[String, Seq[Flow]]): Long =
    val Flow(v, op, lit, dest) = flow.head
    val (good, bad) = op.split(ranges(v), lit)

    val badCount =
      if flow.tail.isEmpty || bad.isEmpty then 0L else countAccepted(flow.tail, ranges.updated(v, bad), workflows)

    val goodCount =
      if good.isEmpty then 0
      else
        dest match
          case "A" => ranges.updated(v, good).values.map(_.length.toLong).product
          case "R" => 0
          case dest => countAccepted(workflows(dest), ranges.updated(v, good), workflows)

    goodCount + badCount

  def part2(input: String) =
    val (flows, _) = parse(input)
    countAccepted(flows("in"), "xmas".map(_ -> Interval(1, 4000)).toMap, flows)
