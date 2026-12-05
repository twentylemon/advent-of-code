package org.lemon.advent.year2022

import org.lemon.advent.lib.*
import org.lemon.advent.lib.geometry.*
import org.lemon.advent.lib.graph.*

import scala.annotation.tailrec

private object Day22:

  enum Action:
    case TurnLeft, TurnRight
    case Walk(steps: Int)

    def walkNet(board: Map[Coord, Char], state: NetState): NetState =
      val (at, facing) = state
      this match
        case TurnLeft => (at, facing.turnLeft)
        case TurnRight => (at, facing.turnRight)
        case Walk(steps) =>
          (Iterator.iterate(at)(wrap(board, facing)).take(steps + 1).takeWhile(board(_) != '#').last, facing)

    def walkCube(cube: Cuboid[Int], surface: Map[Point3[Int], Char], state: CubeState): CubeState =
      val (at, facing) = state
      this match
        case TurnLeft => (at, facing.turnLeft)
        case TurnRight => (at, facing.turnRight)
        case Walk(steps) =>
          Iterator.iterate(state)(step(cube)).take(steps + 1).takeWhile((p, _) => surface(p) != '#').last

  import Direction.*, Action.*

  type NetState = (Coord, Direction)

  def parseActions(path: String): Seq[Action] =
    @tailrec
    def loop(path: String, actions: Seq[Action]): Seq[Action] =
      val (steps, rest) = path.span(_.isDigit)
      val walked = actions :+ Walk(steps.toInt)
      rest.headOption match
        case Some('L') => loop(rest.tail, walked :+ TurnLeft)
        case Some('R') => loop(rest.tail, walked :+ TurnRight)
        case _ => walked
    loop(path, Vector())

  def parse(input: String): (Map[Coord, Char], Seq[Action]) =
    val Seq(board, path) = input.chunks
    (Coord.gridToMap(board).filter(_._2 != ' '), parseActions(path))

  def start(board: Map[Coord, Char]): NetState =
    (board.keys.filter(coord => coord.y == 0 && board(coord) == '.').minBy(_.x), Right)

  def facingValue(d: Direction) = d match
    case Right => 0
    case Down => 1
    case Left => 2
    case Up => 3

  def wrap(board: Map[Coord, Char], facing: Direction)(at: Coord): Coord =
    val next = at + facing
    if board.contains(next) then next else at.walk(facing.turnAround).takeWhile(board.contains).last

  def part1(input: String) =
    val (board, actions) = parse(input)
    val (at, facing) = actions.foldLeft(start(board))((state, action) => action.walkNet(board, state))
    1000 * (at.y + 1) + 4 * (at.x + 1) + facingValue(facing)

  type CubeState = (Point3[Int], Orientation)

  def step(cube: Cuboid[Int])(state: CubeState): CubeState =
    val (at, facing) = state
    val next = at + facing
    if cube.contains(next - facing.up) then (next, facing) else (next - facing.up, facing.turnDown)

  def fold(net: Map[Coord, Char], cube: Cuboid[Int]): Map[NetState, CubeState] =
    def adjacency(state: (NetState, CubeState)) =
      val ((coord, dir), (at, facing)) = state
      val turns = Seq((coord, dir.turnLeft) -> (at, facing.turnLeft), (coord, dir.turnRight) -> (at, facing.turnRight))
      val forward = Option.when(net.contains(coord + dir))((coord + dir, dir) -> step(cube)((at, facing)))
      turns ++ forward
    val corner = net.keys.filter(_.y == 0).minBy(_.x)
    fill(adjacency, (corner, Right) -> (cube.topLeftFront.out, Orientation.RightOut)).toMap

  def part2(input: String) =
    val (net, actions) = parse(input)
    val size = math.sqrt(net.size / 6).toInt
    val cube = Cuboid(size, size, size)

    val onCube = fold(net, cube)
    val onNet = onCube.map(_.swap)
    val surface = onCube.map { case ((coord, _), (at, _)) => (at, net(coord)) }

    val (at, facing) =
      onNet(actions.foldLeft(onCube(start(net)))((state, action) => action.walkCube(cube, surface, state)))
    1000 * (at.y + 1) + 4 * (at.x + 1) + facingValue(facing)
