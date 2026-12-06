package org.lemon.advent.year2026

import org.lemon.advent.lib.*
import org.lemon.advent.lib.graph.*

private object Day05:

  enum Button:
    case Append(a: Int)
    case Multiply(a: Int)
    case Divide(a: Int)
    case Replace(a: String, b: String)
    case Oct
    case Backspace

  import Button.*

  def parse(input: String) = input.wsv.map {
    case "[oct]" => Oct
    case "[bksp]" => Backspace
    case s"[*$a]" => Multiply(a.toInt)
    case s"[/$a]" => Divide(a.toInt)
    case s"[$a->$b]" => Replace(a, b)
    case s"[$a]" => Append(a.toInt)
  }

  def press(n: Int, button: Button) = button match
    case Append(a) => n * 10 + a
    case Multiply(a) => n * a
    case Divide(a) => n / a
    case Replace(a, b) => n.toString.replace(a, b).toInt
    case Oct => n.toOctalString.toInt
    case Backspace => n / 10

  def part1(input: String) =
    val buttons = parse(input)
    distanceFrom((n: Int) => buttons.map(press(n, _)), 0, 3).keys.sum

  def part2(input: String) =
    val buttons = parse(input)
    fill((n: Int) => buttons.map(press(n, _)).filter(_ < 10000), 0).sum
