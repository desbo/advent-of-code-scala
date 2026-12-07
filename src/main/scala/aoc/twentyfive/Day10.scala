package aoc.twentyfive

import aoc.Solution
import aoc.twentyfive.Day10.Machine

object Day10 extends Solution[List[Machine], Int]:
  case class Machine(target: Vector[Boolean], buttons: Vector[Vector[Int]], jolts: Vector[Int]):
    val start = Vector.fill(target.size)(false)

  override def parse(input: String): List[Machine] =
    input.linesIterator.toList.map: s =>
      val split = s.split(" ").toList
      val target = split.head.toVector.collect:
        case '.' => false
        case '#' => true

      val buttons = split
        .dropRight(1)
        .toVector
        .map: s =>
          s.toVector.collect:
            case c if c.isDigit => c.toInt - 48

      val jolts = split.last.trim.drop(1).dropRight(1).split(",").map(_.toInt).toVector
      Machine(target, buttons.filter(_.nonEmpty).toVector, jolts)

  def presses(machine: Machine): Int =
    def go(current: Vector[Boolean], presses: Int, lastPress: Vector[Int]): Int = {
      if current == machine.target then presses
      else
        machine.buttons
          .map: b =>
            val nextLights = b.foldLeft(current):
              case (l, i) => l.updated(i, !l(i))
            go(nextLights, presses + 1, b)
          .min
    }

    go(machine.start, 0, Vector.empty)

  override def part1(input: List[Machine]): Int =
    input.map(presses).sum
