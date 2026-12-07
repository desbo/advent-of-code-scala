package aoc.twentyfive

import aoc.Solution
import aoc.twentyfour.Day5.Input
import aoc.util.{BigVec2, Grid, Vec2}
import cats.syntax.all.*

import math.*

object Day9 extends Solution[Set[BigVec2], BigInt]:
  override def parse(input: String): Set[BigVec2] =
    input.linesIterator
      .map(_.split(",").toList match
        case List(a, b) => BigVec2(BigInt(a), BigInt(b))
      )
      .toSet

  def abs(x: BigInt): BigInt =
    if x < 0 then -x else x

  def rectSize(corners: List[BigVec2]): BigInt = corners match
    case List(a, b) => (abs(a.x - b.x) + 1) * (abs(a.y - b.y) + 1)

  def confined(walls: List[(BigVec2, BigVec2)])(corners: List[BigVec2]): Boolean = ???

  override def part1(input: Set[BigVec2]): BigInt =
    input.toList.combinations(2).map(rectSize).max

  override def part2(input: Set[BigVec2]): BigInt =
    val walls = input.toList.sliding2 ++ List(input.last -> input.head)
    input.toList.combinations(2).filter(confined(walls)).map(rectSize).max
    0L
