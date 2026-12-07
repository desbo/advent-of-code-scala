package aoc.twentysix

import aoc.Solution

import scala.annotation.tailrec

object Day02 extends Solution[String, Int] {
  override def parse(input: String): String = input

  val waypoints = "roygbv"

  def cost(current: Char, target: Char): Int =
    val ci = waypoints.indexOf(current)
    val ti = waypoints.indexOf(target)
    if ci < ti then ti - ci
    else if ci == ti then waypoints.length
    else (waypoints.length + ti) - ci

  override def part1(input: String): Int =
    input
      .foldLeft(0 -> 'r'):
        case ((distance, current), target) =>
          (distance + cost(current, target), target)
      ._1

  override def part2(input: String): Int =
    val counts = input.groupMapReduce(identity)(_ => 1)(_ + _).withDefault(_ => 0)
    val bestMoves =
      Map(
        'r' -> "rvbgyo",
        'o' -> "orvbgy",
        'y' -> "yorvbg",
        'g' -> "gyorvb",
        'b' -> "bgyorv",
        'v' -> "vbgyor"
      )

    def maxCost(current: Char, counts: Map[Char, Int]): Option[(Int, Char, Map[Char, Int])] =
      bestMoves(current)
        .find(c => counts(c) > 0)
        .map: target =>
          (cost(current, target), target, counts.updatedWith(target)(_.map(_ - 1)))

    LazyList
      .iterate(0 -> maxCost('r', counts)):
        case (totalCost, Some(cost, current, counts)) =>
          (totalCost + cost, maxCost(current, counts))
        case (totalCost, None) => (totalCost, None)
      .find(_._2.isEmpty)
      .head
      ._1
}
