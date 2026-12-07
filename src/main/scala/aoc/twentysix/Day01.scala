package aoc.twentysix

import aoc.Solution

object Day01 extends Solution[List[Int], Int]:
  override def parse(input: String): List[Int] =
    input.linesIterator.map(_.toInt).toList

  override def part1(input: List[Int]): Int =
    input.groupBy(identity).toList.sortBy(_._2.size).reverse.take(3).map(_._1).product

  override def part2(input: List[Int]): Int =
    input.groupBy(identity).toList.sortBy(_._2.size).take(3).map(_._1).product
