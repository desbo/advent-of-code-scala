package aoc.twentysix

class Day02Test extends munit.FunSuite:
  test("example"):
    assertEquals(Day02.part1("obbvb"), 16)
    assertEquals(Day02.part1("roygbv"), 11)
    assertEquals(Day02.part1("vbgyor"), 30)
    assertEquals(Day02.part1("vvvvvv"), 35)

  test("example part 2"):
    assertEquals(Day02.part2("rybryb"), 32)
    assertEquals(Day02.part2("vrvbvg"), 33)
    assertEquals(Day02.part2("roygbvroygbvroygbv"), 103)
    assertEquals(Day02.part2("groovyyoyo"), 55)
