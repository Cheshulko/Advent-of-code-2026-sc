package cm.day05

import cm.Input
import cm.day05.Day05

class Day05Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(5, file)

  test("part1 small"):
    assertEquals(Day05.part1(input("in_small_1.txt")), 4268)
  test("part2 small"):
    assertEquals(Day05.part2(input("in_small_1.txt")), 35332647)

  test("part1"):
    assertEquals(Day05.part1(input("in_1.txt")), 18787)
  test("part2"):
    assertEquals(Day05.part2(input("in_2.txt")), 41068008)
