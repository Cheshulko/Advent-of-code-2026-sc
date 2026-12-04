package cm.day04

import cm.Input
import cm.day04.Day04

class Day04Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(4, file)

  test("part1 small"):
    assertEquals(Day04.part1(input("in_small_1.txt")), 16)
  test("part2 small"):
    assertEquals(Day04.part2(input("in_small_2.txt")), 16)

  test("part1"):
    assertEquals(Day04.part1(input("in_1.txt")), 7968)
  test("part2"):
    assertEquals(Day04.part2(input("in_2.txt")), 1978)
