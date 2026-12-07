package cm.day06

import cm.Input
import cm.day06.Day06

class Day06Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(6, file)

  test("part1 small"):
    assertEquals(Day06.part1(input("in_small_1.txt")), 6)

  test("part1"):
    assertEquals(Day06.part1(input("in_1.txt")), 603)
  test("part2"):
    assertEquals(Day06.part2(input("in_2.txt")), "27,45")
