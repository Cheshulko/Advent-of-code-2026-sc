package cm.day01

import cm.Input

class Day01Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(1, file)

  test("part1 small"):
    assertEquals(Day01.part1(input("in_small_1.txt")), 186276)
  test("part2 small"):
    assertEquals(Day01.part2(input("in_small_1.txt")), 193050)

  test("part1"):
    assertEquals(Day01.part1(input("in_1.txt")), 289762200)
  test("part2"):
    assertEquals(Day01.part2(input("in_2.txt")), 67156852)
