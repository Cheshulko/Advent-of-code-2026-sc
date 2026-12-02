package cm.day02

import cm.Input

class Day02Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(2, file)

  test("part1 small"):
    assertEquals(Day02.part1(input("in_small_1.txt")), 16)
  test("part2 small"):
    assertEquals(Day02.part2(input("in_small_2.txt")), 32)
  test("part2 small 2"):
    assertEquals(Day02.part2(input("in_small_3.txt")), 103)

  test("part1"):
    assertEquals(Day02.part1(input("in_1.txt")), 3769)
  test("part2"):
    assertEquals(Day02.part2(input("in_2.txt")), 6175)
