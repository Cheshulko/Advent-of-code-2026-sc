package cm.day03

import cm.Input

class Day03Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(3, file)

  test("part1 small"):
    assertEquals(Day03.part1(input("in_small_1.txt")), 5)
  test("part1 small 2"):
    assertEquals(Day03.part1(input("in_small_2.txt")), 30)
  test("part2 small"):
    assertEquals(Day03.part2(input("in_small_3.txt")), 5)
  test("part2 small 2"):
    assertEquals(Day03.part2(input("in_small_4.txt")), 196)

  test("part1"):
    assertEquals(Day03.part1(input("in_1.txt")), 384)
  test("part2"):
    assertEquals(Day03.part2(input("in_2.txt")), 1785)
