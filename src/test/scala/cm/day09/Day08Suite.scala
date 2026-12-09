package cm.day09

import cm.Input
import cm.day09.Day09

class Day09Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(9, file)

  test("part1 small"):
    assertEquals(Day09.part1(input("in_small_1.txt")), 290521L)
  test("part1 small 2"):
    assertEquals(Day09.part1(input("in_small_2.txt")), 1853455L)
  test("part2 small"):
    assertEquals(Day09.part2(input("in_small_1.txt")), 662985L)
  test("part2 small 2"):
    assertEquals(Day09.part2(input("in_small_2.txt")), 2663193L)

  test("part1"):
    assertEquals(Day09.part1(input("in_1.txt")), 7976009703L)
  test("part2"):
    assertEquals(Day09.part2(input("in_1.txt")), 8752893467L)
