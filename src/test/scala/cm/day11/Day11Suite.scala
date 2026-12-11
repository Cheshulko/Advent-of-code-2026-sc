package cm.day11

import cm.Input
import cm.day11.Day11

class Day11Suite extends munit.FunSuite:
  private def input(file: String) = Input.unsafeRead(11, file)

  test("part1 small"):
    assertEquals(Day11.part1(input("in_small_1.txt")), 3545L)
  test("part2 small"):
    assertEquals(Day11.part2(input("in_small_1.txt")), 40L)

  test("part1"):
    assertEquals(Day11.part1(input("in_1.txt")), 14658510L)
  test("part2"):
    assertEquals(Day11.part2(input("in_1.txt")), 152958759747578L)
